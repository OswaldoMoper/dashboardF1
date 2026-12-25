"""telemetry-service — FastF1 detrás de una interfaz HTTP estable.

Microservicio que encapsula FastF1 para que el backend Haskell no tenga que
hablar Python ni pandas. Tres endpoints sobre datos archivados, más uno sobre
el feed en vivo:

* ``GET /fastf1/live`` — la tabla de live timing de la sesión **en marcha**, con
  las claves de ``Common.Types.LiveTimingRow``. No sale de FastF1 sino del feed
  que alimenta la web de la F1, y es la única fuente que responde durante una
  sesión. Ver ``_live_snapshot``.

Los tres de FastF1:

* ``GET /fastf1/comparison/{session_key}?drivers=16,1&samples=0`` — **un objeto**
  (no una lista) con las claves de ``Common.Types.LapComparison``: la vuelta
  rápida de **1 a 5** coches, en el orden pedido, con sus sectores y, si
  ``samples`` no es 0, sus fronteras y su traza.
* ``GET /fastf1/drivers/{session_key}`` — la **parrilla** de la sesión como
  lista de pares número↔acrónimo, con las claves de
  ``Common.Types.DriverEntry``. Es el único endpoint que **publica** la
  traducción que los otros dos aplican por dentro (``_driver_label``), y por
  eso es lo que permite a un consumidor que habla acrónimos construir un query
  que pide números.
* ``GET /fastf1/laps/{session_key}?driver=all`` — **todas las vueltas** de la
  sesión, una por objeto, con las claves prefijadas ``le``. Es el único de los
  tres **sin DTO en** ``common``: nada en Haskell lo decodifica todavía (ver
  el Haddock de ``laps``).

En los dos primeros las claves son las del DTO de Haskell, para que el decode
del backend sea directo; el tercero usa el prefijo que su DTO usaría.

Contrato con el lado Haskell (decidido el 2026-07-31):

* **Las unidades las fija el DTO, y las normaliza este servicio.** FastF1
  publica ``Throttle`` en 0-100 y ``Brake`` como booleano; en la traza salen
  como ``ctThrottle`` en 0.0-1.0 y ``ctBrake`` como ``0.0``/``1.0``, que es lo
  que el ``Double`` de Haskell espera.
* **Nunca ``NaN`` en el JSON.** ``json.dumps`` emite ``NaN`` y **aeson lo
  rechaza**, tumbando la respuesta completa. Aquí un no-numérico se convierte a
  ``null`` si el campo es prescindible, y descarta la muestra si es
  obligatorio.
* **Degradar es trabajo del backend.** Lo que falta no es un error: la parrilla y
  las vueltas vacías salen como ``[]``, y el coche sin vuelta de la comparación,
  sin sectores; el ``Context`` de cada área es quien decide caer a su cache o al
  dummy. Por lo mismo, una vuelta sin tiempo **se emite** en vez de filtrarse.
* **El orden se preserva, no se impone.** Una vuelta es una serie, y la parrilla
  y las vueltas llegan en el orden que FastF1 les da (en una carrera cargada, el
  de clasificación). Ordenar para presentar es del consumidor; aquí reordenar
  solo destruiría información que el backend no puede reconstruir.

**Al arrancar carga la última carrera** antes de abrir el socket, y reintenta si
falla (``_lifespan``).

Variable de entorno: ``FASTF1_CACHE`` (default ``.fastf1-cache``).
"""

from __future__ import annotations

import ctypes
import itertools
import os
import sys
import threading
import time
from contextlib import asynccontextmanager, nullcontext
from datetime import datetime, timedelta, timezone
from typing import Any, AsyncIterator, Dict, List, Optional, Set, Tuple

import fastf1
import platformdirs
from fastapi import FastAPI, HTTPException
from fastf1._api import fetch_page
from fastf1.ergast import Ergast
from fastf1.exceptions import DataNotLoadedError

from convert import _num, _text
from feed import _LIVE_TOPICS, _feed_live, past_team_radio
from race_control import past_race_control
from weather import past_weather, session_t0
from results import session_results, session_summary
from stints import complete, cut, session_stints

CACHE_DIR = os.environ.get("FASTF1_CACHE", ".fastf1-cache")

os.makedirs(CACHE_DIR, exist_ok=True)
fastf1.Cache.configure(cache_dir=CACHE_DIR)

# Lo más que espera, en segundos, una petición de FastF1 a la red (2026-11-13 (v)).
NET_TIMEOUT = 30.0


def _with_timeout(session: Any, timeout: float) -> None:
    """Pone ``timeout`` a toda petición de ``session`` que no traiga uno propio; la que
    lo trae lo conserva. Cambia ``session`` en su sitio."""
    send = session.request

    def request(method: str, url: str, *args: Any, **kwargs: Any) -> Any:
        kwargs.setdefault("timeout", timeout)
        return send(method, url, *args, **kwargs)

    session.request = request


def _fastf1_sessions() -> List[Any]:
    """Las sesiones de ``requests`` por las que FastF1 sale a la red: la que no guarda
    y, con la caché configurada, la que guarda."""
    cache = fastf1.Cache
    return [s for s in (cache._requests_session, cache._requests_session_cached) if s is not None]


def _close_idle(session: Any) -> None:
    """Cierra las conexiones que ``session`` guarda abiertas; la petición siguiente abre
    una nueva. ``session`` sigue sirviendo."""
    for adapter in session.adapters.values():
        adapter.close()


def _fresh_connections() -> None:
    """Cierra las conexiones abiertas de FastF1 (``_close_idle``)."""
    for session in _fastf1_sessions():
        _close_idle(session)


for _session in _fastf1_sessions():
    _with_timeout(_session, NET_TIMEOUT)


# ── Arranque ──────────────────────────────────────────────────────────────────

# Intentos de cargar `latest` antes de abrir el socket, y los que siguen en
# segundo plano si esos fallan (2026-09-24 (e)).
WARM_TRIES_BEFORE = 3
WARM_PAUSE_BEFORE = 10.0
WARM_TRIES_AFTER = 10
WARM_PAUSE_AFTER = 60.0


@asynccontextmanager
async def _lifespan(_app: FastAPI) -> AsyncIterator[None]:
    """Carga la última carrera antes de atender.

    **El socket no se abre hasta que la carga sale bien o fallan sus
    ``WARM_TRIES_BEFORE`` intentos** (~24 s sin red); en ese rato un ``TERM``
    tampoco se atiende. Si fallan, abre igual y sigue intentándolo en segundo
    plano (``_warm_later``). Un fallo nunca impide arrancar: ``/fastf1/live`` no
    depende de esta carga.
    """
    if _malloc_trim is None:
        _say("sin malloc_trim (no hay glibc): la memoria de cada carga no se devuelve")
    for attempt in range(1, WARM_TRIES_BEFORE + 1):
        if _warm(f"intento {attempt} de {WARM_TRIES_BEFORE}"):
            break
        if attempt < WARM_TRIES_BEFORE:
            time.sleep(WARM_PAUSE_BEFORE)
    else:
        _say(
            f"se abre sin la última carrera; se reintenta cada "
            f"{WARM_PAUSE_AFTER:.0f} s, hasta {WARM_TRIES_AFTER} veces"
        )
        threading.Thread(target=_warm_later, daemon=True).start()
    yield


def _warm_later() -> None:
    """Los reintentos en segundo plano. Uno en curso retiene ``_load_lock``, así
    que una petición de FastF1 que llegue entonces espera a que acabe."""
    for attempt in range(1, WARM_TRIES_AFTER + 1):
        time.sleep(WARM_PAUSE_AFTER)
        if _warm(f"reintento {attempt} de {WARM_TRIES_AFTER}"):
            return
    _say("se deja de reintentar; la primera petición que la necesite la cargará")


def _warm(attempt: str) -> bool:
    """Carga ``latest`` en el memo y lo dice en el log. ``True`` si quedó en
    memoria; un fallo se cuenta y no se propaga."""
    started = time.monotonic()
    try:
        session = _resolve_session("latest")
    except Exception as exc:
        _say(f"la última carrera no se pudo cargar ({attempt}): {_why(exc)}")
        return False
    key = _session_name("latest", session)
    if _is_empty(session):
        _say(
            f"última carrera vacía ({key}): sin datos del archivo; se vuelve a pedir "
            f"al cambiar el token o en {EMPTY_RETRY / 60:.0f} min"
        )
    else:
        _say(f"última carrera en memoria ({key}, {time.monotonic() - started:.1f} s)")
    return True


def _session_name(session_key: str, session: Any) -> str:
    """La clave ``AÑO-RONDA-SESIÓN`` de la sesión que se pidió como ``session_key``:
    la misma, o con ``latest`` la de la carrera cargada."""
    if session_key != "latest":
        return session_key
    return f"{session.event.year}-{int(session.event['RoundNumber'])}-R"


def _why(exc: Exception) -> str:
    return str(getattr(exc, "detail", None) or exc)


def _say(line: str) -> None:
    print(line, file=sys.stderr, flush=True)


app = FastAPI(title="telemetry-service", version="0.1.0", lifespan=_lifespan)

# Sesiones ya cargadas, por `session_key`. Sin este memo cada petición vuelve a
# hacer `session.load()`, que descarga y parsea la sesión entera. `latest` y su
# clave `AÑO-RONDA-R` apuntan al mismo objeto: una sola copia, se pida como se
# pida. Consecuencia aceptada: `latest` se congela mientras el proceso viva —
# reiniciar `uvicorn` para volver a resolverlo—, salvo si cargó vacía (`_empty`).
# Guarda la de `latest` y como mucho `MEMO_MAX` más (`_drop_overflow`).
_sessions: Dict[str, Any] = {}

# Cuántas sesiones guarda el memo además de la de `latest`, que nunca sale. Al cargar
# una que pasa del tope, sale la que lleva más rato sin pedirse.
MEMO_MAX = 4

# Cuándo se pidió por última vez cada sesión del memo, por `id`: un número de `_tick`,
# que crece con cada petición.
_used: Dict[int, int] = {}
_tick = itertools.count()

# Las sesiones del memo que cargaron vacías (`_is_empty`), por `id`: cuándo y con qué
# token (`_token_stamp`). Se vuelven a pedir al pasar `EMPTY_RETRY` o al cambiar el
# token, lo que pase antes.
_empty: Dict[int, Tuple[float, Optional[int]]] = {}

# Cuánto se guarda una sesión vacía, en segundos, si el token no cambia antes.
EMPTY_RETRY = 10 * 60

# Las sesiones del memo con la telemetría incompleta (`_telemetry_incomplete`), por
# `id`: cuándo y con qué token, como en `_empty`, su cobertura y la hora UTC a la que
# toca volver a pedirlas. Se vuelven a pedir igual que las vacías, a los
# `INCOMPLETE_RETRY`, borrando antes su `car_data` de la caché (`_renew`).
_incomplete: Dict[int, Tuple[float, Optional[int], float, datetime]] = {}

# Cuánto se guarda una sesión con la telemetría incompleta, si el token no cambia antes.
INCOMPLETE_RETRY = 10 * 60

# Las claves que se cargan la próxima vez sin la caché HTTP, porque su `car_data` se
# borró de la caché procesada: lo nuevo se descarga y se escribe ahí.
_renew: Set[str] = set()

# El fichero en que FastF1 guarda el token de F1TV (`TokenManager`).
_TOKEN_PATH = os.path.join(platformdirs.user_data_dir("fastf1"), "f1auth_token.json")

# Todo lo que habla con FastF1 por red va bajo este cerrojo: su cache (SQLite)
# no admite dos hilos a la vez.
_load_lock = threading.Lock()


def _find_malloc_trim() -> Any:
    try:
        return ctypes.CDLL("libc.so.6").malloc_trim
    except (OSError, AttributeError):
        return None


# `malloc_trim` de glibc, o `None` si no la hay. Tras una carga el asignador se
# queda con memoria libre que Python ya no usa; esto se la devuelve al sistema.
_malloc_trim = _find_malloc_trim()


def _give_back() -> None:
    """Devuelve al sistema la memoria libre que retiene el asignador. Sin glibc no
    hace nada; el arranque lo avisa."""
    if _malloc_trim is not None:
        _malloc_trim(0)


# ── Resolución de la sesión ───────────────────────────────────────────────────


def _latest_race() -> Tuple[int, int]:
    """Año y ronda de la última carrera ya disputada.

    Recorre el calendario del año en curso de atrás hacia adelante y devuelve
    el primer evento cuya fecha de carrera (``Session5DateUtc``, en UTC) ya
    pasó; si el año no ha empezado, cae al anterior. Las fechas ausentes llegan
    como ``NaT``, que se detecta con ``date != date`` para no importar pandas.
    """
    now = datetime.utcnow()
    for year in (now.year, now.year - 1):
        try:
            schedule = fastf1.get_event_schedule(year, include_testing=False)
        except Exception:
            continue
        for _, event in schedule.iloc[::-1].iterrows():
            date = event.get("Session5DateUtc")
            if date is None or date != date:
                continue
            if date.to_pydatetime() <= now:
                return year, int(event["RoundNumber"])
    raise HTTPException(
        status_code=404,
        detail="no hay ninguna carrera disputada en el calendario disponible",
    )


def _resolve_session(session_key: str) -> Any:
    """Sesión de FastF1 cargada (con vueltas y telemetría).

    ``session_key`` es ``latest`` (última carrera disputada) o
    ``AÑO-RONDA-SESIÓN`` — con guiones, no barras, porque es **un solo segmento
    de path**: ``2026-13-R``, ``2026-13-Q``, ``2026-13-FP2``.

    Carga una sesión a la vez (``_load_lock``); una sesión ya en memoria y con
    datos no espera. Una vacía, o con la telemetría incompleta, se sirve como está
    hasta que toca volver a pedirla (``_empty``, ``_incomplete``). Cada vez que coge
    el cerrojo, lo que pida a la red va por conexiones nuevas (``_fresh_connections``).
    Tras cargar una nueva, el memo se recorta a ``MEMO_MAX`` (``_drop_overflow``); una
    carga que falla no suelta ninguna.
    """
    cached = _sessions.get(session_key)
    if cached is not None and id(cached) not in _empty and id(cached) not in _incomplete:
        _used[id(cached)] = next(_tick)
        return cached
    with _load_lock:
        _fresh_connections()
        loaded = False
        cached = _memo_get(session_key)
        if cached is None:
            key = _race_key(session_key)
            cached = _memo_get(key)
            if cached is None:
                stamp = _token_stamp()
                cached = _load_session(key, key in _renew)
                _renew.discard(key)
                _sessions[key] = cached
                if _is_empty(cached):
                    _empty[id(cached)] = (time.monotonic(), stamp)
                else:
                    _mark_if_incomplete(key, cached, stamp)
                loaded = True
            _sessions[session_key] = cached
        _used[id(cached)] = next(_tick)
        if loaded:
            _drop_overflow()
            _give_back()
        return cached


def overflow(used: Dict[int, int], keep: Optional[int], limit: int) -> List[int]:
    """Las sesiones que salen del memo, por ``id``: las de número más bajo en ``used``
    hasta dejar ``limit``, sin contar ni soltar nunca ``keep``. Sin nada que soltar, la
    lista vacía."""
    rest = sorted((tick, ident) for ident, tick in used.items() if ident != keep)
    return [ident for _, ident in rest[: max(0, len(rest) - limit)]]


def _drop_overflow() -> None:
    """Suelta del memo, con todas sus claves y sus marcas, las sesiones que pasan de
    ``MEMO_MAX`` (``overflow``); la de ``latest`` se queda. Solo se llama con
    ``_load_lock``."""
    held = {id(v): v for v in _sessions.values()}
    for ident in [i for i in list(_used) if i not in held]:
        _used.pop(ident, None)
    latest = _sessions.get("latest")
    used = {ident: _used.get(ident, -1) for ident in held}
    drop = overflow(used, None if latest is None else id(latest), MEMO_MAX)
    for ident in drop:
        keys = [k for k, v in _sessions.items() if id(v) == ident]
        for k in keys:
            del _sessions[k]
        _empty.pop(ident, None)
        _incomplete.pop(ident, None)
        _used.pop(ident, None)
        _say(f"memo lleno (más de {MEMO_MAX} además de latest): sale {', '.join(keys)}")


def _memo_get(session_key: str) -> Any:
    """Lo que el memo tiene para ``session_key``, o ``None``. Una vacía o incompleta a
    la que le toca volver a pedirse sale del memo con todas sus claves, y da ``None``;
    de la incompleta se borra además su ``car_data`` de la caché (``_drop_car_data``).
    Solo se llama con ``_load_lock``."""
    cached = _sessions.get(session_key)
    if cached is None:
        return None
    empty = id(cached) in _empty
    mark = _empty.get(id(cached)) or _incomplete.get(id(cached))
    if mark is None:
        return cached
    at, stamp = mark[0], mark[1]
    wait = EMPTY_RETRY if empty else INCOMPLETE_RETRY
    if time.monotonic() - at < wait and _token_stamp() == stamp:
        return cached
    keys = [k for k, v in _sessions.items() if v is cached]
    for k in keys:
        del _sessions[k]
    _used.pop(id(cached), None)
    if empty:
        del _empty[id(cached)]
    else:
        del _incomplete[id(cached)]
        _drop_car_data(cached)
        _renew.update(k for k in keys if k != "latest")
        _say(f"telemetría incompleta ({', '.join(keys)}): se borra su car_data y se vuelve a pedir")
    return None


def _mark_if_incomplete(key: str, session: Any, stamp: Optional[int]) -> None:
    """Si la telemetría de ``session`` está incompleta, la apunta en ``_incomplete``
    con su cobertura y la hora de volver a pedirla, y lo dice en el log."""
    if not _telemetry_incomplete(session):
        return
    coverage = _telemetry_coverage(session) or 0.0
    retry_at = datetime.now(timezone.utc) + timedelta(seconds=INCOMPLETE_RETRY)
    _incomplete[id(session)] = (time.monotonic(), stamp, coverage, retry_at)
    _say(
        f"telemetría incompleta ({key}, {coverage * 100:.0f} %): se vuelve a pedir "
        f"al cambiar el token o en {INCOMPLETE_RETRY / 60:.0f} min"
    )


def _car_data_file(session: Any) -> str:
    """Dónde guarda FastF1 el ``car_data`` procesado de ``session``: en la carpeta de la
    sesión dentro de ``CACHE_DIR``, que es su ``api_path`` sin ``/static/``."""
    return os.path.join(CACHE_DIR, session.api_path[len("/static/"):], "car_data.ff1pkl")


def _drop_car_data(session: Any) -> None:
    """Borra de la caché el ``car_data`` procesado de ``session``, si está; lo demás de
    la sesión se queda."""
    try:
        os.remove(_car_data_file(session))
    except FileNotFoundError:
        pass


def _is_empty(session: Any) -> bool:
    """Si la sesión cargó sin vueltas: sin token, FastF1 no falla, deja las vueltas sin
    cargar (``DataNotLoadedError``) o la tabla vacía."""
    try:
        laps = session.laps
    except DataNotLoadedError:
        return True
    return laps is None or bool(getattr(laps, "empty", True))


def _token_stamp() -> Optional[int]:
    """La hora de modificación del fichero del token, en ns; ``None`` si no existe."""
    try:
        return os.stat(_TOKEN_PATH).st_mtime_ns
    except OSError:
        return None


# La fracción del tramo de las vueltas que tiene que cubrir la telemetría para darla
# por entera (`_telemetry_incomplete`).
TELEMETRY_MIN_COVERAGE = 0.5


def _telemetry_incomplete(session: Any) -> bool:
    """Si la telemetría de una sesión cargada cubre menos de ``TELEMETRY_MIN_COVERAGE``
    del tramo de sus vueltas, contando todos los coches juntos: sin telemetría
    cargada, sí. Una sesión sin vueltas no cuenta, porque eso es ``_is_empty``."""
    coverage = _telemetry_coverage(session)
    return coverage is not None and coverage < TELEMETRY_MIN_COVERAGE


def _telemetry_coverage(session: Any) -> Optional[float]:
    """Qué fracción del tramo de las vueltas de ``session`` cubre su telemetría
    (``_coverage``)."""
    return _coverage(_telemetry_span(session), _laps_span(session))


def _coverage(
    telemetry: Optional[Tuple[float, float]], laps: Optional[Tuple[float, float]]
) -> Optional[float]:
    """Qué fracción del tramo de las vueltas cubre el de la telemetría, de 0 a 1. Cada
    tramo es ``(desde, hasta)`` en segundos de sesión. ``None`` sin vueltas o con su
    tramo vacío; ``0`` sin telemetría."""
    if laps is None or laps[1] <= laps[0]:
        return None
    if telemetry is None:
        return 0.0
    overlap = min(telemetry[1], laps[1]) - max(telemetry[0], laps[0])
    return max(0.0, min(1.0, overlap / (laps[1] - laps[0])))


def _laps_span(session: Any) -> Optional[Tuple[float, float]]:
    """De la primera salida a la última llegada de las vueltas; ``None`` sin vueltas."""
    try:
        laps = session.laps
    except DataNotLoadedError:
        return None
    return _span(_seconds(laps["LapStartTime"].min()), _seconds(laps["Time"].max()))


def _telemetry_span(session: Any) -> Optional[Tuple[float, float]]:
    """Del primer al último ``SessionTime`` de la telemetría de todos los coches;
    ``None`` sin telemetría."""
    try:
        cars = session.car_data
    except DataNotLoadedError:
        return None
    times = [t for car in cars.values() for t in (car["SessionTime"].min(), car["SessionTime"].max())]
    seconds = [s for s in map(_seconds, times) if s is not None]
    return _span(min(seconds), max(seconds)) if seconds else None


def _span(start: Optional[float], end: Optional[float]) -> Optional[Tuple[float, float]]:
    return None if start is None or end is None else (start, end)


def _seconds(value: Any) -> Optional[float]:
    """Un ``Timedelta`` en segundos; ``None`` si es ``NaT`` o no lo es."""
    try:
        return _num(value.total_seconds())
    except (AttributeError, TypeError, ValueError):
        return None


def _race_key(session_key: str) -> str:
    """La clave del memo para ``session_key``: ``latest`` pasa a ``AÑO-RONDA-R`` y
    lo demás queda igual. Consulta el calendario, así que solo se llama con
    ``_load_lock``."""
    if session_key != "latest":
        return session_key
    year, rnd = _latest_race()
    return f"{year}-{rnd}-R"


def _session_parts(session_key: str) -> Tuple[int, int, str]:
    """``AÑO-RONDA-SESIÓN`` partido en año, ronda y sesión; lo que no tiene esa forma
    es un ``400``. No acepta ``latest``: ``_race_key`` la traduce antes."""
    parts = session_key.split("-")
    if len(parts) != 3:
        raise HTTPException(
            status_code=400,
            detail=(
                "session_key debe ser 'latest' o 'AÑO-RONDA-SESIÓN' "
                "(p. ej. '2026-13-R')"
            ),
        )
    try:
        year, rnd = int(parts[0]), int(parts[1])
    except ValueError:
        raise HTTPException(
            status_code=400, detail="año y ronda deben ser numéricos"
        )
    return year, rnd, parts[2]


def _load_session(session_key: str, renew: bool = False) -> Any:
    """Carga la sesión sin mirar el memo. Solo se llama con ``_load_lock``, y nunca
    con ``latest``: ``_race_key`` la traduce antes. Con ``renew``, sin la caché HTTP:
    lo que falte de la caché procesada se descarga de nuevo y se escribe en ella."""
    year, rnd, identifier = _session_parts(session_key)

    try:
        session = fastf1.get_session(year, rnd, identifier)
        fresh = (
            fastf1.Cache.disabled(disable_http_cache=True, disable_func_cache=False)
            if renew
            else nullcontext()
        )
        with fresh:
            session.load(laps=True, telemetry=True, weather=False, messages=False)
            _mark_deleted(session)
    except HTTPException:
        raise
    except Exception as exc:
        raise HTTPException(
            status_code=404,
            detail=f"sesión no resoluble ({year}, {rnd}, {identifier}): {exc}",
        )

    return session


# Las columnas de las vueltas que FastF1 reescribe al aplicar los avisos.
_DELETION_COLUMNS = ("Deleted", "IsPersonalBest", "DeletedReason")


def _mark_deleted(session: Any) -> None:
    """Baja los avisos de dirección de carrera y apunta en la columna ``Annulled`` de
    ``session.laps`` las vueltas anuladas; las demás columnas y la clasificación quedan
    igual. Sin vueltas no pide nada; sin avisos no apunta ninguna. No lanza."""
    try:
        if _is_empty(session):
            return
        session._load_race_control_messages()
        laps = session.laps
        kept = {column: laps[column].copy() for column in _DELETION_COLUMNS}
        try:
            session._set_laps_deleted_from_rcm()
            laps["Annulled"] = laps["Deleted"]
        finally:
            for column, values in kept.items():
                laps[column] = values
    except Exception as exc:
        _say(f"sin las vueltas anuladas: {_why(exc)}")


def _resolve_drivers(session: Any, spec: str) -> List[str]:
    """Números de coche a consultar: ``all`` o una lista ``1,4,16``.

    Una parte que no es número pasa por ``_car_number``: un acrónimo que la
    sesión reconoce sale como el número que lleva ese piloto (``NOR`` → ``1``), y
    cualquier otra cosa sigue tal cual.
    """
    if spec == "all":
        return [str(number) for number in session.drivers]
    numbers = [
        _car_number(session, part.strip()) for part in spec.split(",") if part.strip()
    ]
    if not numbers:
        raise HTTPException(
            status_code=400,
            detail="driver debe ser 'all' o una lista de números de coche (p. ej. '1,4')",
        )
    return numbers


def _car_number(session: Any, part: str) -> str:
    """Número de coche de ``part``: tal cual si ya son dígitos; el que lleva ese
    piloto si es un acrónimo que la sesión reconoce; tal cual si no.

    Es la traducción inversa de ``_driver_label``, y por eso quien pide con
    acrónimos recibe números en ``ceCar`` y ``leNumber``.
    """
    if part.isdigit():
        return part
    try:
        return str(session.get_driver(part)["DriverNumber"])
    except Exception:
        return part


def _driver_label(session: Any, number: str) -> str:
    """Acrónimo del piloto que va en ese coche, o el número si no se resuelve.

    Entra número de coche y sale acrónimo: es la traducción que **solo** este
    servicio sabe hacer, y la razón por la que los endpoints toman números
    (``_resolve_drivers``) y devuelven acrónimos.
    """
    try:
        return str(session.get_driver(number)["Abbreviation"])
    except Exception:
        return str(number)


# ── Saneado numérico ──────────────────────────────────────────────────────────


def _seconds(value: Any) -> Optional[float]:
    """Un ``Timedelta`` de FastF1 en segundos (o un número tal cual)."""
    if value is None or value != value:
        return None
    try:
        return _num(value.total_seconds())
    except AttributeError:
        return _num(value)


def _lap_time(value: Any) -> Optional[str]:
    """Un tiempo de vuelta de FastF1 como ``M:SS.mmm``, o ``None``.

    Formatear es trabajo de este servicio y no del ``Helper`` de Haskell
    (2026-07-31): ``ceLap`` es ``Text`` en
    el DTO, y un ``Timedelta`` de pandas pasado por ``str()`` daría
    ``0 days 00:01:29.345000``.
    """
    total = _seconds(value)
    if total is None or total < 0:
        return None
    minutes = int(total // 60)
    # `06.3f` da `09.345`, no `9.345`: los segundos van siempre a dos dígitos.
    return f"{minutes}:{total - minutes * 60:06.3f}"


def _interp(x: float, xs: List[float], ys: List[float]) -> Optional[float]:
    """``y`` en ``x`` por interpolación lineal sobre ``xs``, que debe crecer.

    Fuera del rango devuelve ``None`` — **no satura y no extrapola**: el valor
    del extremo saldría como si fuera una medida. Quien lo llama
    (``_lap_trace``, para las fronteras) deja la frontera vacía.

    A mano y no con ``numpy.interp`` a propósito: este módulo evita las
    dependencias científicas en la superficie (ver ``_latest_race``, que detecta
    ``NaT`` con ``date != date`` para no importar pandas). Además
    ``requirements.txt`` no está pineado, así que cada API de librería que se usa
    es superficie que puede cambiar sola.
    """
    if not xs or x < xs[0] or x > xs[-1]:
        return None
    if x == xs[0]:
        return ys[0]
    if x == xs[-1]:
        return ys[-1]
    lo, hi = 0, len(xs) - 1
    while hi - lo > 1:
        mid = (lo + hi) // 2
        if xs[mid] <= x:
            lo = mid
        else:
            hi = mid
    span = xs[hi] - xs[lo]
    if span == 0:
        return ys[lo]
    return ys[lo] + (ys[hi] - ys[lo]) * (x - xs[lo]) / span


# ── Comparación de vueltas ────────────────────────────────────────────────────

# Cuántos coches caben en una comparación.
COMPARISON_MAX_CARS = 5

# Las muestras por coche que acepta ``comparison``: 0 (sin trazas) o de 60 a 250
# de 5 en 5. El backend ya las ajusta (``Handler.Comparison.Helper.adjustSamples``);
# aquí se rechaza lo demás.
COMPARISON_SAMPLES = frozenset([0, *range(60, 251, 5)])

# Las partes de una clasificación, en el orden de ``split_qualifying_sessions``.
_QUALIFYING_PARTS = ("Q1", "Q2", "Q3")


def _fastest_lap(session: Any, number: str) -> Any:
    """La vuelta rápida de un coche, o ``None`` si no tiene (no salió, abandonó
    en la primera, la vuelta borrada)."""
    try:
        lap = session.laps.pick_drivers([number]).pick_fastest()
    except Exception:
        return None
    if lap is None or getattr(lap, "empty", False):
        return None
    return lap


# Hasta cuánto de la mejor vuelta del coche cuenta una vuelta como lanzada.
_FLYING_LIMIT = 1.07


def last_flying(laps: List[Tuple[Optional[float], bool, bool, bool]]) -> Optional[int]:
    """La posición de la última vuelta lanzada entre las de un coche, en su orden, o
    ``None`` si no hay ninguna.

    Cada vuelta es ``(segundos, si tiene los tres sectores, si empieza o acaba en
    boxes, si está anulada)``. Lanzada es la que tiene tiempo y tres sectores, no pasa por
    boxes, no está anulada y queda dentro del 107 % de la mejor de las no anuladas del
    coche, las que no son lanzadas incluidas.
    """
    times = [time for time, _, _, deleted in laps if time is not None and not deleted]
    if not times:
        return None
    limit = min(times) * _FLYING_LIMIT
    for i in range(len(laps) - 1, -1, -1):
        time, sectors, pits, deleted = laps[i]
        if time is not None and sectors and not (pits or deleted) and time <= limit:
            return i
    return None


def _last_lap_flying(session: Any, number: str) -> Any:
    """La última vuelta lanzada de un coche (``last_flying``), o ``None`` si no tiene."""
    try:
        laps = session.laps.pick_drivers([number]).sort_values("LapNumber")
        found = last_flying(
            [
                (
                    _seconds(row["LapTime"]),
                    _lap_sectors(row) is not None,
                    _seconds(row["PitInTime"]) is not None
                    or _seconds(row["PitOutTime"]) is not None,
                    _flag(row.get("Annulled")),
                )
                for _, row in laps.iterrows()
            ]
        )
    except Exception:
        return None
    return None if found is None else laps.iloc[found]


def best_of_part(laps: List[Tuple[Optional[float], bool, bool, bool]]) -> Optional[int]:
    """La posición de la vuelta más rápida que vale en una parte de la clasificación,
    entre las de un coche en toda la sesión y en su orden, o ``None``.

    Cada vuelta es ``(segundos, si es mejor personal, si está anulada, si es de la
    parte)``. La elegida es la más rápida entre las mejores personales y las que repiten
    el tiempo de una mejor personal anterior, que FastF1 deja sin marcar. Si está anulada,
    vale en su lugar la más rápida de las no anuladas de la parte que no la mejoran; las
    que no son de esas dos clases, solo dentro de su 107 %.
    """
    marked: Set[float] = set()
    timed: List[Tuple[float, int, bool, bool]] = []
    best: Optional[Tuple[float, int, bool, bool]] = None
    for i, (time, personal, deleted, in_part) in enumerate(laps):
        if time is None:
            continue
        if personal:
            marked.add(time)
        if not in_part:
            continue
        lap = (time, i, deleted, time in marked)
        timed.append(lap)
        if lap[3] and (best is None or time < best[0]):
            best = lap
    if best is None or not best[2]:
        return None if best is None else best[1]
    valid = [
        (time, i)
        for time, i, deleted, known in timed
        if not deleted
        and time >= best[0]
        and (known or time <= best[0] * _FLYING_LIMIT)
    ]
    return min(valid)[1] if valid else None


def _flag(value: Any) -> bool:
    """Una marca de FastF1 como booleano; sin dato, ``False``."""
    return value is not None and value == value and bool(value)


def _part_lap(session: Any, parts: List[Any], number: str, n: int) -> Any:
    """La vuelta más rápida de un coche en la parte ``n`` (de 1 en adelante) de la
    clasificación (``best_of_part``), o ``None`` si no tiene ninguna que valga."""
    part = parts[n - 1] if n <= len(parts) else None
    if part is None or getattr(part, "empty", True):
        return None
    try:
        in_part = set(part.pick_drivers([number])["LapNumber"])
        laps = session.laps.pick_drivers([number]).sort_values("LapNumber")
        found = best_of_part(
            [
                (
                    _seconds(row["LapTime"]),
                    _flag(row["IsPersonalBest"]),
                    _flag(row.get("Annulled")),
                    row["LapNumber"] in in_part,
                )
                for _, row in laps.iterrows()
            ]
        )
    except Exception:
        return None
    return None if found is None else laps.iloc[found]


# Las vueltas que se piden con ``laps``: de toda la sesión, y cómo se busca cada una, o
# de una parte de la clasificación, y cuál.
_LAP_PICKS = {"fastest": _fastest_lap, "last": _last_lap_flying}
_PART_PICKS = {"part-1": 1, "part-2": 2, "part-3": 3}


def _resolve_laps(spec: str, cars: int) -> List[str]:
    """La vuelta de cada coche: una para todos o una por coche, en su orden. Un nombre
    que no está en ``_LAP_PICKS`` ni en ``_PART_PICKS`` u otra cantidad es un **400**."""
    picks = spec.split(",")
    if len(picks) == 1:
        picks = picks * cars
    if len(picks) != cars or any(
        p not in _LAP_PICKS and p not in _PART_PICKS for p in picks
    ):
        raise HTTPException(
            status_code=400,
            detail=(
                "laps debe ser 'fastest', 'last' o 'part-1' a 'part-3', "
                "una para todos o una por coche"
            ),
        )
    return picks


def _lap_sectors(lap: Any) -> Optional[Tuple[str, List[float]]]:
    """``(tiempo de vuelta, [s1, s2, s3])`` de una vuelta.

    Los tres sectores los **publica** FastF1 con el resto de la vuelta; no se
    integran desde la telemetría, que es de donde salía todo el error del delta a lo
    largo de la vuelta (2026-08-10 y 2026-08-11).

    ``None`` si falta el ``LapTime`` **o cualquiera de los tres sectores**: una Δ
    con dos de tres no es una Δ más corta, es una mal sumada.
    """
    lap_time = _lap_time(lap["LapTime"])
    if lap_time is None:
        return None
    sectors: List[float] = []
    for column in ("Sector1Time", "Sector2Time", "Sector3Time"):
        try:
            value = _seconds(lap[column])
        except (KeyError, IndexError, TypeError):
            return None
        if value is None:
            return None
        sectors.append(value)
    return lap_time, sectors


def _lap_trace(
    lap: Any, sectors: List[float], samples: int
) -> Tuple[Optional[List[float]], List[Dict[str, float]]]:
    """``(fronteras, traza)`` de una vuelta: dónde cruzó S1 y S2, en metros, y
    ``samples`` muestras repartidas por posición, con la primera y la última.

    Las fronteras salen de la **vuelta completa**, no de las muestras: con 60
    muestras la frontera interpolada se iba hasta 8,5 m y se movería con el
    deslizable (2026-10-01). Son la distancia integrada por FastF1 en el instante
    en que acaba cada sector.

    ``interpolate_edges=True`` hace exactos los dos bordes: la primera muestra está
    en la línea (``Distance`` 0) y la última en el ``LapTime`` publicado.

    Una muestra con algún canal ausente se descarta, y el tiempo tiene que crecer
    estrictamente (lo pide ``_interp``). Sin telemetría, ``(None, [])``.
    """
    try:
        telemetry = lap.get_car_data(interpolate_edges=True).add_distance()
    except Exception:
        return None, []

    rows: List[Dict[str, float]] = []
    for _, row in telemetry.iterrows():
        elapsed = _seconds(row.get("Time"))
        distance = _num(row.get("Distance"))
        speed = _num(row.get("Speed"))
        throttle = _num(row.get("Throttle"))
        brake = row.get("Brake")
        if None in (elapsed, distance, speed, throttle) or brake is None or brake != brake:
            continue
        if rows and elapsed <= rows[-1]["ctTime"]:
            continue
        rows.append(
            {
                "ctTime": elapsed,
                "ctDistance": distance,
                "ctSpeed": speed,
                # FastF1 publica el acelerador en 0–100 y el freno como booleano.
                "ctThrottle": throttle / 100.0,
                "ctBrake": 1.0 if bool(brake) else 0.0,
            }
        )
    if len(rows) < 2:
        return None, []

    times = [r["ctTime"] for r in rows]
    distances = [r["ctDistance"] for r in rows]
    s1 = _interp(sectors[0], times, distances)
    s2 = _interp(sectors[0] + sectors[1], times, distances)
    frontiers = None if s1 is None or s2 is None else [s1, s2]

    if len(rows) <= samples:
        return frontiers, rows
    last = len(rows) - 1
    picked = sorted({round(k * last / (samples - 1)) for k in range(samples)})
    return frontiers, [rows[i] for i in picked]


def _qualifying_parts(session: Any) -> List[Any]:
    """Las vueltas de cada parte de una clasificación (Q1, Q2 y Q3), o ``[]`` si la
    sesión no es una clasificación o FastF1 no la sabe partir."""
    if "Qualifying" not in str(getattr(session, "name", "")) and "Shootout" not in str(
        getattr(session, "name", "")
    ):
        return []
    try:
        return list(session.laps.split_qualifying_sessions())
    except Exception:
        return []


def _part_name(session: Any, part: str) -> str:
    """``Q2``, o ``SQ2`` en la clasificación Sprint."""
    return f"S{part}" if "Sprint" in str(getattr(session, "name", "")) else part


def _part_of(parts: List[Any], lap: Any) -> Optional[str]:
    """En qué parte de la clasificación cae una vuelta, o ``None``. Medido en Bakú
    (2026-10-01): la mejor vuelta de cada piloto cae en exactamente una."""
    for name, laps in zip(_QUALIFYING_PARTS, parts):
        if laps is None or getattr(laps, "empty", True):
            continue
        same = (laps["DriverNumber"] == lap["DriverNumber"]) & (
            laps["LapNumber"] == lap["LapNumber"]
        )
        if bool(same.any()):
            return name
    return None


def _comparison_entry(
    session: Any, number: str, samples: int, parts: List[Any], pick: str
) -> Dict[str, Any]:
    """Un coche de la comparación, con su vuelta ``pick`` (``_LAP_PICKS`` o
    ``_PART_PICKS``). Sin vuelta comparable sale con ``ceSectors`` a ``null``, ``ceLap``
    vacío y sin fronteras ni traza: decidir qué hacer con eso es del backend y de la
    página. Si se pidió la de una parte, la clasificación se pudo partir y el coche no
    tiene en ella ninguna vuelta que valga, ``cePart`` la nombra; si la tiene y le falta
    un sector, va a ``null``."""
    entry: Dict[str, Any] = {
        "ceCar": number,
        "ceDriver": _driver_label(session, number),
        "ceLap": "",
        "cePart": None,
        "ceSectors": None,
        "ceFrontiers": None,
        "ceTrace": [],
    }
    asked = _PART_PICKS.get(pick)
    if asked is None:
        lap = _LAP_PICKS[pick](session, number)
    else:
        lap = _part_lap(session, parts, number, asked)
        if lap is None and any(laps is not None for laps in parts):
            entry["cePart"] = _part_name(session, _QUALIFYING_PARTS[asked - 1])
    if lap is None:
        return entry
    timed = _lap_sectors(lap)
    if timed is None:
        return entry
    lap_time, sectors = timed
    entry["ceLap"] = lap_time
    entry["ceSectors"] = sectors
    part = _part_of(parts, lap)
    entry["cePart"] = None if part is None else _part_name(session, part)
    if samples > 0:
        entry["ceFrontiers"], entry["ceTrace"] = _lap_trace(lap, sectors, samples)
    return entry


@app.get("/fastf1/comparison/{session_key}")
def comparison(
    session_key: str, drivers: str, samples: int = 0, laps: str = "fastest"
) -> Dict[str, Any]:
    """Una vuelta de **1 a 5** coches, en el orden pedido: el primero es la referencia.

    ``laps`` dice cuál: ``fastest``, la más rápida; ``last``, la última lanzada
    (``last_flying``), o ``part-1`` a ``part-3``, la más rápida de esa parte de la
    clasificación; una para todos o una por coche, en el orden de ``drivers``.

    Devuelve **un objeto**: ``lcSession``, la clave de la sesión (``_session_name``);
    ``lcSamples``, y ``lcEntries``, un coche por número pedido. La Δ no viaja: la calcula ``common`` desde ``ceSectors``
    (``Common.Comparison.deltasAgainst``), contra la referencia o contra el más
    rápido. Con ``samples`` > 0, cada coche lleva además dónde cruzó S1 y S2
    (``ceFrontiers``) y su traza (``ceTrace``); con 0 no se toca la telemetría. Si
    además la telemetría de la sesión está incompleta (``_incomplete``), lleva
    ``lcTelemetry``: su cobertura, de 0 a 1, y la hora UTC a la que se vuelve a pedir.
    Si la sesión no llegó entera, lleva ``lcCut`` (``_session_cut``): la vuelta en que
    acaba y, si su resultado trae más, cuántas tuvo.

    ``drivers`` fuera de 1 a 5 coches (``all`` incluido) o ``samples`` que no sea 0
    o de 60 a 250 de 5 en 5 son un **400**. Un coche sin vuelta **no** es un error:
    sale sin sectores (``_comparison_entry``).

    ``ceCar`` es el número de coche tal como entró, junto al acrónimo que sale. Es
    el viaje de vuelta: el consumidor habla acrónimos y el query pide números, y
    solo este servicio conoce la traducción (``_driver_label``, 2026-08-05).
    """
    session = _resolve_session(session_key)
    numbers = _resolve_drivers(session, drivers)
    if not 1 <= len(numbers) <= COMPARISON_MAX_CARS:
        raise HTTPException(
            status_code=400,
            detail=(
                "drivers debe ser de 1 a 5 números de coche (p. ej. '16,1'); "
                "el primero es la referencia"
            ),
        )
    if samples not in COMPARISON_SAMPLES:
        raise HTTPException(
            status_code=400,
            detail="samples debe ser 0 o de 60 a 250 de 5 en 5",
        )
    picks = _resolve_laps(laps, len(numbers))
    parts = _qualifying_parts(session)
    reply: Dict[str, Any] = {
        "lcSession": _session_name(session_key, session),
        "lcSamples": samples,
        "lcEntries": [
            _comparison_entry(session, n, samples, parts, pick)
            for n, pick in zip(numbers, picks)
        ],
    }
    gap = _incomplete.get(id(session))
    if samples and gap is not None:
        reply["lcTelemetry"] = {
            "coverage": round(gap[2], 4),
            "retryAt": gap[3].strftime("%Y-%m-%dT%H:%M:%SZ"),
        }
    cut_at = _session_cut(session)
    if cut_at is not None:
        reply["lcCut"] = cut_at
    return reply


# ── Parrilla ──────────────────────────────────────────────────────────────────


def _team_name(session: Any, number: str) -> str:
    """Equipo del coche, o ``""`` si FastF1 no lo publica en esta sesión.

    Espejo de ``_driver_label`` y con el mismo criterio de fallo blando: el
    equipo es **decoración** de la parrilla (agrupar, colorear), no identidad,
    así que su ausencia no puede costar la entrada entera. Lo que sí cambia
    respecto del acrónimo es el fallback: allí devolver el número es informativo
    ("este coche existe"), aquí no hay nada informativo que inventar.
    """
    try:
        return str(session.get_driver(number)["TeamName"])
    except Exception:
        return ""


@app.get("/fastf1/drivers/{session_key}")
def drivers(session_key: str) -> List[Dict[str, Any]]:
    """Parrilla de la sesión: un objeto por coche, con número, acrónimo y equipo.

    Es la respuesta a un desajuste de vocabularios, no una comodidad: la API
    habla **números de coche** y los widgets **acrónimos**, y la traducción la
    conoce solo este servicio (2026-08-01 y 2026-08-05).
    Los otros dos endpoints la aplican por dentro y devuelven el acrónimo ya
    resuelto; éste la **publica**, que es lo que permite al consumidor pedir
    datos de un coche que todavía no ha visto.

    **La parrilla es la de la sesión, no la del campeonato.** Un piloto
    sustituto o un tercer coche en libres la cambian, y por eso el backend
    cachea por ``session_key``.

    **Un coche cuyo acrónimo no resuelve sale igual**, con ``deCode`` repetido
    del número (es el fallback de ``_driver_label``): produce pares como
    ``("44", "44")``, que el consumidor presentará como un piloto llamado
    ``44``. Se deja pasar a propósito — el coche está en la sesión aunque no
    sepamos quién lo lleva, y esconderlo daría una parrilla incompleta sin
    decirlo. El equipo ausente, en cambio, sale como ``""``
    (ver ``_team_name``).

    Una sesión sin parrilla devuelve ``[]``, **no un error**: degradar es
    trabajo del backend (2026-07-31).
    """
    session = _resolve_session(session_key)
    try:
        numbers = list(session.drivers)
    except Exception:
        return []

    # `session.drivers` ya son cadenas en FastF1 3.8, pero `requirements.txt` no
    # está pineado y el `str()` de `_resolve_drivers` existe por lo mismo: es la
    # clave del par que el consumidor va a mandar de vuelta en el query.
    return [
        {
            "deNumber": str(number),
            "deCode": _driver_label(session, str(number)),
            "deTeam": _team_name(session, str(number)),
        }
        for number in numbers
    ]


# ── Vueltas ───────────────────────────────────────────────────────────────────


def _lap_entry(label: str, number: str, row: Any) -> Dict[str, Any]:
    """Una fila de ``session.laps`` como objeto JSON.

    Composición de lo que ya está —``_lap_time``, ``_seconds``, ``_num``— y por
    eso no repite el saneado: ningún valor sale ``NaN`` (aeson lo rechazaría),
    los tiempos van formateados por el servicio y no por el consumidor, y los
    sectores van en segundos como ``ceSectors``.

    **Siempre devuelve un objeto**, nunca ``None``: no hay campo cuya ausencia
    impida situar la fila. Una vuelta sin
    ``LapTime`` sale con ``leTime`` en ``""`` (ver ``laps``).
    """
    lap_number = _num(row.get("LapNumber"))
    tyre_life = _num(row.get("TyreLife"))

    return {
        "leDriver": label,
        # El número tal como entró, junto al acrónimo que sale: es el mismo
        # viaje de vuelta que `ceCar`
        # (2026-08-05), lo que permite pedir otra vuelta de este coche.
        "leNumber": number,
        "leLap": None if lap_number is None else int(lap_number),
        "leTime": _lap_time(row.get("LapTime")) or "",
        "leSector1": _seconds(row.get("Sector1Time")),
        "leSector2": _seconds(row.get("Sector2Time")),
        "leSector3": _seconds(row.get("Sector3Time")),
        "leCompound": _text(row.get("Compound")),
        "leTyreLife": None if tyre_life is None else int(tyre_life),
    }


@app.get("/fastf1/laps/{session_key}")
def laps(session_key: str, driver: str = "all") -> List[Dict[str, Any]]:
    """Todas las vueltas de la sesión, una por objeto.

    Es el primer endpoint que devuelve la **sesión entera** y no una vuelta: ~20
    coches por ~60 vueltas son ~1200 objetos. De ahí que ``driver`` exista —``all``
    (default) o una lista de números de coche—: filtrar en el servicio es barato y
    hacerlo después obligaría a mover la sesión entera por la red para tirar el
    95 %. Lo que **no** hay es submuestreo: una vuelta es una fila, no una serie.

    **Las claves llevan el prefijo ``le`` y no hay DTO en** ``common``.
    ``leDriver``/``leNumber`` (acrónimo y número de coche), ``leLap`` (número de
    vuelta), ``leTime`` (``M:SS.mmm``), ``leSector1``/``2``/``3`` (segundos) y
    ``leCompound``/``leTyreLife`` (compuesto y vueltas hechas con él). El prefijo
    es el que usaría un ``LapEntry``, para que escribirlo el día que haga falta no
    obligue a renombrar nada. Que no exista todavía es deliberado: el DTO fija un
    contrato para **quien decodifica**, y hoy ningún ``/api/*`` consume esto — el
    precedente es ``/fastf1/drivers``, que esperó a que el widget tuviera que
    elegir (2026-08-05 y 2026-08-13).

    **Una vuelta sin ``LapTime`` se emite, con ``leTime`` en ``""``.** Las vueltas
    de entrada a boxes, de salida y las cortadas por bandera roja existen y están
    en ``session.laps``; filtrarlas aquí sería decidir por el consumidor qué
    vueltas cuentan, y **degradar es trabajo del backend**
    (2026-07-31). Lo mismo con los sectores ausentes (``null``) y el compuesto que
    FastF1 no publica en esa sesión (``""``). El criterio de fallo lo elige quien
    lee: ``leTime == ""`` es «esta vuelta no tiene tiempo», no «esta respuesta
    falló».

    **El orden es el de FastF1, agrupado por coche**: las vueltas de cada coche van
    contiguas y en orden de vuelta, y los coches en el orden en que llegan en
    ``driver`` (o el de la parrilla con ``all``). No se reordena.

    Una sesión sin vueltas devuelve ``[]``, **no un error**, igual que los otros
    tres.
    """
    session = _resolve_session(session_key)
    entries: List[Dict[str, Any]] = []
    for number in _resolve_drivers(session, driver):
        try:
            picked = session.laps.pick_drivers([number])
        except Exception:
            continue
        label = _driver_label(session, number)
        for _, row in picked.iterrows():
            entries.append(_lap_entry(label, number, row))
    return entries


# ── Clasificación ─────────────────────────────────────────────────────────────


def _results_rows(session: Any) -> List[Dict[str, Any]]:
    """Lo que ``results.session_results`` necesita de cada piloto de
    ``session.results``, con su mejor vuelta y sus vueltas de ``session.laps``."""
    try:
        laps = session.laps
        best = laps.groupby("DriverNumber")["LapTime"].min()
        counts = laps.groupby("DriverNumber").size()
    except Exception:
        best, counts = {}, {}
    rows = []
    for _, r in session.results.iterrows():
        number = str(r["DriverNumber"])
        laps_done = _num(r.get("Laps"))
        rows.append({
            "number": number,
            "position": r.get("Position"),
            "classified": _text(r.get("ClassifiedPosition")),
            "time": _seconds(r.get("Time")),
            "laps": None if laps_done is None else int(laps_done),
            "q": [_seconds(r.get(part)) for part in ("Q1", "Q2", "Q3")],
            "best": _seconds(best.get(number)),
            "lap_count": int(counts.get(number, 0)),
        })
    return rows


@app.get("/fastf1/results/{session_key}")
def results(session_key: str) -> List[Dict[str, Any]]:
    """La clasificación de la sesión con la forma de ``/session_result``:
    ``position``, ``driver_number``, ``number_of_laps``, ``dnf``, ``dns``, ``dsq``,
    ``duration`` y ``gap_to_leader``. Qué significa cada una según la sesión, en
    ``results.py``.

    Una sesión sin clasificación devuelve ``[]``, **no un error**, igual que los
    demás.
    """
    session = _resolve_session(session_key)
    try:
        rows = _results_rows(session)
    except Exception:
        return []
    return session_results(_text(getattr(session, "name", "")), rows)


@app.get("/fastf1/session/{session_key}")
def session_names(session_key: str) -> Dict[str, Any]:
    """De qué sesión se habla: ``meeting`` (el nombre del gran premio de FastF1),
    ``name`` y ``finished`` (``results.session_summary``). Una sesión aún no corrida
    contesta igual, con ``finished`` en ``false``; una que no existe, 404.
    """
    session = _resolve_session(session_key)
    try:
        event_name = session.event["EventName"]
    except Exception:
        event_name = ""
    return session_summary(event_name, getattr(session, "name", ""), _statuses(session))


@app.get("/fastf1/schedule/{year}")
def schedule(year: int) -> List[Dict[str, Any]]:
    """El calendario de FastF1 de ese año, sin los test (``_schedule_rounds``). Si FastF1
    no lo da, 503."""
    try:
        events = fastf1.get_event_schedule(year, include_testing=False)
    except Exception as exc:
        raise HTTPException(status_code=503, detail=f"sin calendario de {year}: {exc}") from exc
    return _schedule_rounds(events)


def _schedule_rounds(events: Any) -> List[Dict[str, Any]]:
    """``round`` y ``name`` (``EventName``) de cada gran premio, en su orden; sin los que
    no traen ronda o nombre."""
    rounds = []
    for _, event in events.iterrows():
        number, name = _num(event.get("RoundNumber")), _text(event.get("EventName"))
        if number is not None and number > 0 and name:
            rounds.append({"round": int(number), "name": name})
    return rounds


@app.get("/fastf1/circuits/{year}")
def circuits(year: int) -> List[Dict[str, Any]]:
    """El circuito de cada gran premio de ese año, por la interfaz Ergast de FastF1, que
    pregunta a Jolpica y guarda en su caché (``_circuit_rounds``). Si no lo da, 503."""
    try:
        races = Ergast().get_race_schedule(season=year)
    except Exception as exc:
        raise HTTPException(status_code=503, detail=f"sin circuitos de {year}: {exc}") from exc
    return _circuit_rounds(races)


def _circuit_rounds(races: Any) -> List[Dict[str, Any]]:
    """``round``, ``circuit`` (``circuitId``) y ``name`` (``raceName``, vacío si no lo trae)
    de cada gran premio, en su orden; sin los que no traen ronda o circuito."""
    rounds = []
    for _, race in races.iterrows():
        number, circuit = _num(race.get("round")), _text(race.get("circuitId"))
        if number is not None and number > 0 and circuit:
            rounds.append({"round": int(number), "circuit": circuit, "name": _text(race.get("raceName"))})
    return rounds


# ── Stints ────────────────────────────────────────────────────────────────────


def _stint_laps(session: Any) -> List[Dict[str, Any]]:
    """Lo que ``stints.session_stints`` necesita de cada vuelta de ``session.laps``; sin
    vueltas, ``[]``."""
    try:
        laps = session.laps
    except DataNotLoadedError:
        return []
    return [
        {
            "number": str(r["DriverNumber"]),
            "lap": r.get("LapNumber"),
            "stint": r.get("Stint"),
            "compound": r.get("Compound"),
            "tyre_life": r.get("TyreLife"),
        }
        for _, r in laps.iterrows()
    ]


def _statuses(session: Any) -> List[str]:
    """Los estados por los que pasó la sesión, en orden; sin ese dato, ``[]``."""
    try:
        return [str(s) for s in session.session_status["Status"]]
    except Exception:
        return []


def _result_laps(session: Any) -> Optional[int]:
    """Las vueltas del primero del resultado (las más de ``Laps``); ``None`` si el
    resultado no las trae, como en una Q o unas libres."""
    try:
        laps = [n for n in (_num(x) for x in session.results["Laps"]) if n is not None]
    except Exception:
        return None
    return int(max(laps)) if laps else None


def _last_lap(found: List[Dict[str, Any]]) -> Optional[int]:
    """La última vuelta de los stints de ``session_stints``; sin ninguno, ``None``."""
    return max((s["lap_end"] for s in found), default=None)


def _session_cut(session: Any) -> Optional[Dict[str, Any]]:
    """Dónde acaba la sesión si no llegó entera (``stints.cut``), con la misma última
    vuelta que ``/fastf1/stints``; entera o sin vueltas, ``None``."""
    last_lap = _last_lap(session_stints(_stint_laps(session)))
    return cut(_statuses(session), last_lap, _result_laps(session))


@app.get("/fastf1/stints/{session_key}")
def stints(session_key: str) -> Dict[str, Any]:
    """Los stints de la sesión con la forma de ``/stints``, en ``stints``, y en
    ``complete`` si la sesión llegó entera (``stints.complete``). Una sesión sin vueltas
    da ``{"complete": false, "stints": []}``, **no un error**."""
    session = _resolve_session(session_key)
    found = session_stints(_stint_laps(session))
    return {
        "complete": complete(_statuses(session), _last_lap(found), _result_laps(session)),
        "stints": found,
    }


# ── Control de carrera ────────────────────────────────────────────────────────


@app.get("/fastf1/race-control/{session_key}")
def race_control(session_key: str) -> Dict[str, Any]:
    """Los avisos de control de carrera de una sesión pasada, su inicio y su serie de
    estados, con la forma de ``race_control.past_race_control``.

    No pasa por el memo: carga aparte solo los avisos (~1 s), y la serie de estados con
    su hora sale de la página ``session_data``, que FastF1 solo publica en su módulo
    interno. Coge ``_load_lock`` como cualquier carga, así que espera a la que esté en
    curso. Una sesión sin avisos o sin esa página da listas vacías, **no un error**;
    una clave mal formada es ``400`` y una sesión que FastF1 no resuelve, ``404``.

    No usa la copia procesada de FastF1: una sesión pedida con el archivo a medias se
    completa cuando caduca la copia HTTP (12 h).
    """
    with _load_lock:
        _fresh_connections()
        year, rnd, identifier = _session_parts(_race_key(session_key))
        try:
            session = fastf1.get_session(year, rnd, identifier)
            with fastf1.Cache.disabled(disable_http_cache=False, disable_func_cache=True):
                session.load(laps=False, telemetry=False, weather=False, messages=True)
        except Exception as exc:
            raise HTTPException(
                status_code=404,
                detail=f"sesión no resoluble ({year}, {rnd}, {identifier}): {exc}",
            )
        try:
            rows = session.race_control_messages.to_dict("records")
        except DataNotLoadedError:
            rows = []
        try:
            session_data = fetch_page(session.api_path, "session_data")
        except Exception:
            session_data = None
    result = past_race_control(session.date, rows, session_data)
    if session_data is not None and not result["statuses"]:
        _say(f"avisos de {session_key}: la página session_data llegó y no salió ningún estado")
    return result


@app.get("/fastf1/radio/{session_key}")
def radio(session_key: str) -> List[Dict[str, Any]]:
    """Las capturas de radio de equipo de una sesión pasada, ``{"utc", "car", "url"}``,
    con la forma de ``feed.past_team_radio``.

    No carga la sesión: basta su ``api_path``. Coge ``_load_lock`` como cualquier carga.
    Una sesión sin la página da ``[]``, **no un error**; una clave mal formada es ``400`` y
    una sesión que FastF1 no resuelve, ``404``.
    """
    with _load_lock:
        _fresh_connections()
        year, rnd, identifier = _session_parts(_race_key(session_key))
        try:
            session = fastf1.get_session(year, rnd, identifier)
        except Exception as exc:
            raise HTTPException(
                status_code=404,
                detail=f"sesión no resoluble ({year}, {rnd}, {identifier}): {exc}",
            )
        try:
            with fastf1.Cache.disabled(disable_http_cache=False, disable_func_cache=True):
                entries = fetch_page(session.api_path, "team_radio")
        except Exception:
            entries = None
    return past_team_radio(session.api_path, entries)


# ── El tiempo ─────────────────────────────────────────────────────────────────


@app.get("/fastf1/weather/{session_key}")
def weather(session_key: str) -> Dict[str, Any]:
    """El tiempo de una sesión pasada, ``{"samples": […]}``, con la forma de
    ``weather.past_weather``: una muestra por minuto, con su hora en UTC.

    Como ``race_control``: no pasa por el memo, carga aparte solo el tiempo (~1 s) y coge
    ``_load_lock``. La hora en UTC sale de la página ``heartbeat`` (``weather.session_t0``),
    del módulo interno de FastF1. Sin tiempo cargado o sin esa página, ``[]``, **no un
    error**; una clave mal formada es ``400`` y una sesión que FastF1 no resuelve, ``404``.

    No usa la copia procesada de FastF1: una sesión pedida con el archivo a medias se
    completa cuando caduca la copia HTTP (12 h).
    """
    with _load_lock:
        _fresh_connections()
        year, rnd, identifier = _session_parts(_race_key(session_key))
        try:
            session = fastf1.get_session(year, rnd, identifier)
            with fastf1.Cache.disabled(disable_http_cache=False, disable_func_cache=True):
                session.load(laps=False, telemetry=False, weather=True, messages=False)
        except Exception as exc:
            raise HTTPException(
                status_code=404,
                detail=f"sesión no resoluble ({year}, {rnd}, {identifier}): {exc}",
            )
        try:
            rows = session.weather_data.to_dict("records")
        except DataNotLoadedError:
            rows = []
        try:
            heartbeat = fetch_page(session.api_path, "heartbeat")
        except Exception:
            heartbeat = None
    t0 = session_t0(heartbeat)
    if heartbeat is not None and t0 is None:
        _say(f"tiempo de {session_key}: la página heartbeat llegó y no salió su hora")
    return {"samples": past_weather(rows, t0)}


# --- Feed de timing en vivo ---------------------------------------------------
#
# Lo de arriba sale de FastF1 sobre datos ya archivados. Esto sale del feed que
# alimenta la web de la F1, y es la única fuente que responde **durante** una
# sesión.

_LIVE_FEED_URL = "wss://livetiming.formula1.com/signalrcore"
_LIVE_NEGOTIATE_URL = "https://livetiming.formula1.com/signalrcore/negotiate"


def _live_snapshot(timeout: float = 15.0) -> Dict[str, Any]:
    """El estado completo de la sesión en marcha, de un solo tiro.

    **No acumula estado, y por eso cabe en una petición.** El feed manda deltas
    —un mensaje es un coche, un sector, un segmento—, pero la respuesta a
    ``Subscribe`` es un ``CompletionMessage`` cuyo ``result`` trae **cada topic
    completo**. Se captura ése y se corta la conexión.

    **No espera a que la conexión cierre**, ni con el estado ni con el error: el cierre
    va en un hilo aparte, que sin sesión en directo tarda unos 15 s, así que puede
    haber varios vivos a la vez.

    La contrapartida, y hay que tenerla presente antes de confiar en esto: cada
    llamada abre y cierra una conexión, así que refrescar cada diez segundos son
    seis conexiones por minuto. Sostener una conexión viva y acumular los deltas
    es otra forma, más barata en red y más cara en diseño, y se decide con una
    sesión entera grabada delante.

    La conexión es **anónima**: ``access_token_factory`` devuelve la cadena
    vacía. ``signalrcore`` rechaza el ``None`` que ``no_auth=True`` de FastF1 le
    pasa, así que se le da una función que devuelve el token vacío, que es lo
    que el modo anónimo quiere mandar.
    """
    # Importados aquí y no arriba para que el microservicio arranque igual si el
    # cliente de SignalR falta: los cuatro endpoints de FastF1 no lo necesitan.
    import threading

    import requests
    from signalrcore.hub_connection_builder import HubConnectionBuilder
    from signalrcore.messages.completion_message import CompletionMessage

    # Pre-negociación: el feed exige la cookie que devuelve este OPTIONS.
    negotiated = requests.options(_LIVE_NEGOTIATE_URL, timeout=timeout)
    headers = {"Cookie": f"AWSALBCORS={negotiated.cookies['AWSALBCORS']}"}

    connection = (
        HubConnectionBuilder()
        .with_url(
            _LIVE_FEED_URL,
            options={
                "verify_ssl": True,
                "access_token_factory": lambda: "",
                "headers": headers,
            },
        )
        .build()
    )

    opened = threading.Event()
    captured: Dict[str, Any] = {}
    arrived = threading.Event()

    def _on_subscribed(msg: Any) -> None:
        if isinstance(msg, CompletionMessage) and isinstance(msg.result, dict):
            captured.update(msg.result)
            arrived.set()

    connection.on_open(opened.set)
    # Un manejador vacío para los deltas: llegan de todas formas mientras la
    # conexión vive, y sin él el cliente los trata como mensaje sin destino.
    connection.on("feed", lambda _msg: None)

    connection.start()
    try:
        if not opened.wait(timeout):
            raise TimeoutError("el feed no aceptó la conexión")
        connection.send("Subscribe", [_LIVE_TOPICS], on_invocation=_on_subscribed)
        if not arrived.wait(timeout):
            raise TimeoutError("el feed aceptó la conexión pero no mandó el estado")
    finally:
        threading.Thread(target=connection.stop, daemon=True).start()

    return captured


@app.get("/fastf1/live")
def live() -> Dict[str, Any]:
    """La sesión en marcha, su tabla de live timing y sus stints, desde el feed oficial.

    Devuelve ``{"session": …, "rows": [ … ], "stints": [ … ]}``. **La tabla vacía
    es la señal de que no hay sesión en directo**, por el mismo criterio que los
    otros cuatro endpoints: degradar es trabajo del backend, así que aquí una
    sesión sin datos no es un error. ``session`` puede ser ``null`` aunque haya
    filas, y al revés. Qué lleva cada parte, ``feed._feed_live``.

    Solo se traduce a ``503`` el fallo del propio feed —conexión rechazada o
    estado que no llega—, que es lo que ``Handler.Live.Context`` necesita
    distinguir para caer a su cache.
    """
    try:
        snapshot = _live_snapshot()
    except Exception as error:
        raise HTTPException(status_code=503, detail=f"feed no disponible: {error}")
    return _feed_live(snapshot)
