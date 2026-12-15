"""El feed en vivo traducido a las claves de los DTO de Haskell, sin efectos.

Lo puro de ``GET /fastf1/live``: qué temas se piden (``_LIVE_TOPICS``) y cómo se lee la
foto, que llega ya capturada (``main._live_snapshot``). No importa FastF1.
"""

from __future__ import annotations

import base64
import json
import zlib
from typing import Any, Dict, List, Optional, Tuple

from convert import _num, _text, _whole
from weather import weather_sample


# Lo que se pide en la suscripción, de todo lo que el feed publica. `_feed_rows`
# lee dos —`DriverList` y `TimingData`—; el resto lo consume el dato de sesión que
# viaja con la tabla, y los que hoy no lee nadie se piden igual para que ampliar la
# tabla no obligue a volver aquí.
#
# **Lo que cuesta pedir de más está medido** (2026-09-14, sin sesión en marcha,
# tres pasadas a cada lado): la foto pasa de 47,5 a 95,0 KB y el tiempo **no se
# mueve** —17,03 s de media contra 17,19, menos de lo que varían las pasadas entre
# sí—. O sea que el coste está en la conversación con el feed y no en los bytes, y
# el techo de 30 s de `Handler.Feed.Manager` conserva su margen.
#
# Y el peso de un topic depende de **cuándo** se pida, porque la foto trae estado
# acumulado: `RaceControlMessages` son 30 KB con la sesión acabada y menos de 1 KB
# antes de empezar.
#
# `LapCount` **solo existe en carrera** —57 mensajes en la carrera 11369 y ninguno
# en la clasificación 11365—, así que su ausencia en la foto es el caso normal y no
# un fallo del feed.
_LIVE_TOPICS = [
    "DriverList",
    "SessionInfo",
    "TimingData",
    "TimingAppData",
    "TimingStats",
    "LapCount",
    "TrackStatus",
    "RaceControlMessages",
    "ExtrapolatedClock",
    "SessionStatus",
    "SessionData",
    "WeatherData",
    "TeamRadio",
]


def _feed_text(value: Any) -> str:
    """Un campo del feed como texto, desenvolviendo la forma ``{"Value": …}``.

    El feed publica unos campos como cadena y otros como objeto con ``Value``
    dentro (``LastLapTime``, ``BestLapTime``). Lo que queda vacío sale ``"-"``,
    que es lo que ``Common.Types.LiveTimingRow`` usa para el hueco.
    """
    if isinstance(value, dict):
        value = value.get("Value")
    text = _text(value).strip()
    return text or "-"


def _feed_gaps(line: Dict[str, Any], part: Any) -> Tuple[str, str]:
    """Diferencia al mejor y al de delante de un coche, del feed.

    **Medido en la Qualy 11365 (2026-09-12):** las dos viven en ``Stats``, que es
    una lista **por segmento** (Q1, Q2, Q3), y ``SessionPart`` de ``TimingData``
    dice cuál mirar. Un piloto eliminado conserva las de su último segmento.

    **Medido en la carrera 11369 (2026-09-13):** no hay ``Stats`` ni
    ``SessionPart``, y las dos viven en la propia línea. ``GapToLeader`` llega
    siempre como cadena; ``IntervalToPositionAhead``, siempre como dict con
    ``Value``, que ``_feed_text`` desenvuelve.

    **Lo devuelto no siempre es una duración, y las dos no comparten unidad:**
    ``"LAP n"`` marca al coche que acaba de empezar la vuelta ``n`` —en la
    primera lo llevan varios y después solo el líder—; ``"3 L"`` es una
    diferencia en vueltas, y **cualquiera de las dos la toma** cuando el rival
    va doblado; y una línea sin diferencia las manda vacías, que salen como
    ``"-"``. Quien llame no puede parsearlas como tiempo sin mirar.

    **La diferencia en vueltas llega con dos formas, con y sin espacio, y se
    devuelve tal cual.** Medido en la carrera 11369: ``GapToLeader`` trae
    ``"1 L"`` 12 veces y ``"1L"`` 8, e ``IntervalToPositionAhead`` también trae
    las dos; las de dos cifras (``"14L"``, ``"26L"``) solo salieron sin espacio.
    Quien distinga vueltas de segundos tiene que aceptar las dos.
    """
    stats = line.get("Stats")
    if isinstance(stats, list) and stats:
        index = part - 1 if isinstance(part, int) and 1 <= part <= len(stats) else 0
        entry = stats[index] if isinstance(stats[index], dict) else {}
        return (
            _feed_text(entry.get("TimeDiffToFastest")),
            _feed_text(entry.get("TimeDifftoPositionAhead")),
        )
    return (
        _feed_text(line.get("GapToLeader")),
        _feed_text(line.get("IntervalToPositionAhead")),
    )


def _feed_part_best(line: Dict[str, Any], part: Any) -> str:
    """La mejor vuelta de un coche en la parte en curso de una clasificación.

    Vive en ``BestLapTimes``, una lista **por parte** (Q1, Q2, Q3), y ``SessionPart``
    dice cuál; medido en la clasificación del 2026-09-12. Fuera de una clasificación
    no hay lista, y sale **vacío**: «esta sesión no tiene partes». Un coche sin
    vuelta en la parte sale ``"-"``.
    """
    bests = line.get("BestLapTimes")
    if not isinstance(bests, list) or not isinstance(part, int) or not 1 <= part <= len(bests):
        return ""
    entry = bests[part - 1]
    return _feed_text(entry if isinstance(entry, dict) else None)


def _feed_part_bests(line: Dict[str, Any]) -> List[str]:
    """La mejor vuelta de un coche en cada parte de una clasificación, en orden.

    Una entrada por parte que el feed publica, ``"-"`` en la que no tiene vuelta.
    Fuera de una clasificación no hay ``BestLapTimes`` y sale la lista vacía.
    """
    bests = line.get("BestLapTimes")
    if not isinstance(bests, list):
        return []
    return [_feed_text(entry if isinstance(entry, dict) else None) for entry in bests]


def _feed_last_sectors(line: Dict[str, Any]) -> List[str]:
    """Los tres sectores de la última vuelta completa de un coche, como texto.

    Salen de ``Sectors[n].PreviousValue``; ``Value`` es el de la vuelta en curso. Tres
    entradas, ``"-"`` en el sector que no lo trae, y la lista vacía si la línea no trae
    ``Sectors``. **No comprueba que sumen la vuelta:** eso lo decide el backend.
    """
    sectors = line.get("Sectors")
    if isinstance(sectors, list):
        sectors = {str(i): sector for i, sector in enumerate(sectors)}
    if not isinstance(sectors, dict):
        return []
    out = []
    for i in range(3):
        sector = sectors.get(str(i))
        previous = sector.get("PreviousValue") if isinstance(sector, dict) else None
        out.append(_feed_text(previous))
    return out


def _by_index(entries: Any) -> Any:
    """Una lista o un dict por índice como dict ``{"0": …}``; otra cosa, ``None``."""
    if isinstance(entries, list):
        return {str(i): entry for i, entry in enumerate(entries)}
    return entries if isinstance(entries, dict) else None


def _feed_sector_marks(line: Dict[str, Any]) -> List[Dict[str, Any]]:
    """Los tres sectores de la vuelta en curso con sus marcas, para ``ltSectorMarks``.

    Cada uno lleva ``smValue``, ``smPrevious``, ``smOverall`` y ``smPersonal``; el
    sector que falta sale con los cuatro vacíos o ``False``. Sin ``Sectors``, la lista
    vacía.
    """
    sectors = _by_index(line.get("Sectors"))
    if sectors is None:
        return []
    out = []
    for i in range(3):
        sector = sectors.get(str(i))
        sector = sector if isinstance(sector, dict) else {}
        out.append(
            {
                "smValue": _text(sector.get("Value")),
                "smPrevious": _text(sector.get("PreviousValue")),
                "smOverall": bool(sector.get("OverallFastest")),
                "smPersonal": bool(sector.get("PersonalFastest")),
            }
        )
    return out


def _feed_sector_bests(stats_line: Any) -> List[str]:
    """Los tres mejores sectores de un coche en ``TimingStats``, como texto.

    ``"-"`` en el que no trae valor; la lista vacía si no hay línea o no trae
    ``BestSectors``.
    """
    if not isinstance(stats_line, dict):
        return []
    bests = _by_index(stats_line.get("BestSectors"))
    if bests is None:
        return []
    return [_feed_text(bests.get(str(i))) for i in range(3)]


def _feed_rows(snapshot: Dict[str, Any]) -> List[Dict[str, Any]]:
    """El snapshot del feed como las filas de ``Common.Types.LiveTimingRow``.

    Las claves son las del DTO de Haskell, igual que en los otros cuatro
    endpoints, para que el decode del backend sea directo.

    Tres decisiones de mapeo que conviene conocer:

    * **El líder lleva ``"LEADER"`` y ``"-"``**, como ya hace
      ``Handler.Live.Helper.assembleRows``: la tabla no puede decir dos cosas
      distintas según de dónde venga el dato.
    * **``KnockedOut`` no es un abandono.** Un eliminado de Q1 terminó su
      sesión; marcarlo haría creer en un incidente. ``Retired`` da ``Dnf``;
      ``Stopped`` solo cuando ``SessionInfo`` no dice libres ni clasificación
      (en carrera, y si la foto no dice la sesión), porque ahí un coche parado
      vuelve a salir. El feed no publica nada que distinga ``Dns`` de ``Dsq``.
    * **Un coche sin ``Position`` se omite**, por lo mismo que en
      ``assembleRows``: sin posición no hay fila que ordenar.
    """
    drivers = snapshot.get("DriverList") or {}
    timing = snapshot.get("TimingData") or {}
    lines = timing.get("Lines") or {}
    part = timing.get("SessionPart")
    stats = snapshot.get("TimingStats")
    stats_lines = stats.get("Lines") if isinstance(stats, dict) else None
    stats_lines = stats_lines if isinstance(stats_lines, dict) else {}
    session = snapshot.get("SessionInfo")
    kind = _text(session.get("Type")) if isinstance(session, dict) else ""
    stopped_ends = kind not in ("Practice", "Qualifying")

    rows: List[Dict[str, Any]] = []
    for number, line in lines.items():
        if not isinstance(line, dict):
            continue
        position = _num(line.get("Position"))
        if position is None:
            continue
        info = drivers.get(number) if isinstance(drivers, dict) else None
        info = info if isinstance(info, dict) else {}
        gap, interval = _feed_gaps(line, part)
        leader = int(position) == 1
        rows.append(
            {
                "ltPosition": int(position),
                "ltCar": str(number),
                "ltDriver": _text(info.get("Tla")) or str(number),
                "ltTeam": _text(info.get("TeamName")),
                "ltGap": "LEADER" if leader else gap,
                "ltInterval": "-" if leader else interval,
                "ltLastLap": _feed_text(line.get("LastLapTime")),
                "ltLastSectors": _feed_last_sectors(line),
                "ltSectorMarks": _feed_sector_marks(line),
                "ltSectorBests": _feed_sector_bests(stats_lines.get(number)),
                "ltStatus": (
                    "Dnf"
                    if line.get("Retired") or (stopped_ends and line.get("Stopped"))
                    else "Running"
                ),
                "ltBestLap": _feed_text(line.get("BestLapTime")),
                "ltPartBestLap": _feed_part_best(line, part),
                "ltPartBests": _feed_part_bests(line),
                "ltKnockedOut": bool(line.get("KnockedOut")),
                "ltCutoff": bool(line.get("Cutoff")),
            }
        )

    rows.sort(key=lambda row: row["ltPosition"])
    return rows


def _feed_stints(snapshot: Dict[str, Any]) -> List[Dict[str, Any]]:
    """Los stints de cada coche en ``TimingAppData``, con las claves de
    ``Common.Types.TyreStint`` más las del feed.

    Coches en orden de número y, dentro de cada uno, **un stint por entrada de
    ``Stints``** (lista, o diccionario por índice tras plegar), en su orden: no se
    omite ninguno, tampoco el ``UNKNOWN`` ni el de 0 vueltas, y el mismo juego tras
    parar sale aparte.

    * ``tsLaps`` son las vueltas **completadas** (``TotalLaps − StartLaps``): la
      empezada y no completada no cuenta.
    * **Un coche no suma más vueltas que su ``NumberOfLaps``** de ``TimingData``: lo
      que sobra se quita del último stint hacia atrás. Sin ese dato, sin tope.
    * ``tsStartLap`` es 1 más las vueltas de los anteriores y ``tsEndLap`` el inicio
      más las vueltas menos 1: un stint de 0 vueltas acaba antes de empezar.
    * ``tsAge`` es ``StartLaps``; ``tsNew`` y ``tsSameSet`` dicen si ``New`` es
      ``"true"`` y si ``TyresNotChanged`` es ``"1"``.
    * Un contador que falta o no es número cuenta 0, y las vueltas negativas que
      salgan de ahí **no se recortan**.
    * El stint en curso no lleva marca: si la sesión sigue, lo dice quien llama.
    """
    drivers = snapshot.get("DriverList") or {}
    timing_app = snapshot.get("TimingAppData") or {}
    lines = timing_app.get("Lines") or {}
    timing_lines = (snapshot.get("TimingData") or {}).get("Lines") or {}

    stints: List[Dict[str, Any]] = []
    for number in sorted(lines, key=lambda n: (_num(n) or 0, n)):
        line = lines[number]
        if not isinstance(line, dict):
            continue
        entries = line.get("Stints") or []
        if isinstance(entries, dict):
            entries = [entries[k] for k in sorted(entries, key=lambda k: _num(k) or 0)]
        info = drivers.get(number) if isinstance(drivers, dict) else None
        info = info if isinstance(info, dict) else {}
        driver = _text(info.get("Tla")) or str(number)
        entries = [entry if isinstance(entry, dict) else {} for entry in entries]
        ages = [int(_num(entry.get("StartLaps")) or 0) for entry in entries]
        counted = [
            int(_num(entry.get("TotalLaps")) or 0) - age for entry, age in zip(entries, ages)
        ]
        timing_line = timing_lines.get(number)
        cap = _num(timing_line.get("NumberOfLaps")) if isinstance(timing_line, dict) else None
        if cap is not None:
            counted = _capped(counted, int(cap))
        start = 1
        for entry, age, laps in zip(entries, ages, counted):
            stints.append(
                {
                    "tsDriver": driver,
                    "tsCar": str(number),
                    "tsCompound": _text(entry.get("Compound")),
                    "tsStartLap": start,
                    "tsEndLap": start + laps - 1,
                    "tsLaps": laps,
                    "tsAge": age,
                    "tsNew": _text(entry.get("New")) == "true",
                    "tsSameSet": _text(entry.get("TyresNotChanged")) == "1",
                }
            )
            start += laps
    return stints


def _capped(laps: List[int], cap: int) -> List[int]:
    """Las vueltas de cada stint sin pasar de ``cap`` en total: lo que sobra se quita del
    último hacia atrás, sin dejar ninguno por debajo de 0 ni tocar los que ya lo están."""
    out = list(laps)
    excess = sum(out) - cap
    for i in reversed(range(len(out))):
        if excess <= 0:
            break
        cut = min(excess, max(0, out[i]))
        out[i] -= cut
        excess -= cut
    return out


def _feed_flags(snapshot: Dict[str, Any]) -> List[Dict[str, str]]:
    """Los avisos de bandera de control de carrera, tal como llegan.

    Solo los transporta: quién cuenta y qué estado sale lo decide el backend
    (``Handler.Live.Helper.feedState``). **La lista trae también los de la
    sesión anterior** hasta el primer aviso de la nueva; los descarta el
    backend con la hora de inicio.
    """
    race_control = snapshot.get("RaceControlMessages")
    messages = race_control.get("Messages") if isinstance(race_control, dict) else None
    if isinstance(messages, dict):
        messages = list(messages.values())
    if not isinstance(messages, list):
        return []
    return [
        {
            "utc": _text(message.get("Utc")),
            "flag": _text(message.get("Flag")),
            "scope": _text(message.get("Scope")),
        }
        for message in messages
        if isinstance(message, dict) and _text(message.get("Category")) == "Flag"
    ]


def _feed_notices(snapshot: Dict[str, Any]) -> List[Dict[str, str]]:
    """Los avisos de control de carrera que no son de bandera, tal como llegan.

    Los de bandera viajan aparte (``_feed_flags``). Como allí, **la lista trae
    también los de la sesión anterior**, y cuáles cuentan lo decide el backend.
    """
    race_control = snapshot.get("RaceControlMessages")
    messages = race_control.get("Messages") if isinstance(race_control, dict) else None
    if isinstance(messages, dict):
        messages = list(messages.values())
    if not isinstance(messages, list):
        return []
    return [
        {
            "utc": _text(message.get("Utc")),
            "category": _text(message.get("Category")),
            "message": _text(message.get("Message")),
        }
        for message in messages
        if isinstance(message, dict) and _text(message.get("Category")) != "Flag"
    ]



def _feed_race_control(snapshot: Dict[str, Any]) -> List[Dict[str, Any]]:
    """Todos los avisos de control de carrera, de todas las categorías y con todos
    sus campos, en el orden en que llegan.

    Como ``_feed_flags`` y ``_feed_notices``, **la lista trae también los de la
    sesión anterior**, y entre sesiones los de otras categorías: qué ventana
    cuenta lo decide el backend. Lo que el aviso no trae sale ``""``, o ``None``
    en ``sector`` y ``lap``.
    """
    race_control = snapshot.get("RaceControlMessages")
    messages = race_control.get("Messages") if isinstance(race_control, dict) else None
    if isinstance(messages, dict):
        messages = list(messages.values())
    if not isinstance(messages, list):
        return []
    return [
        {
            "utc": _text(message.get("Utc")),
            "category": _text(message.get("Category")),
            "message": _text(message.get("Message")),
            "flag": _text(message.get("Flag")),
            "scope": _text(message.get("Scope")),
            "sector": _whole(message.get("Sector")),
            "car": _text(message.get("RacingNumber")),
            "lap": _whole(message.get("Lap")),
            "status": _text(message.get("Status")),
            "mode": _text(message.get("Mode")),
        }
        for message in messages
        if isinstance(message, dict)
    ]


def _feed_track(snapshot: Dict[str, Any]) -> Optional[Dict[str, str]]:
    """El estado de la pista tal como llega: el código (``"1"`` a ``"7"``) y su
    nombre (``"AllClear"``, ``"Yellow"``, ``"Red"``…). ``None`` sin el tema."""
    track = snapshot.get("TrackStatus")
    if not isinstance(track, dict):
        return None
    return {"status": _text(track.get("Status")), "message": _text(track.get("Message"))}


def _feed_status_series(snapshot: Dict[str, Any]) -> List[Dict[str, str]]:
    """Cada cambio de estado de la sesión con su hora (``SessionData.StatusSeries``),
    en el orden en que llegan: ``utc`` (``"2026-11-27T18:21:51.878Z"``) y ``status``
    (``"Started"``, ``"Finalised"``…). Solo los que traen ``SessionStatus``: los de
    la pista ya viajan en ``siTrack``.

    Como los avisos, **trae los de la sesión anterior** hasta que el feed vacía la
    serie al empezar la nueva: cuál cuenta lo decide el backend.
    """
    data = snapshot.get("SessionData")
    series = data.get("StatusSeries") if isinstance(data, dict) else None
    if isinstance(series, dict):
        series = list(series.values())
    if not isinstance(series, list):
        return []
    return [
        {"utc": _text(entry.get("Utc")), "status": _text(entry.get("SessionStatus"))}
        for entry in series
        if isinstance(entry, dict) and _text(entry.get("SessionStatus"))
    ]


def _feed_weather(snapshot: Dict[str, Any]) -> Optional[Dict[str, Any]]:
    """El último tiempo que publicó el feed (llega uno entero por minuto), con las claves
    de ``weather.weather_sample`` y **sin hora**: la foto no la trae. ``None`` si la foto
    no trae ``WeatherData``.
    """
    data = snapshot.get("WeatherData")
    return weather_sample(data) if isinstance(data, dict) else None


def _feed_team_radio(snapshot: Dict[str, Any]) -> List[Dict[str, Any]]:
    """Las capturas de radio de equipo, en el orden en que llegan, como
    ``{"utc", "car", "url"}``.

    Como ``_feed_race_control``, **la lista trae también las de la sesión
    anterior**: qué ventana cuenta lo decide el backend. ``utc`` son los 19
    primeros caracteres de ``Utc``; ``url`` sale ``""`` si falta
    ``SessionInfo.Path`` o el ``Path`` de la captura.
    """
    radio = snapshot.get("TeamRadio")
    captures = radio.get("Captures") if isinstance(radio, dict) else None
    if isinstance(captures, dict):
        captures = list(captures.values())
    if not isinstance(captures, list):
        return []
    info = snapshot.get("SessionInfo")
    base = _text(info.get("Path")) if isinstance(info, dict) else ""
    return [_radio_capture(base, capture) for capture in captures if isinstance(capture, dict)]


def _radio_capture(base: str, capture: Dict[str, Any]) -> Dict[str, Any]:
    """Una captura de radio como ``{"utc", "car", "url"}``; ``url`` sale ``""`` si falta
    ``base`` o el ``Path`` de la captura."""
    path = _text(capture.get("Path"))
    return {
        "utc": _text(capture.get("Utc"))[:19],
        "car": _text(capture.get("RacingNumber")),
        "url": "https://livetiming.formula1.com/static/" + base + path if base and path else "",
    }


def past_team_radio(api_path: str, entries: Any) -> List[Dict[str, Any]]:
    """Las capturas de radio de una sesión pasada, con la forma de ``_feed_team_radio``,
    a partir de la página ``team_radio`` tal como la devuelve ``fetch_page``
    (``[[marca, {"Captures": …}], …]``). ``None`` o lo que no sea lista da ``[]``; una
    entrada sin ``Captures`` se salta."""
    if not isinstance(entries, list):
        return []
    result: List[Dict[str, Any]] = []
    for entry in entries:
        payload = entry[1] if isinstance(entry, (list, tuple)) and len(entry) > 1 else None
        captures = payload.get("Captures") if isinstance(payload, dict) else None
        if isinstance(captures, dict):
            captures = list(captures.values())
        if not isinstance(captures, list):
            continue
        result.extend(_radio_capture(api_path, c) for c in captures if isinstance(c, dict))
    return result


def _feed_session(snapshot: Dict[str, Any]) -> Optional[Dict[str, Any]]:
    """Qué sesión anuncia el feed, con las claves de ``Handler.Feed.Helper``.

    Sale de nueve topics y ninguno se reordena ni se calcula: el reloj viaja
    **crudo** —el instante, el restante como texto y la marca— porque quien lo
    resuelve necesita saber cuándo está sirviendo, y eso no se sabe aquí. Lo
    mismo la hora de inicio (local, con su desfase aparte), los avisos de
    control de carrera (``_feed_flags``, ``_feed_notices`` y todos juntos en
    ``_feed_race_control``), el estado de la pista (``_feed_track``), los
    cambios de estado con su hora (``_feed_status_series``) y el tiempo
    (``_feed_weather``): qué sale de ellos lo decide el backend.

    ``None`` si la foto no trae ``SessionInfo``, y eso significa «el feed no
    anunció sesión», que no es lo mismo que anunciarla con los campos vacíos.
    No se ha observado nunca en las dos grabaciones.

    ``siCircuit`` solo va si ``Meeting`` trae ``Circuit.ShortName``.

    Dos ausencias que son el caso normal y no un fallo:

    * ``LapCount`` **solo existe en carrera**, así que cuatro de las cinco
      sesiones de un fin de semana llegan sin vuelta. Los dos campos van o no
      van juntos: una vuelta sin total no dice por dónde va la sesión.
    * ``ExtrapolatedClock`` puede faltar, y su marca puede faltar dentro de él;
      ausente se trata como **parado**, que es lo que el feed emitió en los dos
      únicos mensajes medidos sin ella.
    * La parte (``siPart``; ``0`` antes de empezar), cuántos entran en cada parte
      (``siEntries``) y el tiempo del 107 % (``siCutOffTime``) **solo existen en
      clasificación**. El tiempo se publica durante la primera parte, y la foto
      **conserva el último en las siguientes**: quién lo enseñe mira la parte.

    Y el estado sale del **campo** ``SessionStatus`` de ``SessionInfo``, no del
    topic homónimo, que es otro y cicla por segmento. El topic viaja aparte y
    crudo, en ``siTopicStatus``, solo si la foto lo trae: la foto da su valor de
    ese momento, **sin hora**.
    """
    info = snapshot.get("SessionInfo")
    if not isinstance(info, dict):
        return None

    meeting = info.get("Meeting")
    meeting = meeting if isinstance(meeting, dict) else {}

    session: Dict[str, Any] = {
        "siType": _text(info.get("Type")),
        "siName": _text(info.get("Name")),
        "siMeeting": _text(meeting.get("Name")),
        "siState": _text(info.get("SessionStatus")),
        "siStartDate": _text(info.get("StartDate")) or None,
        "siGmtOffset": _text(info.get("GmtOffset")) or None,
        "siFlags": _feed_flags(snapshot),
        "siNotices": _feed_notices(snapshot),
        "siRaceControl": _feed_race_control(snapshot),
        "siRadio": _feed_team_radio(snapshot),
        "siStatusSeries": _feed_status_series(snapshot),
        "siWeather": _feed_weather(snapshot),
    }

    circuit = meeting.get("Circuit")
    circuit = circuit if isinstance(circuit, dict) else {}
    short_name = _text(circuit.get("ShortName"))
    if short_name:
        session["siCircuit"] = short_name

    topic = snapshot.get("SessionStatus")
    topic_status = _text(topic.get("Status")) if isinstance(topic, dict) else ""
    if topic_status:
        session["siTopicStatus"] = topic_status

    laps = snapshot.get("LapCount")
    if isinstance(laps, dict):
        current = _num(laps.get("CurrentLap"))
        total = _num(laps.get("TotalLaps"))
        if current is not None and total is not None:
            session["siCurrentLap"] = int(current)
            session["siTotalLaps"] = int(total)

    clock = snapshot.get("ExtrapolatedClock")
    if isinstance(clock, dict):
        session["siClockUtc"] = _text(clock.get("Utc")) or None
        session["siClockRemaining"] = _text(clock.get("Remaining")) or None
        session["siClockRunning"] = bool(clock.get("Extrapolating"))

    timing = snapshot.get("TimingData")
    timing = timing if isinstance(timing, dict) else {}
    part = _num(timing.get("SessionPart"))
    if part is not None:
        session["siPart"] = int(part)
    entries = timing.get("NoEntries")
    if isinstance(entries, list):
        session["siEntries"] = [int(n) for n in map(_num, entries) if n is not None]
    cutoff = _text(timing.get("CutOffTime"))
    if cutoff:
        session["siCutOffTime"] = cutoff

    track = _feed_track(snapshot)
    if track is not None:
        session["siTrack"] = track

    return session


def _feed_live(snapshot: Dict[str, Any]) -> Dict[str, Any]:
    """La respuesta de ``GET /fastf1/live``: ``{"session": …, "rows": [ … ],
    "stints": [ … ]}``.

    Las tres partes salen de la **misma** foto, así que hablan del mismo instante:
    pedirlas por separado daría partes que pueden discrepar.
    """
    return {
        "session": _feed_session(snapshot),
        "rows": _feed_rows(snapshot),
        "stints": _feed_stints(snapshot),
    }


def _decode_z(raw: Any) -> Optional[Any]:
    """Decodifica una carga ``.z`` del feed (base64 de un deflate crudo con JSON dentro).
    ``None`` ante cualquier fallo.
    """
    try:
        return json.loads(zlib.decompress(base64.b64decode(raw), -zlib.MAX_WBITS))
    except Exception:
        return None


def _feed_positions(decoded: Any) -> Dict[str, Dict[str, Any]]:
    """``{coche: {"utc", "status", "x", "y", "z"}}`` con la última lectura de cada coche en
    ``decoded["Position"]``; ``utc`` son los 19 primeros caracteres de la marca de tiempo.
    Lo que no tenga la forma esperada se ignora.
    """
    out: Dict[str, Dict[str, Any]] = {}
    readings = decoded.get("Position") if isinstance(decoded, dict) else None
    for reading in readings if isinstance(readings, list) else []:
        if not isinstance(reading, dict):
            continue
        entries = reading.get("Entries")
        if not isinstance(entries, dict):
            continue
        utc = _text(reading.get("Timestamp"))[:19]
        for car, entry in entries.items():
            if isinstance(entry, dict):
                out[str(car)] = {
                    "utc": utc,
                    "status": _text(entry.get("Status")),
                    "x": entry.get("X"),
                    "y": entry.get("Y"),
                    "z": entry.get("Z"),
                }
    return out
