"""Compara los stints que ``feed._feed_stints`` saca de una grabación con los de FastF1 de
la misma sesión.

Pliega la grabación entera con ``fotos.plegar``, carga la sesión de FastF1 como la carga
el servicio (``main._resolve_session``, con su misma caché), saca sus stints con
``stints.session_stints``, empareja por coche e índice y le pone tipo a cada pareja
(``clasificar``). Imprime el total por tipo y cada diferencia. Un coche que no corre la
sesión (``fuera_de_la_sesion``) no se compara: se nombra aparte.

Uso, desde la raíz del repositorio y **fuera de sesión**, cuando FastF1 ya publicó la
sesión; ``<sesión>`` es ``AÑO-RONDA-SESIÓN`` (``2026-13-R``, ``2026-13-Q``) o ``latest``::

    nix develop .#telemetry -c python telemetry-service/tests/compara_stints.py <grabación> <sesión>
"""

from __future__ import annotations

import os
import sys
from collections import Counter, defaultdict
from pathlib import Path
from typing import Any, Dict, Iterable, List, Set, Tuple

AQUI = Path(__file__).resolve().parent

sys.path.insert(0, str(AQUI.parent))

from convert import _whole
from feed import _feed_stints
from fotos import mensajes, plegar
from stints import session_stints

TEMAS = ("DriverList", "TimingAppData", "TimingData", "SessionStatus")

IGUAL = "igual"
FALTA_FASTF1 = "falta en FastF1"
FALTA_FEED = "falta en el feed"
OTRO_COMPUESTO = "otro compuesto"
CORTADA = "grabación cortada"
NO_COMPLETADA = "vuelta no completada"
LONGITUD_1 = "longitud ±1"
LONGITUD = "longitud distinta"
ARRASTRE = "arrastre"
INICIO = "inicio corrido"

# En el orden en que `clasificar` los prueba: gana el primero que se cumple.
TIPOS = [
    IGUAL, FALTA_FASTF1, FALTA_FEED, OTRO_COMPUESTO, CORTADA, NO_COMPLETADA, LONGITUD_1, LONGITUD, ARRASTRE, INICIO
]


def clasificar(
    feed: List[Dict[str, Any]], de_fastf1: List[Dict[str, Any]], sin_tiempo: Set[int], cortada: bool
) -> List[str]:
    """El tipo de cada pareja de stints de **un** coche, emparejados por índice: una
    entrada por índice hasta el más largo de los dos lados.

    ``feed`` son sus stints de ``_feed_stints``; ``de_fastf1``, los de
    ``stints.session_stints`` en orden de stint; ``sin_tiempo``, sus vueltas de FastF1 sin
    tiempo ni S3 (``sin_tiempo_de``); y
    ``cortada``, que la grabación no llegó a ``Finished``. Gana el primer tipo que se cumple,
    en el orden de ``TIPOS``:

    * **vuelta no completada**: FastF1 una vuelta más largo y su última, en ``sin_tiempo``.
    * **grabación cortada**: el último stint del feed, si ``cortada``.
    * La longitud se compara antes que el inicio. Con la misma longitud, **arrastre** es un
      inicio corrido exactamente lo que suman las diferencias de longitud de los stints
      anteriores del coche; si no, **inicio corrido**.
    """
    tipos: List[str] = []
    arrastre = 0
    for i in range(max(len(feed), len(de_fastf1))):
        if i >= len(de_fastf1):
            tipos.append(FALTA_FASTF1)
            continue
        if i >= len(feed):
            tipos.append(FALTA_FEED)
            continue
        cf, af, bf = feed[i]["tsCompound"], feed[i]["tsStartLap"], feed[i]["tsEndLap"]
        co, ao, bo = de_fastf1[i]["compound"], de_fastf1[i]["lap_start"], de_fastf1[i]["lap_end"]
        diferencia = (bo - ao) - (bf - af)
        if (cf, af, bf) == (co, ao, bo):
            tipos.append(IGUAL)
        elif cf != co:
            tipos.append(OTRO_COMPUESTO)
        elif cortada and i == len(feed) - 1:
            tipos.append(CORTADA)
        elif diferencia == 1 and bo in sin_tiempo:
            tipos.append(NO_COMPLETADA)
        elif abs(diferencia) == 1:
            tipos.append(LONGITUD_1)
        elif diferencia != 0:
            tipos.append(LONGITUD)
        elif ao - af == arrastre:
            tipos.append(ARRASTRE)
        else:
            tipos.append(INICIO)
        arrastre += diferencia
    return tipos


def leer(grabacion: Path) -> Tuple[Dict[str, Any], bool, Set[str]]:
    """El estado final de la grabación, si quedó cortada —sin ``Finished`` en las
    actualizaciones de ``SessionStatus`` (la foto inicial trae el de la sesión anterior)— y
    los coches que recibieron el reinicio ``Stints: []`` en una actualización de
    ``TimingAppData`` (el de la foto inicial no cuenta)."""
    estado: Dict[str, Any] = {}
    cortada = True
    reiniciados: Set[str] = set()
    for topic, cuerpo, marca in mensajes(grabacion, TEMAS):
        if topic == "SessionStatus":
            if marca and isinstance(cuerpo, dict) and cuerpo.get("Status") == "Finished":
                cortada = False
            continue
        if topic == "TimingAppData" and marca and isinstance(cuerpo, dict):
            for coche, linea in (cuerpo.get("Lines") or {}).items():
                if isinstance(linea, dict) and linea.get("Stints") == []:
                    reiniciados.add(coche)
        estado[topic] = plegar(estado[topic], cuerpo) if topic in estado else cuerpo
    return estado, cortada, reiniciados


def fuera_de_la_sesion(coches: Set[str], reiniciados: Set[str]) -> Set[str]:
    """Los ``coches`` que no recibieron el reinicio de la sesión: el plegado los arrastra de
    la anterior y la foto del servidor no. Sin ningún reinicio (la grabación empezó con la
    sesión en marcha), ninguno."""
    return coches - reiniciados if reiniciados else set()


def _falta(valor: Any) -> bool:
    return valor is None or valor != valor


def sin_tiempo_de(vueltas: Iterable[Dict[str, Any]]) -> Dict[str, Set[int]]:
    """Por coche (su número en texto), las vueltas sin ``lap_time`` **ni** ``sector_3``
    (``None``, ``NaN`` o ``NaT``). Una vuelta sin número no entra."""
    salida: Dict[str, Set[int]] = defaultdict(set)
    for vuelta in vueltas:
        numero = _whole(vuelta.get("lap"))
        if numero is not None and _falta(vuelta.get("lap_time")) and _falta(vuelta.get("sector_3")):
            salida[str(vuelta["number"])].add(numero)
    return salida


def cargar_fastf1(sesion: str) -> Tuple[List[Dict[str, Any]], Dict[str, Set[int]]]:
    """Los stints de ``sesion`` (``stints.session_stints``) y sus vueltas sin tiempo
    (``sin_tiempo_de``), con la sesión cargada por ``main._resolve_session``. Pide a la
    red lo que no esté en la caché del servicio."""
    os.environ.setdefault("FASTF1_CACHE", str(AQUI.parent / ".fastf1-cache"))
    import main
    from fastf1.exceptions import DataNotLoadedError

    cargada = main._resolve_session(sesion)
    try:
        filas = cargada.laps
    except DataNotLoadedError:
        return [], {}
    vueltas = [
        {
            "number": str(r["DriverNumber"]),
            "lap": r.get("LapNumber"),
            "lap_time": r.get("LapTime"),
            "sector_3": r.get("Sector3Time"),
        }
        for _, r in filas.iterrows()
    ]
    return session_stints(main._stint_laps(cargada)), sin_tiempo_de(vueltas)


def tramo(compuesto: Any, inicio: Any, fin: Any) -> str:
    return f"{compuesto} {inicio}–{fin}"


def comparar(grabacion: Path, sesion: str) -> None:
    estado, cortada, reiniciados = leer(grabacion)
    del_feed: Dict[str, List[Dict[str, Any]]] = defaultdict(list)
    for stint in _feed_stints(estado):
        del_feed[stint["tsCar"]].append(stint)
    fuera = fuera_de_la_sesion(set(del_feed), reiniciados)
    for coche in fuera:
        del del_feed[coche]

    stints, sin_tiempo = cargar_fastf1(sesion)
    del_otro: Dict[str, List[Dict[str, Any]]] = defaultdict(list)
    for stint in stints:
        del_otro[str(stint["driver_number"])].append(stint)

    total: Counter = Counter()
    for coche in sorted(set(del_feed) | set(del_otro), key=int):
        suyos, ajenos = del_feed[coche], del_otro[coche]
        for i, tipo in enumerate(clasificar(suyos, ajenos, sin_tiempo.get(coche, set()), cortada)):
            total[tipo] += 1
            if tipo == IGUAL:
                continue
            s = suyos[i] if i < len(suyos) else None
            o = ajenos[i] if i < len(ajenos) else None
            lado_feed = tramo(s["tsCompound"], s["tsStartLap"], s["tsEndLap"]) if s else "—"
            lado_fastf1 = tramo(o["compound"], o["lap_start"], o["lap_end"]) if o else "—"
            print(f"#{coche} stint {i + 1}: feed {lado_feed} | FastF1 {lado_fastf1} → {tipo}")

    for coche in sorted(fuera, key=int):
        print(f"fuera de la sesión: #{coche} (sin el reinicio de Stints)")
    print(f"{grabacion.name} ({sesion}): {'cortada' if cortada else 'con Finished'}")
    print(f"iguales {total[IGUAL]}, distintos {sum(total.values()) - total[IGUAL]}")
    for tipo in TIPOS[1:]:
        if total[tipo]:
            print(f"  {tipo}: {total[tipo]}")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        sys.exit(__doc__)
    comparar(Path(sys.argv[1]), sys.argv[2])
