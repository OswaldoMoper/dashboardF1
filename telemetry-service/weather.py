"""El tiempo de una sesión pasada, una muestra por fila de ``Session.weather_data``, con su
hora en UTC.

FastF1 fecha cada fila en tiempo de sesión; la hora en UTC sale de la página ``heartbeat``,
cuyas entradas llevan las dos (``session_t0``).

Pura: recibe filas ya sacadas de FastF1 y no importa FastF1.
"""

from __future__ import annotations

from datetime import datetime, timedelta
from typing import Any, Dict, Iterable, List, Optional

from convert import _num
from feed import _whole


def _session_time(text: Any) -> Optional[timedelta]:
    """``"01:04:45.311"`` como ``timedelta``; ``None`` si no tiene esa forma."""
    try:
        hours, minutes, seconds = str(text).split(":")
        return timedelta(hours=int(hours), minutes=int(minutes), seconds=float(seconds))
    except (TypeError, ValueError):
        return None


def _instant(text: Any) -> Optional[datetime]:
    """``"2026-11-27T16:45:15.6095056Z"`` como instante UTC sin zona; la fracción, a
    microsegundos. ``None`` si no se lee."""
    try:
        whole, _, fraction = str(text).rstrip("Z").partition(".")
        out = datetime.fromisoformat(whole)
    except ValueError:
        return None
    if fraction:
        if not fraction.isdigit():
            return None
        out += timedelta(microseconds=int(fraction[:6].ljust(6, "0")))
    return out


def session_t0(heartbeat: Any) -> Optional[datetime]:
    """El instante UTC en que el tiempo de sesión vale cero, de la **primera** entrada
    legible de la página ``heartbeat`` (``[tiempo de sesión, {"Utc": …}]``).

    La primera y no la última: tras el ``Finalised`` el tiempo de sesión se queda fijo y
    el ``Utc`` sigue (medido en la P2 de Qatar 2026: 80 entradas así al final). ``None``
    sin página o sin ninguna entrada legible.
    """
    if not isinstance(heartbeat, list):
        return None
    for entry in heartbeat:
        if not isinstance(entry, (list, tuple)) or len(entry) < 2 or not isinstance(entry[1], dict):
            continue
        elapsed, at = _session_time(entry[0]), _instant(entry[1].get("Utc"))
        if elapsed is not None and at is not None:
            return at - elapsed
    return None


def _rain(value: Any) -> Optional[bool]:
    """``Rainfall`` de FastF1 (booleano) o del feed (``"0"``/``"1"``); ``None`` si falta."""
    if isinstance(value, str):
        number = _num(value)
        return None if number is None else number != 0
    if value is None or value != value:
        return None
    return bool(value)


def weather_sample(values: Dict[str, Any]) -> Dict[str, Any]:
    """Los siete datos de una muestra con los nombres de FastF1 y del feed (``AirTemp``,
    ``TrackTemp``, ``Humidity``, ``Pressure``, ``WindSpeed``, ``WindDirection``,
    ``Rainfall``), sin la hora. Lo que falta o no es número sale ``None``."""
    return {
        "air_temp": _num(values.get("AirTemp")),
        "track_temp": _num(values.get("TrackTemp")),
        "humidity": _num(values.get("Humidity")),
        "pressure": _num(values.get("Pressure")),
        "wind_speed": _num(values.get("WindSpeed")),
        "wind_direction": _whole(values.get("WindDirection")),
        "rainfall": _rain(values.get("Rainfall")),
    }


def past_weather(rows: Iterable[Dict[str, Any]], t0: Optional[datetime]) -> List[Dict[str, Any]]:
    """Una muestra por fila, en el orden de FastF1, con ``utc`` (``t0`` más su ``Time``,
    al segundo y sin zona: ``2026-11-27T16:45:28``) y los datos de ``weather_sample``.

    Sin ``t0`` no hay hora que dar y sale ``[]``; una fila sin ``Time`` no sale.
    """
    if t0 is None:
        return []
    out = []
    for row in rows:
        elapsed = row.get("Time")
        try:
            at = t0 + elapsed
            utc = at.strftime("%Y-%m-%dT%H:%M:%S")
        except (TypeError, ValueError):
            continue
        out.append({"utc": utc, **weather_sample(row)})
    return out
