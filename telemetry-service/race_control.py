"""Los avisos de control de carrera de una sesión pasada, con las mismas claves que los del
feed (``feed._feed_race_control``) y la serie de estados con las de
``feed._feed_status_series``.

Pura: recibe filas ya sacadas de FastF1 y no importa FastF1.
"""

from __future__ import annotations

from typing import Any, Dict, Iterable, List

from convert import _text
from feed import _feed_status_series, _whole


def _utc(value: Any) -> str:
    """Un instante de FastF1 (``Timestamp`` en UTC sin zona) con la forma del ``Utc`` de los
    avisos del feed, sin zona y al segundo: ``2026-11-27T17:30:44``; ``""`` si falta."""
    try:
        return value.strftime("%Y-%m-%dT%H:%M:%S")
    except (AttributeError, ValueError):
        return ""


def past_messages(rows: Iterable[Dict[str, Any]]) -> List[Dict[str, Any]]:
    """Un aviso por fila de ``Session.race_control_messages``, en el orden de FastF1.

    FastF1 no trae ``Mode``: sale ``""``. Lo que falta sale ``""``, o ``None`` en
    ``sector`` y ``lap``, como en el feed.
    """
    return [
        {
            "utc": _utc(row.get("Time")),
            "category": _text(row.get("Category")),
            "message": _text(row.get("Message")),
            "flag": _text(row.get("Flag")),
            "scope": _text(row.get("Scope")),
            "sector": _whole(row.get("Sector")),
            "car": _text(row.get("RacingNumber")),
            "lap": _whole(row.get("Lap")),
            "status": _text(row.get("Status")),
            "mode": "",
        }
        for row in rows
    ]


def past_race_control(start: Any, rows: Iterable[Dict[str, Any]], session_data: Any) -> Dict[str, Any]:
    """``{"start": …, "statuses": […], "messages": […]}``: el inicio de la sesión
    (``Session.date``, con la forma de ``_utc``), la serie de estados de la página
    ``session_data`` y todos los avisos.

    Como en el directo, **qué ventana cuenta lo decide el backend**: aquí no se filtra
    nada. Sin ``session_data`` la serie sale ``[]``.
    """
    return {
        "start": _utc(start),
        "statuses": _feed_status_series({"SessionData": session_data}),
        "messages": past_messages(rows),
    }
