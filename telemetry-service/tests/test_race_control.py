"""``race_control.past_race_control`` y ``main.race_control``: los avisos de una sesión
pasada con las claves de los del feed, con filas y la página ``session_data`` de la P2 de
Qatar 2026 tal como las da FastF1.

Las pruebas del endpoint importan ``main`` (carga FastF1) con la caché en un directorio
temporal, y ni red ni calendario: la sesión, la página y la última carrera son falsas.
"""

import importlib
import json
import math
from datetime import datetime

import pandas as pd
import pytest
from fastapi import HTTPException
from fastf1.exceptions import DataNotLoadedError
from hypothesis import given
from hypothesis import strategies as st

from feed import _feed_race_control
from race_control import past_messages, past_race_control

# Dos filas de ``Session.race_control_messages`` de la P2 de Qatar 2026, tal como salen
# de ``to_dict("records")``: ``Sector`` es float con ``nan`` y ``Lap`` y ``RacingNumber``,
# objetos con ``None``. La tercera, la de un coche, tiene la forma que FastF1 documenta.
FILA_ACOLCHADO = {
    "Time": pd.Timestamp("2026-11-27 16:45:01"), "Category": "Other",
    "Message": "PINK HEAD PADDING MATERIAL MUST BE USED", "Status": None, "Flag": None,
    "Scope": None, "Sector": math.nan, "RacingNumber": None, "Lap": None,
}
FILA_AMARILLA = {
    "Time": pd.Timestamp("2026-11-27 17:30:44"), "Category": "Flag",
    "Message": "DOUBLE YELLOW IN TRACK SECTOR 10", "Status": None, "Flag": "DOUBLE YELLOW",
    "Scope": "Sector", "Sector": 10.0, "RacingNumber": None, "Lap": None,
}
FILA_COCHE = {
    "Time": pd.Timestamp("2026-11-27 17:41:09"), "Category": "Other",
    "Message": "CAR 16 (LEC) TIME 1:23.456 DELETED - TRACK LIMITS AT TURN 10 LAP 12",
    "Status": None, "Flag": None, "Scope": None, "Sector": math.nan,
    "RacingNumber": "16", "Lap": 12,
}

# La página ``session_data`` de esa P2: la serie mezcla estados de pista y de sesión.
PAGINA_P2 = {
    "Series": [],
    "StatusSeries": [
        {"Utc": "2026-11-27T16:40:05.7Z", "TrackStatus": "AllClear"},
        {"Utc": "2026-11-27T17:00:00.088Z", "SessionStatus": "Started"},
        {"Utc": "2026-11-27T17:28:12.561Z", "SessionStatus": "Aborted"},
        {"Utc": "2026-11-27T18:13:00.086Z", "SessionStatus": "Finished"},
        {"Utc": "2026-11-27T18:21:51.878Z", "SessionStatus": "Finalised"},
    ],
}

CLAVES = {"utc", "category", "message", "flag", "scope", "sector", "car", "lap", "status", "mode"}


def test_una_fila_sin_nada_mas_que_el_texto_sale_con_huecos_vacios():
    assert past_messages([FILA_ACOLCHADO]) == [{
        "utc": "2026-11-27T16:45:01", "category": "Other",
        "message": "PINK HEAD PADDING MATERIAL MUST BE USED", "flag": "", "scope": "",
        "sector": None, "car": "", "lap": None, "status": "", "mode": "",
    }]


def test_el_sector_y_la_vuelta_salen_enteros_y_el_coche_como_texto():
    amarilla, coche = past_messages([FILA_AMARILLA, FILA_COCHE])
    assert (amarilla["flag"], amarilla["scope"], amarilla["sector"]) == ("DOUBLE YELLOW", "Sector", 10)
    assert (coche["car"], coche["lap"], coche["sector"]) == ("16", 12, None)


def test_el_orden_de_fastf1_se_conserva():
    filas = [FILA_COCHE, FILA_ACOLCHADO, FILA_AMARILLA]
    assert [m["utc"] for m in past_messages(filas)] == [
        "2026-11-27T17:41:09", "2026-11-27T16:45:01", "2026-11-27T17:30:44"]


@pytest.mark.parametrize("hora", [pd.NaT, None, math.nan, "2026-11-27 17:00:00"])
def test_una_hora_que_no_es_un_instante_sale_vacia(hora):
    assert past_messages([{**FILA_AMARILLA, "Time": hora}])[0]["utc"] == ""


def test_las_claves_son_las_del_feed():
    del_feed = _feed_race_control({"RaceControlMessages": {"Messages": [{"Utc": "2026-11-27T17:30:44"}]}})
    assert set(past_messages([FILA_AMARILLA])[0]) == set(del_feed[0]) == CLAVES


def test_la_sesion_lleva_su_inicio_sus_estados_de_sesion_y_sus_avisos():
    salida = past_race_control(pd.Timestamp("2026-11-27 17:00:00"), [FILA_AMARILLA], PAGINA_P2)
    assert salida["start"] == "2026-11-27T17:00:00"
    assert salida["statuses"] == [
        {"utc": "2026-11-27T17:00:00.088Z", "status": "Started"},
        {"utc": "2026-11-27T17:28:12.561Z", "status": "Aborted"},
        {"utc": "2026-11-27T18:13:00.086Z", "status": "Finished"},
        {"utc": "2026-11-27T18:21:51.878Z", "status": "Finalised"},
    ]
    assert len(salida["messages"]) == 1


@pytest.mark.parametrize("pagina", [None, {}, [], {"StatusSeries": None}, "no es json"])
def test_sin_pagina_la_serie_sale_vacia(pagina):
    salida = past_race_control(pd.Timestamp("2026-11-27 17:00:00"), [], pagina)
    assert (salida["statuses"], salida["messages"]) == ([], [])


def test_sin_inicio_sale_vacio():
    assert past_race_control(pd.NaT, [], None)["start"] == ""


valor = st.one_of(
    st.none(), st.just(math.nan), st.text(max_size=8), st.integers(-5, 30),
    st.floats(allow_nan=True, allow_infinity=True), st.just(pd.NaT),
    st.datetimes(min_value=datetime(1990, 1, 1), max_value=datetime(2100, 1, 1)).map(pd.Timestamp),
)
fila = st.dictionaries(
    st.sampled_from(["Time", "Category", "Message", "Status", "Flag", "Scope", "Sector",
                     "RacingNumber", "Lap"]),
    valor,
)


@given(st.lists(fila, max_size=6))
def test_cualquier_fila_da_un_aviso_con_tipos_que_aeson_lee(filas):
    salida = past_messages(filas)
    assert len(salida) == len(filas)
    for aviso in salida:
        assert set(aviso) == CLAVES
        assert all(isinstance(aviso[k], str) for k in CLAVES - {"sector", "lap"})
        assert all(aviso[k] is None or isinstance(aviso[k], int) for k in ("sector", "lap"))
    json.dumps(salida, allow_nan=False)


# ── El endpoint ──────────────────────────────────────────────────────────────


@pytest.fixture(scope="module")
def main(tmp_path_factory):
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("FASTF1_CACHE", str(tmp_path_factory.mktemp("fastf1-cache")))
        yield importlib.import_module("main")


class Avisos:
    def __init__(self, filas):
        self.filas = filas

    def to_dict(self, orient):
        assert orient == "records"
        return self.filas


class Sesion:
    """Una sesión de FastF1 cargada solo con los avisos; con ``filas=None``, sin ellos."""

    api_path = "/static/2026/2026-11-29_Qatar_Grand_Prix/2026-11-27_Practice_2/"

    def __init__(self, filas):
        self.filas = filas
        self.date = pd.Timestamp("2026-11-27 17:00:00")
        self.cargas = []

    def load(self, **kwargs):
        self.cargas.append(kwargs)

    @property
    def race_control_messages(self):
        if self.filas is None:
            raise DataNotLoadedError("sin avisos")
        return Avisos(self.filas)


@pytest.fixture
def falsa(main, monkeypatch):
    """``get_session`` y ``fetch_page`` falsos; ``pedidas`` apunta qué sesión se pidió."""
    estado = type("Estado", (), {})()
    estado.sesion, estado.pagina, estado.pedidas = Sesion([FILA_AMARILLA]), PAGINA_P2, []

    def get_session(year, rnd, identifier):
        estado.pedidas.append((year, rnd, identifier))
        if isinstance(estado.sesion, Exception):
            raise estado.sesion
        return estado.sesion

    def fetch_page(path, name):
        assert (path, name) == (Sesion.api_path, "session_data")
        if isinstance(estado.pagina, Exception):
            raise estado.pagina
        return estado.pagina

    monkeypatch.setattr(main.fastf1, "get_session", get_session)
    monkeypatch.setattr(main, "fetch_page", fetch_page)
    monkeypatch.setattr(main, "_fresh_connections", lambda: None)
    monkeypatch.setattr(main, "_latest_race", lambda: (2026, 23))
    return estado


def test_carga_solo_los_avisos_y_da_la_sesion_entera(main, falsa):
    salida = main.race_control("2026-23-FP2")
    assert falsa.pedidas == [(2026, 23, "FP2")]
    assert falsa.sesion.cargas == [{"laps": False, "telemetry": False, "weather": False, "messages": True}]
    assert salida == past_race_control(falsa.sesion.date, [FILA_AMARILLA], PAGINA_P2)


def test_latest_es_la_ultima_carrera(main, falsa):
    main.race_control("latest")
    assert falsa.pedidas == [(2026, 23, "R")]


@pytest.mark.parametrize("clave", ["2026-23", "2026-x-R", "a-b-c-d"])
def test_una_clave_mal_formada_es_400(main, falsa, clave):
    with pytest.raises(HTTPException) as fallo:
        main.race_control(clave)
    assert fallo.value.status_code == 400
    assert falsa.pedidas == []


def test_una_sesion_que_fastf1_no_resuelve_es_404(main, falsa):
    falsa.sesion = ValueError("no existe")
    with pytest.raises(HTTPException) as fallo:
        main.race_control("2026-23-FP9")
    assert fallo.value.status_code == 404


def test_sin_avisos_cargados_la_lista_sale_vacia(main, falsa):
    falsa.sesion = Sesion(None)
    salida = main.race_control("2026-23-FP2")
    assert salida["messages"] == []
    assert len(salida["statuses"]) == 4


def test_si_la_pagina_falla_la_serie_sale_vacia(main, falsa):
    falsa.pagina = ConnectionError("sin red")
    salida = main.race_control("2026-23-FP2")
    assert salida["statuses"] == []
    assert len(salida["messages"]) == 1


@pytest.fixture
def cache_espia(main, monkeypatch, falsa):
    """Apunta con qué argumentos se abrió ``Cache.disabled`` y si ``load`` corrió dentro."""
    visto = {"args": None, "load_dentro": None}
    dentro = []

    class Disabled:
        def __init__(self, **kwargs):
            visto["args"] = kwargs

        def __enter__(self):
            dentro.append(True)

        def __exit__(self, *exc):
            dentro.pop()

    carga = falsa.sesion.load

    def load(**kwargs):
        visto["load_dentro"] = bool(dentro)
        carga(**kwargs)

    falsa.sesion.load = load
    monkeypatch.setattr(main.fastf1.Cache, "disabled", Disabled)
    return visto


def test_la_carga_va_sin_la_copia_procesada_de_fastf1(main, falsa, cache_espia):
    main.race_control("2026-23-FP2")
    assert cache_espia["args"] == {"disable_http_cache": False, "disable_func_cache": True}
    assert cache_espia["load_dentro"] is True


@pytest.mark.parametrize("pagina", [{"x": 1}, []])
def test_una_pagina_que_llega_y_no_se_entiende_avisa_en_el_log(main, falsa, capsys, pagina):
    falsa.pagina = pagina
    assert main.race_control("2026-23-FP2")["statuses"] == []
    assert "avisos de 2026-23-FP2: la página session_data llegó" in capsys.readouterr().err


def test_con_una_pagina_buena_o_sin_pagina_no_avisa(main, falsa, capsys):
    main.race_control("2026-23-FP2")
    falsa.pagina = ConnectionError("sin red")
    main.race_control("2026-23-FP2")
    assert capsys.readouterr().err == ""
