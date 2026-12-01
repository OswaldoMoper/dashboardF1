"""``weather`` y ``main.weather``: el tiempo de una sesión pasada con su hora en UTC, con
filas de ``Session.weather_data`` y entradas de la página ``heartbeat`` de la P2 de Qatar
2026 tal como las da FastF1.

Las pruebas del endpoint importan ``main`` (carga FastF1) con la caché en un directorio
temporal, y ni red ni calendario: la sesión y la página son falsas.
"""

import importlib
import json
import math
from datetime import datetime, timedelta

import numpy as np
import pandas as pd
import pytest
from fastapi import HTTPException
from fastf1.exceptions import DataNotLoadedError
from hypothesis import given
from hypothesis import strategies as st

from weather import past_weather, session_t0, weather_sample

# Las dos primeras filas de ``weather_data`` de la P2 de Qatar 2026 (``to_dict("records")``).
FILA_1 = {
    "Time": pd.Timedelta("0 days 00:00:26.259"), "AirTemp": 24.8, "Humidity": 69.1,
    "Pressure": 1017.7, "Rainfall": np.False_, "TrackTemp": 28.2,
    "WindDirection": np.int64(274), "WindSpeed": 0.3,
}
FILA_2 = {**FILA_1, "Time": pd.Timedelta("0 days 00:01:26.259"), "Humidity": 69.3,
          "WindDirection": np.int64(290), "WindSpeed": 0.5}

# La página ``heartbeat`` de esa P2: la primera entrada, una de en medio y una de las 80
# del final, con el tiempo de sesión ya fijo.
HEARTBEAT_P2 = [
    ["00:00:13.024", {"Utc": "2026-11-27T16:45:15.6095056Z"}],
    ["01:04:45.311", {"Utc": "2026-11-27T17:49:47.6992857Z"}],
    ["01:36:53.547", {"Utc": "2026-11-27T18:41:49.4478954Z"}],
]
T0_P2 = datetime(2026, 11, 27, 16, 45, 2, 585505)


def test_t0_es_la_primera_entrada_y_no_la_del_final():
    assert session_t0(HEARTBEAT_P2) == T0_P2
    assert session_t0(HEARTBEAT_P2[2:]) == datetime(2026, 11, 27, 17, 4, 55, 900895)


@pytest.mark.parametrize("pagina", [None, {}, [], "texto", [["sin hora"]],
                                    [["00:00:13.024", {}]], [["13 s", {"Utc": "2026-11-27T16:45:15Z"}]],
                                    [["00:00:13.024", {"Utc": "27/11/2026"}]]])
def test_sin_entrada_legible_no_hay_t0(pagina):
    assert session_t0(pagina) is None


def test_salta_las_entradas_ilegibles_hasta_la_primera_buena():
    assert session_t0([["x", {"Utc": "y"}], "basura"] + HEARTBEAT_P2) == T0_P2


def test_un_utc_sin_fraccion_o_con_menos_de_seis_cifras_tambien_se_lee():
    assert session_t0([["00:00:10", {"Utc": "2026-11-27T16:45:15Z"}]]) == datetime(2026, 11, 27, 16, 45, 5)
    assert session_t0([["00:00:00", {"Utc": "2026-11-27T16:45:15.7Z"}]]) == datetime(2026, 11, 27, 16, 45, 15, 700000)


def test_cada_fila_lleva_su_hora_en_utc_y_los_siete_datos():
    assert past_weather([FILA_1, FILA_2], T0_P2) == [
        {"utc": "2026-11-27T16:45:28", "air_temp": 24.8, "track_temp": 28.2, "humidity": 69.1,
         "pressure": 1017.7, "wind_speed": 0.3, "wind_direction": 274, "rainfall": False},
        {"utc": "2026-11-27T16:46:28", "air_temp": 24.8, "track_temp": 28.2, "humidity": 69.3,
         "pressure": 1017.7, "wind_speed": 0.5, "wind_direction": 290, "rainfall": False},
    ]


def test_sin_t0_no_sale_ninguna():
    assert past_weather([FILA_1], None) == []


@pytest.mark.parametrize("hora", [pd.NaT, None, math.nan, "00:00:26"])
def test_una_fila_sin_tiempo_de_sesion_no_sale(hora):
    assert past_weather([{**FILA_1, "Time": hora}, FILA_2], T0_P2)[0]["utc"] == "2026-11-27T16:46:28"


def test_la_lluvia_del_feed_y_la_de_fastf1_se_leen_igual():
    del_feed = {"AirTemp": "24.5", "Humidity": "38.4", "Pressure": "781.6", "Rainfall": "1",
                "TrackTemp": "37.2", "WindDirection": "286", "WindSpeed": "2.6", "_kf": True}
    assert weather_sample(del_feed) == {
        "air_temp": 24.5, "track_temp": 37.2, "humidity": 38.4, "pressure": 781.6,
        "wind_speed": 2.6, "wind_direction": 286, "rainfall": True}
    assert weather_sample({"Rainfall": "0"})["rainfall"] is False
    assert weather_sample({"Rainfall": np.True_})["rainfall"] is True


def test_lo_que_falta_sale_none():
    assert set(weather_sample({}).values()) == {None}
    assert weather_sample({"AirTemp": math.nan, "Rainfall": math.nan, "WindDirection": ""}) \
        == {**weather_sample({}), "rainfall": None}


valor = st.one_of(st.none(), st.just(math.nan), st.text(max_size=6), st.integers(-10, 400),
                  st.floats(allow_nan=True, allow_infinity=True), st.booleans())


@given(st.lists(st.dictionaries(st.sampled_from(
    ["Time", "AirTemp", "TrackTemp", "Humidity", "Pressure", "WindSpeed", "WindDirection", "Rainfall"]),
    st.one_of(valor, st.timedeltas(min_value=timedelta(0), max_value=timedelta(hours=4)).map(pd.Timedelta))),
    max_size=6))
def test_cualquier_fila_da_una_muestra_que_aeson_lee(filas):
    salida = past_weather(filas, T0_P2)
    for muestra in salida:
        assert isinstance(muestra["utc"], str) and len(muestra["utc"]) == 19
        assert all(muestra[k] is None or isinstance(muestra[k], float)
                   for k in ("air_temp", "track_temp", "humidity", "pressure", "wind_speed"))
        assert muestra["wind_direction"] is None or isinstance(muestra["wind_direction"], int)
        assert muestra["rainfall"] is None or isinstance(muestra["rainfall"], bool)
    json.dumps(salida, allow_nan=False)


# ── El endpoint ──────────────────────────────────────────────────────────────


@pytest.fixture(scope="module")
def main(tmp_path_factory):
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("FASTF1_CACHE", str(tmp_path_factory.mktemp("fastf1-cache")))
        yield importlib.import_module("main")


class Filas:
    def __init__(self, filas):
        self.filas = filas

    def to_dict(self, orient):
        assert orient == "records"
        return self.filas


class Sesion:
    """Una sesión de FastF1 cargada solo con el tiempo; con ``filas=None``, sin él."""

    api_path = "/static/2026/2026-11-29_Qatar_Grand_Prix/2026-11-27_Practice_2/"

    def __init__(self, filas):
        self.filas = filas
        self.cargas = []

    def load(self, **kwargs):
        self.cargas.append(kwargs)

    @property
    def weather_data(self):
        if self.filas is None:
            raise DataNotLoadedError("sin tiempo")
        return Filas(self.filas)


@pytest.fixture
def falsa(main, monkeypatch):
    """``get_session`` y ``fetch_page`` falsos; ``pedidas`` apunta qué sesión se pidió."""
    estado = type("Estado", (), {})()
    estado.sesion, estado.pagina, estado.pedidas = Sesion([FILA_1, FILA_2]), HEARTBEAT_P2, []

    def get_session(year, rnd, identifier):
        estado.pedidas.append((year, rnd, identifier))
        if isinstance(estado.sesion, Exception):
            raise estado.sesion
        return estado.sesion

    def fetch_page(path, name):
        assert (path, name) == (Sesion.api_path, "heartbeat")
        if isinstance(estado.pagina, Exception):
            raise estado.pagina
        return estado.pagina

    monkeypatch.setattr(main.fastf1, "get_session", get_session)
    monkeypatch.setattr(main, "fetch_page", fetch_page)
    monkeypatch.setattr(main, "_fresh_connections", lambda: None)
    monkeypatch.setattr(main, "_latest_race", lambda: (2026, 23))
    return estado


def test_carga_solo_el_tiempo_y_da_las_muestras_con_su_hora(main, falsa):
    salida = main.weather("2026-22-FP2")
    assert falsa.pedidas == [(2026, 22, "FP2")]
    assert falsa.sesion.cargas == [{"laps": False, "telemetry": False, "weather": True, "messages": False}]
    assert salida == {"samples": past_weather([FILA_1, FILA_2], T0_P2)}


def test_latest_es_la_ultima_carrera(main, falsa):
    main.weather("latest")
    assert falsa.pedidas == [(2026, 23, "R")]


@pytest.mark.parametrize("clave", ["2026-22", "2026-x-R"])
def test_una_clave_mal_formada_es_400(main, falsa, clave):
    with pytest.raises(HTTPException) as fallo:
        main.weather(clave)
    assert fallo.value.status_code == 400


def test_una_sesion_que_fastf1_no_resuelve_es_404(main, falsa):
    falsa.sesion = ValueError("no existe")
    with pytest.raises(HTTPException) as fallo:
        main.weather("2026-22-FP9")
    assert fallo.value.status_code == 404


def test_sin_tiempo_cargado_o_sin_heartbeat_no_hay_muestras(main, falsa):
    falsa.sesion = Sesion(None)
    assert main.weather("2026-22-FP2") == {"samples": []}
    falsa.sesion, falsa.pagina = Sesion([FILA_1]), ConnectionError("sin red")
    assert main.weather("2026-22-FP2") == {"samples": []}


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
    main.weather("2026-22-FP2")
    assert cache_espia["args"] == {"disable_http_cache": False, "disable_func_cache": True}
    assert cache_espia["load_dentro"] is True


@pytest.mark.parametrize("pagina", [{"x": 1}, []])
def test_una_pagina_que_llega_y_no_se_entiende_avisa_en_el_log(main, falsa, capsys, pagina):
    falsa.pagina = pagina
    main.weather("2026-22-FP2")
    assert "tiempo de 2026-22-FP2: la página heartbeat llegó" in capsys.readouterr().err


def test_con_una_pagina_buena_o_sin_pagina_no_avisa(main, falsa, capsys):
    main.weather("2026-22-FP2")
    falsa.pagina = ConnectionError("sin red")
    main.weather("2026-22-FP2")
    assert capsys.readouterr().err == ""
