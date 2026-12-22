"""``main.last_flying`` y el parámetro ``laps`` de la comparación: qué vuelta es la última
lanzada de un coche y qué vuelta lleva cada uno. Con vueltas y sesiones falsas, sin red.

Importa ``main`` (carga FastF1) con la caché en un directorio temporal.
"""

import importlib
from types import SimpleNamespace

import pandas as pd
import pytest
from fastapi import HTTPException
from fastf1.core import Laps


@pytest.fixture(scope="module")
def main(tmp_path_factory):
    with pytest.MonkeyPatch.context() as mp:
        mp.setenv("FASTF1_CACHE", str(tmp_path_factory.mktemp("fastf1-cache")))
        yield importlib.import_module("main")


# El coche 10 en la clasificación de Azerbaiyán 2026: (segundos, si toca boxes), de la
# vuelta 1 a la 20. La 19 enfría sin pasar por boxes.
BAKU = [
    (None, True), (120.342, False), (107.108, False), (134.065, True), (145.598, True),
    (122.298, False), (105.277, False), (129.828, False), (104.489, False), (139.702, True),
    (None, True), (122.842, False), (104.106, False), (149.593, False), (120.14, True),
    (None, True), (118.168, False), (104.047, False), (135.893, False), (None, True),
]


def test_en_clasificacion_ni_la_entrada_a_boxes_ni_la_de_enfriar(main):
    assert main.last_flying([(t, t is not None, pits) for t, pits in BAKU]) == 17


@pytest.mark.parametrize(
    "vueltas, esperada",
    [
        ([], None),
        ([(None, False, False)], None),
        # Justo en el 107 % cuenta; por encima, no.
        ([(100.0, True, False), (107.0, True, False)], 1),
        ([(100.0, True, False), (107.001, True, False)], 0),
        # Sin un sector o por boxes no es lanzada, por rápida que sea.
        ([(100.0, True, False), (100.0, False, False)], 0),
        ([(100.0, True, False), (100.0, True, True)], 0),
        # La mejor cuenta aunque no sea lanzada, y puede dejar al coche sin ninguna.
        ([(100.0, True, False), (90.0, False, False)], None),
    ],
)
def test_los_bordes_de_la_regla(main, vueltas, esperada):
    assert main.last_flying(vueltas) == esperada


@pytest.fixture
def pedir(main, monkeypatch):
    """``main.comparison`` sin trazas sobre dos coches con las mismas tres vueltas, en
    desorden: la 1, la más rápida; la 2, la última lanzada; la 3, la entrada a boxes. Da
    el tiempo de cada coche."""
    filas = [
        {
            "DriverNumber": coche,
            "Driver": coche,
            "LapNumber": n,
            "LapTime": pd.Timedelta(seconds=s),
            "Sector1Time": pd.Timedelta(seconds=30),
            "Sector2Time": pd.Timedelta(seconds=30),
            "Sector3Time": pd.Timedelta(seconds=s - 60),
            "PitInTime": pd.Timedelta(seconds=300) if n == 3 else pd.NaT,
            "PitOutTime": pd.NaT,
            "IsPersonalBest": n == 1,
        }
        for coche in ("1", "16")
        for n, s in ((3, 95.0), (1, 90.0), (2, 91.0))
    ]
    sesion = SimpleNamespace(laps=Laps(filas), name="Race")
    monkeypatch.setattr(main, "_resolve_session", lambda _: sesion)
    monkeypatch.setattr(main, "_resolve_drivers", lambda _s, spec: spec.split(","))
    monkeypatch.setattr(main, "_driver_label", lambda _s, n: n)
    monkeypatch.setattr(main, "_session_cut", lambda _: None)

    def tiempos(**laps):
        return [e["ceLap"] for e in main.comparison("2026-17-Q", "1,16", **laps)["lcEntries"]]

    return tiempos


def test_cada_coche_lleva_la_vuelta_que_se_pide(pedir):
    assert pedir() == ["1:30.000", "1:30.000"]
    assert pedir(laps="last") == ["1:31.000", "1:31.000"]
    assert pedir(laps="fastest,last") == ["1:30.000", "1:31.000"]


@pytest.mark.parametrize("laps", ["", "q2", "last,last,last", "last,"])
def test_otra_vuelta_u_otra_cantidad_es_un_400(pedir, laps):
    with pytest.raises(HTTPException) as fallo:
        pedir(laps=laps)
    assert fallo.value.status_code == 400
