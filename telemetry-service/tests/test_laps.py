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
    assert main.last_flying([(t, t is not None, pits, False) for t, pits in BAKU]) == 17


@pytest.mark.parametrize(
    "vueltas, esperada",
    [
        ([], None),
        ([(None, False, False, False)], None),
        # Justo en el 107 % cuenta; por encima, no.
        ([(100.0, True, False, False), (107.0, True, False, False)], 1),
        ([(100.0, True, False, False), (107.001, True, False, False)], 0),
        # Sin un sector o por boxes no es lanzada, por rápida que sea.
        ([(100.0, True, False, False), (100.0, False, False, False)], 0),
        ([(100.0, True, False, False), (100.0, True, True, False)], 0),
        # La mejor cuenta aunque no sea lanzada, y puede dejar al coche sin ninguna.
        ([(100.0, True, False, False), (90.0, False, False, False)], None),
        # La última anulada: la anterior válida.
        ([(101.0, True, False, False), (100.0, True, False, True)], 0),
        # La mejor anulada no fija el 107 %.
        ([(100.0, True, False, False), (90.0, True, False, True)], 0),
        # Todas anuladas.
        ([(100.0, True, False, True), (101.0, True, False, True)], None),
    ],
)
def test_los_bordes_de_la_regla(main, vueltas, esperada):
    assert main.last_flying(vueltas) == esperada


@pytest.fixture
def pedir(main, monkeypatch):
    """``main.comparison`` sin trazas sobre dos coches con las mismas tres vueltas, en
    desorden: la 1, la más rápida; la 2, la última lanzada; la 3, la entrada a boxes. Da
    el tiempo de cada coche, o con ``campo`` otro de sus campos."""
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

    def tiempos(campo="ceLap", **laps):
        return [e[campo] for e in main.comparison("2026-17-Q", "1,16", **laps)["lcEntries"]]

    tiempos.sesion = sesion

    return tiempos


def test_cada_coche_lleva_la_vuelta_que_se_pide(pedir):
    assert pedir() == ["1:30.000", "1:30.000"]
    assert pedir(laps="last") == ["1:31.000", "1:31.000"]
    assert pedir(laps="fastest,last") == ["1:30.000", "1:31.000"]


@pytest.fixture
def pedir_q(pedir, monkeypatch):
    """Lo mismo en una clasificación: el 1 tiene tres vueltas en la Q2, la más rápida
    anulada; el 16, ninguna. La Q3 no se corrió."""
    q1 = pedir.sesion.laps.assign(Annulled=False)
    q2 = q1[q1["DriverNumber"] == "1"].copy()
    q2["IsPersonalBest"] = q2["LapNumber"] == 1
    q2["Annulled"] = q2["LapNumber"] == 1
    q2["LapTime"] += pd.Timedelta(seconds=0.5)
    q2["LapNumber"] += 10
    pedir.sesion.laps = Laps(pd.concat([q1, q2], ignore_index=True))
    pedir.sesion.name = "Qualifying"
    monkeypatch.setattr(Laps, "split_qualifying_sessions", lambda _: [q1, q2, None])
    return pedir


def test_la_mas_rapida_de_una_parte_sin_las_anuladas(pedir_q):
    assert pedir_q(laps="part-1") == ["1:30.000", "1:30.000"]
    assert pedir_q(laps="part-2") == ["1:31.500", ""]
    assert pedir_q(laps="fastest,part-2") == ["1:30.000", ""]


def test_sin_vuelta_en_la_parte_la_nombra_y_va_sin_sectores(pedir_q):
    assert pedir_q("cePart", laps="part-2") == ["Q2", "Q2"]
    assert pedir_q("ceSectors", laps="part-2") == [[30.0, 30.0, 31.0], None]
    assert pedir_q("cePart", laps="part-3") == ["Q3", "Q3"]
    pedir_q.sesion.name = "Sprint Qualifying"
    assert pedir_q("cePart", laps="part-2") == ["SQ2", "SQ2"]


def test_con_vuelta_y_sin_un_sector_en_la_parte_no_la_nombra(pedir_q):
    pedir_q.sesion.laps.split_qualifying_sessions()[1]["Sector1Time"] = pd.NaT
    pedir_q.sesion.laps.loc[pedir_q.sesion.laps["LapNumber"] > 10, "Sector1Time"] = pd.NaT
    assert pedir_q(laps="part-2") == ["", ""]
    assert pedir_q("ceSectors", laps="part-2") == [None, None]
    assert pedir_q("cePart", laps="part-2") == [None, "Q2"]


def test_repetir_en_la_parte_el_tiempo_de_una_marcada_anterior_vale(main):
    # (segundos, mejor personal, anulada, de la parte)
    primera = (78.083, True, False, False)
    lenta = (79.0, False, False, True)
    assert main.best_of_part([primera, lenta, (78.083, False, False, True)]) == 2
    assert main.best_of_part([primera, (78.083, False, True, True)]) is None


def test_sin_marcar_y_con_otro_tiempo_no_vale(main):
    primera = (78.083, True, False, False)
    assert main.best_of_part([primera, (78.0, False, False, True)]) is None
    assert main.best_of_part([(78.083, False, False, True), primera]) is None
    assert main.best_of_part([primera, (None, False, False, True)]) is None


@pytest.mark.parametrize(
    "vueltas, esperada",
    [
        # (segundos, mejor personal, anulada), todas de la parte.
        ([(90.0, True, True), (91.0, False, False), (90.5, False, False)], 2),
        ([(91.0, True, False), (90.0, True, True)], 0),
        ([(90.0, True, True), (90.0, False, False)], 1),
        # Tras la anulada, solo una de enfriar.
        ([(83.083, True, True), (103.391, False, False)], None),
        ([(90.0, True, True), (91.0, False, True)], None),
        # Los bordes del 107 % de la anulada.
        ([(100.0, True, True), (107.0, False, False)], 1),
        ([(100.0, True, True), (107.001, False, False)], None),
        # El 107 % es solo para las que FastF1 no marca.
        ([(100.0, True, False), (90.0, True, True)], 0),
        # Más rápida que la anulada y sin marcar: no vale, como sin anuladas.
        ([(100.0, True, True), (99.0, False, False)], None),
        # Con la elegida sin anular, las anuladas y las sin marcar no cambian nada.
        ([(90.0, True, False), (91.0, False, True), (89.0, False, False)], 0),
    ],
)
def test_si_la_elegida_de_la_parte_esta_anulada(main, vueltas, esperada):
    assert main.best_of_part([(*v, True) for v in vueltas]) == esperada


def test_una_valida_de_otra_parte_no_sustituye_a_la_anulada(main):
    otra = (90.5, False, False, False)
    assert main.best_of_part([(90.0, True, True, True), otra]) is None


def test_sin_avisos_ninguna_de_la_parte_cuenta_como_anulada(pedir_q):
    pedir_q.sesion.laps["Annulled"] = None
    assert pedir_q(laps="part-2") == ["1:30.500", ""]
    pedir_q.sesion.laps = pedir_q.sesion.laps.drop(columns="Annulled")
    assert pedir_q(laps="part-2") == ["1:30.500", ""]


def test_fuera_de_una_clasificacion_una_parte_no_tiene_vuelta_ni_nombre(pedir):
    assert pedir(laps="part-2") == ["", ""]
    assert pedir("cePart", laps="part-2") == [None, None]


@pytest.mark.parametrize("laps", ["", "q2", "part-0", "part-4", "last,last,last", "last,"])
def test_otra_vuelta_u_otra_cantidad_es_un_400(pedir, laps):
    with pytest.raises(HTTPException) as fallo:
        pedir(laps=laps)
    assert fallo.value.status_code == 400


def test_la_ultima_pedida_salta_la_anulada(pedir):
    laps = pedir.sesion.laps
    pedir.sesion.laps["Annulled"] = laps["LapNumber"] == 2
    assert pedir(laps="last") == ["1:30.000", "1:30.000"]


class SesionConAvisos:
    """Una sesión cargada sin avisos cuya vuelta 2 anula dirección de carrera. Con
    ``bajan`` en ``False`` los avisos no llegan, como deja FastF1 una descarga fallida."""

    def __init__(self, bajan):
        self.bajan, self.avisos = bajan, None
        self.laps = pd.DataFrame(
            {"Deleted": [None, None], "IsPersonalBest": [True, True], "DeletedReason": ["", ""]},
        )

    def _load_race_control_messages(self):
        if self.bajan:
            self.avisos = True

    def _set_laps_deleted_from_rcm(self):
        if self.avisos is None:
            return
        self.laps["Deleted"] = [False, True]
        self.laps.loc[1, ["IsPersonalBest", "DeletedReason"]] = [False, "TRACK LIMITS"]


@pytest.mark.parametrize("bajan, anuladas", [(True, [False, True]), (False, [None, None])])
def test_los_avisos_solo_anaden_las_anuladas(main, bajan, anuladas):
    sesion = SesionConAvisos(bajan)
    antes = sesion.laps.copy()
    main._mark_deleted(sesion)
    assert sesion.laps["Annulled"].tolist() == anuladas
    pd.testing.assert_frame_equal(sesion.laps.drop(columns="Annulled"), antes)


def test_si_bajar_los_avisos_lanza_la_carga_sigue(main):
    sesion = SesionConAvisos(True)

    def falla():
        raise RuntimeError("sin red")

    sesion._load_race_control_messages = falla
    main._mark_deleted(sesion)
    assert "Annulled" not in sesion.laps
