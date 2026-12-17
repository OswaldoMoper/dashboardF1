"""``_feed_rows``: las reglas de la fila como propiedades, sobre fotos con la forma del feed
y campos sueltos o mal formados. Las fotos completas y coherentes, en ``test_generadas.py``.
"""

import json
import math

import pytest
from hypothesis import given
from hypothesis import strategies as st

from feed import (
    _LIVE_TOPICS,
    _decode_z,
    _feed_flags,
    _feed_notices,
    _feed_positions,
    _feed_race_control,
    _feed_rows,
    _feed_sector_bests,
    _feed_sector_marks,
    _feed_session,
    _feed_team_radio,
    _feed_status_series,
    _feed_weather,
    past_team_radio,
)

# Las claves de `Common.Types.LiveTimingRow`.
CLAVES = {
    "ltPosition",
    "ltCar",
    "ltDriver",
    "ltTeam",
    "ltGap",
    "ltInterval",
    "ltLastLap",
    "ltLastSectors",
    "ltSectorMarks",
    "ltSectorBests",
    "ltStatus",
    "ltBestLap",
    "ltPartBestLap",
    "ltPartBests",
    "ltKnockedOut",
    "ltCutoff",
}


# ── Propiedades ───────────────────────────────────────────────────────────────

textos = st.one_of(
    st.text(max_size=8),
    st.sampled_from(["", "-", "+1.234", "1 L", "1L", "LAP 3", "1:30.000"]),
)
valores = st.one_of(textos, st.fixed_dictionaries({"Value": textos}))
posiciones = st.one_of(
    st.none(),
    st.integers(-3, 30),
    st.integers(1, 22).map(str),
    st.sampled_from(["", "x", "nan", "inf"]),
)
numeros = st.integers(1, 99).map(str)
tiempos_de_sector = st.sampled_from(["", " ", "27.241", "1:05.300", " 26.243 "])
sector = st.fixed_dictionaries({}, optional={"Value": textos, "PreviousValue": tiempos_de_sector})
sectores = st.one_of(
    st.lists(sector, max_size=4),
    st.dictionaries(st.sampled_from(["0", "1", "2", "3"]), sector, max_size=4),
)
lineas = st.fixed_dictionaries(
    {},
    optional={
        "Position": posiciones,
        "GapToLeader": textos,
        "IntervalToPositionAhead": valores,
        "LastLapTime": valores,
        "BestLapTime": valores,
        "Retired": st.booleans(),
        "Stopped": st.booleans(),
        "KnockedOut": st.booleans(),
        "Cutoff": st.booleans(),
        "Stats": st.lists(
            st.fixed_dictionaries(
                {}, optional={"TimeDiffToFastest": textos, "TimeDifftoPositionAhead": textos}
            ),
            max_size=3,
        ),
        "BestLapTimes": st.lists(st.fixed_dictionaries({}, optional={"Value": textos}), max_size=3),
        "Sectors": sectores,
    },
)
fotos = st.fixed_dictionaries(
    {
        "DriverList": st.dictionaries(
            numeros, st.fixed_dictionaries({}, optional={"Tla": textos, "TeamName": textos}), max_size=6
        ),
        "TimingData": st.fixed_dictionaries(
            {"Lines": st.dictionaries(numeros, lineas, max_size=8)},
            optional={"SessionPart": st.one_of(st.none(), st.integers(0, 4))},
        ),
    }
)


def con_posicion(linea):
    try:
        return math.isfinite(float(linea.get("Position")))
    except (TypeError, ValueError):
        return False


@given(fotos)
def test_cada_fila_lleva_las_claves_del_dto_y_se_serializa_sin_nan(foto):
    filas = _feed_rows(foto)
    assert all(set(fila) == CLAVES for fila in filas)
    json.dumps(filas, allow_nan=False)


@given(fotos)
def test_el_numero_es_el_de_su_linea_aunque_haya_acronimo(foto):
    lineas = foto["TimingData"]["Lines"]
    filas = _feed_rows(foto)
    assert sorted(fila["ltCar"] for fila in filas) == sorted(n for n, l in lineas.items() if con_posicion(l))
    for fila in filas:
        assert int(float(lineas[fila["ltCar"]]["Position"])) == fila["ltPosition"]


@given(fotos)
def test_las_filas_salen_por_posicion(foto):
    posiciones = [fila["ltPosition"] for fila in _feed_rows(foto)]
    assert posiciones == sorted(posiciones)


@given(fotos)
def test_sale_una_fila_por_coche_con_posicion(foto):
    lineas = foto["TimingData"]["Lines"].values()
    assert len(_feed_rows(foto)) == sum(1 for linea in lineas if con_posicion(linea))


@given(fotos)
def test_el_lider_lleva_leader_y_sin_intervalo(foto):
    for fila in _feed_rows(foto):
        if fila["ltPosition"] == 1:
            assert (fila["ltGap"], fila["ltInterval"]) == ("LEADER", "-")


@given(fotos)
def test_solo_retirado_o_parado_es_abandono_y_eliminado_no(foto):
    # Sin parrilla, cada fila lleva el número del coche y se casa con su línea.
    lineas = foto["TimingData"]["Lines"]
    for fila in _feed_rows({**foto, "DriverList": {}}):
        linea = lineas[fila["ltDriver"]]
        abandono = bool(linea.get("Retired") or linea.get("Stopped"))
        assert (fila["ltStatus"] == "Dnf") == abandono
        assert fila["ltKnockedOut"] == bool(linea.get("KnockedOut"))


tipos = st.sampled_from(["Practice", "Qualifying", "Race", "", "Otro"])


@given(fotos, tipos)
def test_en_libres_y_clasificacion_parado_no_es_abandono(foto, tipo):
    lineas = foto["TimingData"]["Lines"]
    for fila in _feed_rows({**foto, "DriverList": {}, "SessionInfo": {"Type": tipo}}):
        linea = lineas[fila["ltDriver"]]
        cuenta_parado = tipo not in ("Practice", "Qualifying")
        abandono = bool(linea.get("Retired") or (cuenta_parado and linea.get("Stopped")))
        assert (fila["ltStatus"] == "Dnf") == abandono


def test_el_12_parado_en_la_q_de_baku_sigue_en_pista_y_en_carrera_abandona():
    # El #12 de la Q del 2026-09-25: `Stopped` 13 min y después corrió la Q2.
    foto = {
        "DriverList": {"12": {"Tla": "ANT"}},
        "TimingData": {"Lines": {"12": {"Position": "5", "Stopped": True, "Retired": False}}},
    }

    def estado(tipo):
        return _feed_rows({**foto, "SessionInfo": {"Type": tipo}})[0]["ltStatus"]

    assert estado("Qualifying") == "Running"
    assert estado("Practice") == "Running"
    assert estado("Race") == "Dnf"
    assert _feed_rows(foto)[0]["ltStatus"] == "Dnf"


@given(fotos)
def test_los_sectores_de_la_ultima_son_los_previousvalue_de_sus_tres_sectores(foto):
    lineas = foto["TimingData"]["Lines"]
    for fila in _feed_rows({**foto, "DriverList": {}}):
        sectores = lineas[fila["ltDriver"]].get("Sectors")
        if sectores is None:
            assert fila["ltLastSectors"] == []
            continue
        if isinstance(sectores, list):
            sectores = {str(i): s for i, s in enumerate(sectores)}
        esperado = [(sectores.get(str(i)) or {}).get("PreviousValue", "").strip() or "-" for i in range(3)]
        assert fila["ltLastSectors"] == esperado


# ── El topic SessionStatus ────────────────────────────────────────────────────


def test_el_topic_sessionstatus_se_pide():
    assert "SessionStatus" in _LIVE_TOPICS


def test_el_topic_viaja_crudo_y_aparte_del_campo_de_sessioninfo():
    snapshot = {
        "SessionInfo": {"Type": "Race", "SessionStatus": "Started"},
        "SessionStatus": {"Status": "Aborted", "Started": "Started"},
    }
    session = _feed_session(snapshot)
    assert session["siState"] == "Started"
    assert session["siTopicStatus"] == "Aborted"


@pytest.mark.parametrize("topic", [None, "Aborted", {}, {"Status": ""}, {"Started": "Started"}])
def test_sin_estado_en_el_topic_no_va_la_clave(topic):
    snapshot = {"SessionInfo": {"Type": "Race", "SessionStatus": "Started"}}
    if topic is not None:
        snapshot["SessionStatus"] = topic
    assert "siTopicStatus" not in _feed_session(snapshot)


# ── Todos los avisos de control de carrera ────────────────────────────────────

CLAVES_AVISO = {"utc", "category", "message", "flag", "scope", "sector", "car", "lap", "status", "mode"}

avisos = st.lists(st.fixed_dictionaries(
    {"Utc": st.sampled_from(["2030-01-01T12:10:00", "2030-01-01T12:11:05"]),
     "Category": st.sampled_from(["Flag", "Other", "Drs", "CarEvent", "SafetyCar"]),
     "Message": st.text(max_size=20).filter(lambda s: s != "None")},
    optional={"Flag": st.sampled_from(["GREEN", "YELLOW", "DOUBLE YELLOW", "CLEAR", "BLUE", "RED", "CHEQUERED"]),
              "Scope": st.sampled_from(["Track", "Sector", "Driver"]),
              "Sector": st.one_of(st.integers(1, 26), st.floats(allow_nan=True), st.none(), st.text(max_size=3)),
              "RacingNumber": st.sampled_from(["1", "16", "44"]),
              "Lap": st.one_of(st.integers(1, 78), st.floats(allow_nan=True), st.none()),
              "Status": st.sampled_from(["DEPLOYED", "ENDING"]),
              "Mode": st.sampled_from(["SAFETY CAR", "VIRTUAL SAFETY CAR"])}), max_size=8)


@given(avisos, st.booleans())
def test_salen_todos_los_avisos_en_su_orden_con_sus_diez_claves(mensajes, como_dict):
    crudo = {str(i): m for i, m in enumerate(mensajes)} if como_dict else mensajes
    salida = _feed_race_control({"RaceControlMessages": {"Messages": crudo}})
    assert [a["message"] for a in salida] == [m["Message"] for m in mensajes]
    assert [a["category"] for a in salida] == [m["Category"] for m in mensajes]
    for aviso in salida:
        assert set(aviso) == CLAVES_AVISO
        assert aviso["sector"] is None or isinstance(aviso["sector"], int)
        assert aviso["lap"] is None or isinstance(aviso["lap"], int)
    json.dumps(salida, allow_nan=False)


@given(avisos)
def test_son_las_banderas_mas_los_demas(mensajes):
    foto = {"RaceControlMessages": {"Messages": mensajes}}
    assert len(_feed_race_control(foto)) == len(_feed_flags(foto)) + len(_feed_notices(foto))


def test_el_coche_de_seguridad_lleva_su_modo_y_su_estado_y_la_bandera_azul_su_coche():
    foto = {"RaceControlMessages": {"Messages": [
        {"Utc": "2026-11-21T22:10:00", "Category": "SafetyCar", "Status": "DEPLOYED", "Mode": "SAFETY CAR",
         "Message": "SAFETY CAR DEPLOYED", "Lap": 12},
        {"Utc": "2026-11-21T22:20:00", "Category": "Flag", "Flag": "BLUE", "Scope": "Driver", "RacingNumber": "11",
         "Message": "WAVED BLUE FLAG FOR CAR 11 (PER) TIMED AT 14:26:52", "Lap": 15},
        {"Utc": "2026-11-21T22:30:00", "Category": "Flag", "Flag": "YELLOW", "Scope": "Sector", "Sector": 7,
         "Message": "YELLOW IN TRACK SECTOR 7"},
    ]}}
    sc, azul, amarilla = _feed_race_control(foto)
    assert (sc["mode"], sc["status"], sc["lap"], sc["flag"]) == ("SAFETY CAR", "DEPLOYED", 12, "")
    assert (azul["car"], azul["scope"], azul["sector"]) == ("11", "Driver", None)
    assert (amarilla["sector"], amarilla["lap"], amarilla["car"]) == (7, None, "")


@pytest.mark.parametrize("tema", [None, {}, {"Messages": None}, {"Messages": "x"}, "x"])
def test_sin_avisos_la_lista_va_vacia_y_la_sesion_la_lleva(tema):
    snapshot = {"SessionInfo": {"Type": "Race", "SessionStatus": "Started"}}
    if tema is not None:
        snapshot["RaceControlMessages"] = tema
    assert _feed_session(snapshot)["siRaceControl"] == []


# ── Los cambios de estado con su hora (SessionData) ───────────────────────────


def test_el_topic_sessiondata_se_pide():
    assert "SessionData" in _LIVE_TOPICS


def test_la_serie_de_la_foto_inicial_da_cada_estado_con_su_hora_y_deja_la_pista_fuera():
    # La foto inicial de la grabación de la P2 de Qatar (2026-11-27), que aún trae la serie de la P1.
    foto = {"SessionData": {"Series": [], "StatusSeries": [
        {"Utc": "2026-11-27T12:50:10.283Z", "TrackStatus": "AllClear"},
        {"Utc": "2026-11-27T13:30:00.101Z", "SessionStatus": "Started"},
        {"Utc": "2026-11-27T14:30:00.094Z", "SessionStatus": "Finished"},
        {"Utc": "2026-11-27T14:36:30.946Z", "SessionStatus": "Finalised"},
        {"Utc": "2026-11-27T14:45:40.331Z", "SessionStatus": "Ends"},
    ]}}
    assert _feed_status_series(foto) == [
        {"utc": "2026-11-27T13:30:00.101Z", "status": "Started"},
        {"utc": "2026-11-27T14:30:00.094Z", "status": "Finished"},
        {"utc": "2026-11-27T14:36:30.946Z", "status": "Finalised"},
        {"utc": "2026-11-27T14:45:40.331Z", "status": "Ends"},
    ]


horas = st.text(max_size=5).filter(lambda s: s != "None")

estados_con_hora = st.lists(st.one_of(
    st.fixed_dictionaries({"Utc": horas, "SessionStatus": st.sampled_from(["Started", "Finalised"])}),
    st.fixed_dictionaries({"Utc": horas, "TrackStatus": st.sampled_from(["AllClear", "Red"])}),
    st.none(), st.text(max_size=3)), max_size=8)


@given(estados_con_hora, st.booleans())
def test_la_serie_como_lista_o_como_dict_da_lo_mismo_en_su_orden(serie, como_dict):
    cruda = {str(i): e for i, e in enumerate(serie)} if como_dict else serie
    salida = _feed_status_series({"SessionData": {"StatusSeries": cruda}})
    esperado = [e for e in serie if isinstance(e, dict) and "SessionStatus" in e]
    assert salida == [{"utc": e["Utc"], "status": e["SessionStatus"]} for e in esperado]


@pytest.mark.parametrize("tema", [None, {}, {"StatusSeries": None}, {"StatusSeries": "x"}, "x"])
def test_sin_serie_la_lista_va_vacia_y_la_sesion_la_lleva(tema):
    snapshot = {"SessionInfo": {"Type": "Race", "SessionStatus": "Started"}}
    if tema is not None:
        snapshot["SessionData"] = tema
    assert _feed_session(snapshot)["siStatusSeries"] == []


# ── El tiempo (WeatherData) ───────────────────────────────────────────────────


def test_el_topic_weatherdata_se_pide():
    assert "WeatherData" in _LIVE_TOPICS


def test_el_tiempo_de_la_foto_sale_con_numeros_y_la_lluvia_como_booleano():
    # Un WeatherData de la grabación de la P2 de México (2026-10-30, 21:47:29 UTC).
    foto = {"SessionInfo": {"Type": "Practice"}, "WeatherData": {
        "AirTemp": "24.5", "Humidity": "38.4", "Pressure": "781.6", "Rainfall": "0",
        "TrackTemp": "37.2", "WindDirection": "286", "WindSpeed": "2.6", "_kf": True}}
    esperado = {"air_temp": 24.5, "track_temp": 37.2, "humidity": 38.4, "pressure": 781.6,
                "wind_speed": 2.6, "wind_direction": 286, "rainfall": False}
    assert _feed_weather(foto) == esperado
    assert _feed_session(foto)["siWeather"] == esperado


@pytest.mark.parametrize("tema", [None, "x", ["AirTemp"]])
def test_sin_tiempo_en_la_foto_la_sesion_lo_lleva_nulo(tema):
    snapshot = {"SessionInfo": {"Type": "Race"}}
    if tema is not None:
        snapshot["WeatherData"] = tema
    assert _feed_weather(snapshot) is None
    assert _feed_session(snapshot)["siWeather"] is None


def _marca(valor, anterior, general, personal):
    return {"smValue": valor, "smPrevious": anterior, "smOverall": general, "smPersonal": personal}


_MARCAS = [_marca("25.198", "", False, True), _marca("", "43.233", False, False), _marca("", "", False, False)]


def test_marcas_de_sector_desde_lista():
    linea = {"Sectors": [{"Value": "25.198", "PersonalFastest": True}, {"Value": "", "PreviousValue": "43.233"}, {}]}
    assert _feed_sector_marks(linea) == _MARCAS


def test_marcas_de_sector_desde_dict_por_indice():
    linea = {"Sectors": {"0": {"Value": "25.198", "PersonalFastest": True}, "1": {"Value": "", "PreviousValue": "43.233"}}}
    assert _feed_sector_marks(linea) == _MARCAS


def test_marcas_de_sector_sin_sectors_es_vacio():
    assert _feed_sector_marks({}) == []


def test_mejores_sectores_desde_lista():
    linea = {"BestSectors": [{"Value": "25.198"}, {"Value": ""}, {"Value": "52.592"}]}
    assert _feed_sector_bests(linea) == ["25.198", "-", "52.592"]


def test_mejores_sectores_desde_dict_por_indice():
    assert _feed_sector_bests({"BestSectors": {"1": {"Value": "43.233"}}}) == ["-", "43.233", "-"]


def test_fila_con_timing_stats_lleva_las_dos_claves():
    foto = {
        "TimingData": {"Lines": {"1": {"Position": "1", "Sectors": [{"Value": "25.198"}]}}},
        "TimingStats": {"Lines": {"1": {"BestSectors": [{"Value": "25.198"}]}}},
    }
    fila = _feed_rows(foto)[0]
    assert fila["ltSectorMarks"][0]["smValue"] == "25.198"
    assert fila["ltSectorBests"] == ["25.198", "-", "-"]


# ── La radio de equipo (TeamRadio) ────────────────────────────────────────────

CAPTURA_RADIO = {
    "Utc": "2026-11-07T17:55:48.5300321Z",
    "RacingNumber": "23",
    "Path": "TeamRadio/ALB_23_20261107_145514.mp3",
}
RUTA_SESION = "2026/2026-11-08_São_Paulo_Grand_Prix/2026-11-07_Qualifying/"
RADIO_ESPERADA = {
    "utc": "2026-11-07T17:55:48",
    "car": "23",
    "url": "https://livetiming.formula1.com/static/" + RUTA_SESION + "TeamRadio/ALB_23_20261107_145514.mp3",
}


def foto_radio(capturas):
    return {"SessionInfo": {"Path": RUTA_SESION}, "TeamRadio": {"Captures": capturas}}


def test_el_topic_teamradio_se_pide():
    assert "TeamRadio" in _LIVE_TOPICS


def test_la_captura_real_sale_con_su_hora_su_coche_y_su_url():
    assert _feed_team_radio(foto_radio([CAPTURA_RADIO])) == [RADIO_ESPERADA]


def test_las_capturas_como_dict_por_indice_dan_la_misma_lista():
    assert _feed_team_radio(foto_radio({"0": CAPTURA_RADIO, "1": CAPTURA_RADIO})) == [RADIO_ESPERADA, RADIO_ESPERADA]


def test_sin_teamradio_la_lista_va_vacia_y_la_sesion_lleva_siradio():
    snapshot = {"SessionInfo": {"Type": "Race", "SessionStatus": "Started"}}
    assert _feed_team_radio(snapshot) == []
    assert _feed_session(snapshot)["siRadio"] == []


def test_sin_ruta_de_sesion_la_url_va_vacia():
    snapshot = {"TeamRadio": {"Captures": [CAPTURA_RADIO]}}
    assert _feed_team_radio(snapshot)[0]["url"] == ""


def test_una_captura_que_no_es_dict_se_salta():
    assert _feed_team_radio(foto_radio(["x", CAPTURA_RADIO])) == [RADIO_ESPERADA]


def test_la_sesion_lleva_siradio():
    assert _feed_session(foto_radio([CAPTURA_RADIO]))["siRadio"] == [RADIO_ESPERADA]


# Línea 13 de la grabación de la clasificación de Qatar: carga `Position.z`.
POSICIONES_Z = (
    "7ZQ/T8MwEMW/i+e0uj/2nZ2dGSQ6QBFDhTpEiBa1Yary3UmoXZzlmJGyRImUn9753vO7uIfjueu748G1Lxe36T7253738elaR0CyQlyBbjC0LC2EdeKEKHHrGnd36E/d/uzai8Pp8djv+q/x090fNqfd2/v4y5NrV8wSGvc8vgWh8W3rWlWRoXFsUSR0pQQgFgpGKhgUxShXSj1SrSWmlseiFVNNIZhi5LOYBCgYT5i1D9KQT6aJtGBhwshcI+Uhg8Y55i0MMA8piblgfsLMlWAqGImfqUVTDUJRE603SabZiJyxILOIkJoGSDHAJ6mHZMs3hpBDIqq3aNGIeTPHIKlgfLNbJ8w6G0XImCrMVuJN3zAVNfJcY8EMV/JFDXWmFqx7w8jltlWbnFIipm9MfMsk1Qao6ZtO2fgZMsrsvkW7SGLMasFDPWQ01RLnTCr9+ibDMDR/1Z2skROMKVvqbqm7pe6WuvvXdfc6fAM="
)


def test_decode_z_posiciones_reales():
    decoded = _decode_z(POSICIONES_Z)
    assert len(decoded["Position"]) == 2
    primera = decoded["Position"][0]
    assert primera["Timestamp"] == "2026-11-07T15:36:05.9391168Z"
    assert primera["Entries"]["1"] == {"Status": "OnTrack", "X": -3365, "Y": -5625, "Z": 7766}
    assert primera["Entries"]["3"] == {"Status": "OnTrack", "X": -3262, "Y": -6008, "Z": 7760}


def test_decode_z_basura_es_none():
    assert _decode_z("no es base64") is None


def test_feed_positions_gana_la_ultima_lectura():
    decoded = {
        "Position": [
            {
                "Timestamp": "2026-11-07T15:36:05.1Z",
                "Entries": {"1": {"Status": "OnTrack", "X": 1, "Y": 2, "Z": 3}},
            },
            {
                "Timestamp": "2026-11-07T15:36:06.2Z",
                "Entries": {"1": {"Status": "OffTrack", "X": 4, "Y": 5, "Z": 6}},
            },
        ]
    }
    assert _feed_positions(decoded) == {
        "1": {"utc": "2026-11-07T15:36:06", "status": "OffTrack", "x": 4, "y": 5, "z": 6}
    }


def test_el_archivo_de_radio_da_la_misma_salida_que_el_feed():
    entradas = [["00:01:00.000", {"Captures": [CAPTURA_RADIO]}], ["00:02:00.000", {"Captures": [CAPTURA_RADIO]}]]
    assert past_team_radio(RUTA_SESION, entradas) == [RADIO_ESPERADA, RADIO_ESPERADA]


def test_el_archivo_de_radio_sin_pagina_o_sin_lista_da_vacio():
    assert past_team_radio(RUTA_SESION, None) == []
    assert past_team_radio(RUTA_SESION, {"Captures": [CAPTURA_RADIO]}) == []


def test_una_entrada_del_archivo_sin_captures_se_salta():
    entradas = [["00:01:00.000", {}], ["00:02:00.000", {"Captures": [CAPTURA_RADIO]}]]
    assert past_team_radio(RUTA_SESION, entradas) == [RADIO_ESPERADA]
