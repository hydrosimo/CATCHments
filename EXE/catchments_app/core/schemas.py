"""Schemi dei file di input: parametri, descrizioni italiane, unita', limiti e modelli predefiniti.

Fonti: commenti dei file di esempio, `manual/ita/app_input.tex` e capitoli 5 (forzanti e parametri) e 8 (sedimento).
Ogni `Param.key_prefix` e' l'etichetta esatta scritta nel file e funziona da prefisso per `DatFile.get/set`.
I parametri non presenti nello schema restano editabili nella tabella "avanzata" (`unknown_items`).
`render_default(nome_file)` genera il testo di un file con i valori predefiniti, nello stesso formato
posizionale letto dai programmi Fortran (le righe d'intestazione non contengono `=`).
"""
from __future__ import annotations

import logging
from dataclasses import dataclass

from .dat_io import DatFile, fmt_value, norm_label

log = logging.getLogger(__name__)

__all__ = [
    "Param", "Section", "FileSchema", "SCHEMAS", "INPUT_FILES", "METEO_VARS", "METEO_KEYS", "get_schema",
    "all_params", "find_param", "groups", "unknown_items", "validate_dat", "render_default",
    "INPUT_TYPE_CHOICES", "RS_Y_LABELS", "RG_PARAMS", "SF_PARAMS",
]

INPUT_TYPE_CHOICES = (
    (1, "Stazionario uniforme"),
    (2, "Stazionario non uniforme"),
    (3, "Non stazionario uniforme"),
    (4, "Non stazionario non uniforme"),
)

# L'esempio spedito usa "River section x-coordinate rs_y" (refuso storico); il programma stampa "y-coordinate".
RS_Y_LABELS = ("River section x-coordinate rs_y", "River section y-coordinate rs_y")


@dataclass(frozen=True)
class Param:
    key_prefix: str
    label_it: str
    unit: str = ""
    kind: str = "float"          # float | int | choice | str | floatlist | date | bool
    default: object = None
    vmin: float | None = None
    vmax: float | None = None
    help_it: str = ""
    group: str = ""
    advanced: bool = False
    choices: tuple = ()          # per kind == "choice": ((valore, etichetta), ...)


@dataclass(frozen=True)
class Section:
    header: tuple[str, ...]      # righe di commento (il Fortran ne salta un numero fisso)
    params: tuple[Param, ...]


@dataclass(frozen=True)
class FileSchema:
    filename: str
    title_it: str
    sections: tuple[Section, ...]
    description_it: str = ""
    align: str = "right"         # allineamento dei valori nei file generati
    closing: str = ""            # riga finale (es. trattini)


DASH = "-" * 78
DASH79 = "-" * 79


def _sec(title_lines, params):
    return Section((DASH,) + tuple(title_lines) + (DASH,), tuple(params))


# (sigla, etichetta tipo, etichetta conversione SI, etichetta costante, nome it, unita' dati, fattore, descrizione)
METEO_VARS = (
    ("p", "Precipitation p input type", "Precipitation p (mm/h -> m/s)", "Precipitation p",
     "Precipitazione", "mm/h", 3.6e6, "Intensita' di pioggia. Fattore di conversione: 3.6E06 da mm/h a m/s."),
    ("p_a", "Atm pressure p_a input type", "Atmopheric pressure p_a (Pa)", "Atm pressure p_a",
     "Pressione atmosferica", "Pa", 1.0, "Pressione atmosferica."),
    ("T_z1", "Temperature T_z1 input type", "Temperature T_z1 (°C -> K)", "Temperature T_z1",
     "Temperatura superficie (T_z1)", "°C", 273.15,
     "Temperatura alla superficie evaporante; termine additivo 273.15 da °C a K."),
    ("T_z2", "Temperature T_z2 input type", "Temperature T_z2 (°C -> K)", "Temperature T_z2",
     "Temperatura alla quota di misura (T_z2)", "°C", 273.15,
     "Temperatura alla quota di misura z2; termine additivo 273.15."),
    ("u_z2", "Wind velocity u_z2 input type", "Wind velocity u_z2 (m/s)", "Wind velocity u_z2",
     "Velocita' del vento (u_z2)", "m/s", 1.0, "Velocita' del vento alla quota di misura z2."),
    ("rh_z2", "Umidity rh_z2 input type", "Umidity rh_z2 (% -> -)", "Umidity rh_z2",
     "Umidita' relativa (rh_z2)", "%", 100.0,
     "Umidita' relativa alla quota di misura; fattore 100 se i dati sono in percentuale."),
    ("Qn", "Net Radiation Qn input type", "Net Radiation Qn (W/m2)", "Net Radiation Qn",
     "Radiazione netta (Qn)", "W/m2", 1.0, "Radiazione netta."),
)
METEO_KEYS = tuple(v[0] for v in METEO_VARS)

# (etichetta file, etichetta it, unita', default, vmin, vmax, descrizione)
RG_PARAMS = (
    ("rk_Storage", "Riempimento iniziale della copertura vegetale", "-", 0.0, 0, 1,
     "Grado di riempimento iniziale dell'invaso della copertura (rho_S)."),
    ("rk_theta_up (gi)", "Saturazione iniziale strato superiore", "-", 0.70, 0, 1,
     "rho_up = (theta - theta_r)/(theta_s - theta_r) dello strato superiore. Aggiornabile da theta_gen."),
    ("rk_theta_low (ri)", "Saturazione iniziale strato inferiore", "-", 0.70, 0, 1,
     "rho_low dello strato inferiore. Aggiornabile da theta_gen."),
    ("h", "Altezza della vegetazione", "m", 2.0, 0, 100, "Altezza della vegetazione (evapotraspirazione)."),
    ("rl_min", "Resistenza fogliare minima", "s/m", 30.0, 0, None,
     "Resistenza fogliare minima alla diffusione del vapore."),
    ("LAI", "Indice di area fogliare", "-", 1.0, 0, 12, "Leaf Area Index."),
    ("Cc", "Capacita' di invaso della copertura", "m", 3.0e-3, 0, 0.05,
     "Capacita' di invaso della copertura; cresce con LAI e tipo di copertura."),
    ("rn", "Contenuto d'acqua a saturazione (theta_s)", "-", 0.25, 0.01, 0.9, "Porosita' efficace."),
    ("rm", "Indice di distribuzione dei pori (lambda)", "-", 0.60, 0.05, 5, "Indice di Brooks-Corey."),
    ("psi_1", "Carico di suzione del suolo saturo (psi_s)", "m", 0.45, 0, None, "Carico di suzione, positivo."),
    ("rK_1", "Conducibilita' idraulica a saturazione (K_s)", "m/s", 1.5e-6, 0, None,
     "Stimabile con rk1_gen (SoilGrids)."),
    ("Z_low", "Spessore dello strato inferiore", "m", 1.0, 0, None, "Spessore dello strato di suolo inferiore."),
    ("Z_up", "Spessore dello strato superiore", "m", 0.10, 0, None, "Spessore dello strato di suolo superiore."),
    ("theta_r", "Contenuto d'acqua residuo (theta_r)", "-", 0.04, 0, 0.5, "Contenuto d'acqua residuo."),
    ("rl_max", "Resistenza fogliare massima", "s/m", 700.0, 0, None, "Resistenza fogliare massima."),
)

SF_PARAMS = (
    ("v_sf", "Velocita' di deflusso superficiale sui versanti", "m/s", 0.2, 0, None,
     "Velocita' del deflusso superficiale sui versanti."),
    ("v_gwf", "Velocita' di deflusso sotterraneo sui versanti", "m/s", 0.05, 0, None,
     "Velocita' del deflusso sotterraneo sui versanti."),
    ("eQ_sf_outflow", "Tolleranza iterazione Muskingum-Cunge", "m3/s", 1.0e-6, 0, None, "Tolleranza sulla portata."),
    ("W_R0_sn_c", "Larghezza di riferimento W0", "m", 40.0, 0, None,
     "Coefficiente della legge di scala della larghezza (non e' la larghezza reale). Stimabile con geom_gen."),
    ("P_R0_sn_c", "Perimetro bagnato di riferimento P0", "m", 40.0, 0, None,
     "Coefficiente della legge di scala del perimetro bagnato. Stimabile con geom_gen."),
    ("b1_sn_c", "Esponente b1 (at-a-station, larghezza)", "-", 0.26, 0, 2, "Esponente at-a-station di W."),
    ("d1_sn_c", "Esponente d1 (at-a-station, perimetro)", "-", 0.26, 0, 2, "Esponente at-a-station di P."),
    ("b2_sn_c", "Esponente b2 (downstream, larghezza)", "-", 0.50, 0, 2, "Esponente downstream di W."),
    ("d2_sn_c", "Esponente d2 (downstream, perimetro)", "-", 0.50, 0, 2, "Esponente downstream di P."),
    ("Q_sf_outlet_i", "Portata iniziale alla chiusura", "m3/s", 4.25, 0, None,
     "Portata iniziale alla sezione di chiusura."),
    ("rkS_sf_c", "Coefficiente di scabrezza di Strickler", "m^(1/3)/s", 15.0, 1, 100,
     "ks = 1/n. Stimabile con geom_gen (copertura del suolo)."),
)

_TYPE_HELP = ("1 stazionario uniforme, 2 stazionario non uniforme, 3 non stazionario uniforme, "
              "4 non stazionario non uniforme.")


def _type_param(label: str, it: str, default: int = 1, group: str = "Tipo di input") -> Param:
    return Param(label + " input type", f"Tipo di input: {it}", "", "choice", default, 1, 4,
                 _TYPE_HELP, group, False, INPUT_TYPE_CHOICES)


def _dhm_schema() -> FileSchema:
    S, T = "Spazio", "Tempo"
    space = _sec(("! Space",), [
        Param("Grid spacing along the x-direction", "Passo della griglia in x", "m", "float", 25.0, 0.001, None,
              "Passo del DTM lungo x.", S),
        Param("Grid spacing along the y-direction", "Passo della griglia in y", "m", "float", 25.0, 0.001, None,
              "Passo del DTM lungo y.", S),
        Param("Number of row, DEM size along the y-direction", "Numero di righe del DTM (N)", "-", "int", 1, 1, None,
              "Righe del DTM.", S),
        Param("Number of column, DEM size along the x-direction", "Numero di colonne del DTM (M)", "-", "int", 1, 1,
              None, "Colonne del DTM.", S),
        Param("X low left corner coordinate", "Coordinata X dell'angolo in basso a sinistra", "m", "float", 0.0,
              None, None, "Coordinata X dell'angolo inferiore sinistro della griglia.", S),
        Param("Y low left corner coordinate", "Coordinata Y dell'angolo in basso a sinistra", "m", "float", 0.0,
              None, None, "Coordinata Y dell'angolo inferiore sinistro della griglia.", S),
        Param("NoData", "Valore NoData", "-", "float", -9999.0, None, None, "Valore dei punti senza dato.", S),
        Param("ID of the outlet main channel", "ID del canale principale alla chiusura", "-", "int", 0, 0, None,
              "Identificativo (id_ch_main di LANDMARK) del canale principale del bacino.", S),
        Param("River section x-coordinate rs_x", "Sezione di chiusura, coordinata X", "m", "float", 0.0, None, None,
              "Coordinata X della sezione di chiusura.", S),
        Param("River section x-coordinate rs_y", "Sezione di chiusura, coordinata Y", "m", "float", 0.0, None, None,
              "Coordinata Y della sezione di chiusura.", S),
    ])
    time = _sec(("! Time",), [
        Param("Time interval (delta_t)", "Passo temporale", "s", "float", 3600.0, 1, None, "Intervallo di calcolo.", T),
        Param("Total number of intervals (k_db)", "Numero totale di intervalli", "-", "int", 72, 1, None,
              "Lunghezza dei dati meteo, in intervalli.", T),
        Param("Start simulation interval (k_isim)", "Primo intervallo simulato", "-", "int", 1, 1, None,
              "Intervallo iniziale della simulazione.", T),
        Param("End simulation interval (k_fsim)", "Ultimo intervallo simulato", "-", "int", 72, 1, None,
              "Intervallo finale della simulazione.", T),
    ])
    meteo_hdr = (DASH, "! METEO inputs options ",
                 "! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)",
                 "! (run METEO_GEN, PAR_GEN, RG, SF to update results)", DASH)
    meteo = Section(meteo_hdr, tuple(
        Param(v[1], f"Tipo di input: {v[4]}", "", "choice", 3, 1, 4,
              "1-2 costante nel tempo, 3-4 serie temporale (meteo/<var>/input_dhm/<var>.dat per il tipo 3).",
              "Forzanti meteo", False, INPUT_TYPE_CHOICES) for v in METEO_VARS))
    si_hdr = (DASH, "! SI units conversion", "! input data units -> SI units",
              "! (run METEO_GEN, PAR_GEN, RG, SF to update results)", DASH)
    si = Section(si_hdr, tuple(
        Param(v[2], f"Conversione in SI: {v[4]}", v[5] + " -> SI", "float", v[6], None, None, v[7], "Conversioni SI")
        for v in METEO_VARS))
    rg_hdr = (DASH, "! RUNOFF GENERATION Parameters options    ",
              "! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)",
              "! (run PAR_GEN, RG, SF to update results)", DASH)
    rg = Section(rg_hdr, tuple(_type_param(p[0], p[1], 1, "Tipo di input: suolo") for p in RG_PARAMS))
    rgc = _sec(("! RUNOFF GENERATION Computation Parameters ", "! (run RG, SF to update results)"), [
        Param("nr_ist", "Passi di calcolo dell'infiltrazione (nr_ist)", "-", "int", 36, 1, None,
              "Sottopassi per intervallo nel bilancio di infiltrazione.", "Calcolo RG", True),
        Param("nr_st", "Passi di calcolo dell'immagazzinamento (nr_st)", "-", "int", 36, 1, None,
              "Sottopassi per intervallo nel bilancio di immagazzinamento.", "Calcolo RG", True)])
    sf_hdr = (DASH, "! SURFACE FLOW Parameters options         ",
              "! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)",
              "(run PAR_GEN, SF to update results)", DASH)
    sf = Section(sf_hdr, tuple(_type_param(p[0], p[1], 1, "Tipo di input: alvei") for p in SF_PARAMS))
    sfc = _sec(("! SURFACE FLOW Computation Parameters ", "! (run SF to update results)"), [
        Param("nr_sf", "Sottopassi di propagazione (nr_sf)", "-", "int", 5, 1, None,
              "Sottopassi per intervallo nel reticolo.", "Calcolo SF", True),
        Param("max_it_mc", "Iterazioni massime Muskingum-Cunge", "-", "int", 10, 1, None,
              "Numero massimo di iterazioni.", "Calcolo SF", True)])
    return FileSchema("input_dhm.dat", "Griglia, tempo e opzioni di input del modello (DHM)",
                      (space, time, meteo, si, rg, rgc, sf, sfc),
                      "Letto da meteo_gen, par_gen, rg, sf, sf_sed, gu.", closing=DASH)


def _const_rows(rows, group) -> tuple[Param, ...]:
    return tuple(Param(r[0], r[1], r[2], "float", r[3], r[4], r[5], r[6], group) for r in rows)


def _const_schema() -> FileSchema:
    meteo = Section(
        (DASH, "! METEO DATA time and space constant (run METEO_GEN, PAR_GEN, RG, SF to update results)",
         "! (Spatially Constant: 1, Spatially Average: 2,  3   4)", DASH),
        tuple(Param(v[3], f"{v[4]} (valore costante)", v[5], "float", 0.0, None, None,
                    "Valore usato se il tipo di input in input_dhm.dat e' 1 (nelle unita' dei dati).",
                    "Forzanti costanti") for v in METEO_VARS))
    rg = Section((DASH, "! RUNOFF GENERATION Parameters Steady Uniform (run PAR_GEN, RG, SF to update results)", DASH),
                 _const_rows(RG_PARAMS, "Suolo e vegetazione"))
    sf = Section((DASH, "! SURFACE FLOW Parameters Steady Uniform (run PAR_GEN, RG, SF to update results)", DASH),
                 _const_rows(SF_PARAMS, "Alvei e propagazione"))
    return FileSchema("constant_mph.dat", "Parametri uniformi di suolo, vegetazione e alveo", (meteo, rg, sf),
                      "Valori dei parametri di tipo 1; aggiornato da rk1_gen, geom_gen, theta_gen.",
                      align="left", closing=DASH)


def _sed_schema() -> FileSchema:
    G, P_, M = "Classi granulometriche", "Parametri fisici", "MUSLE"
    s1 = Section(("! input_sed.dat  -  parameters of the sediment module (sf_sed)",
                  "! Lines are read in this order; the text before the sign equal is only a label.",
                  "! Do not use the sign equal in comments.", "!",
                  "! ---------------- GRAIN CLASSES ----------------"), (
        Param("nc_sed", "Numero di classi granulometriche", "-", "int", 3, 1, 10,
              "Numero di classi (fini, sabbia, ghiaia).", G),
        Param("d_c", "Diametri delle classi", "m", "floatlist", [0.00002, 0.0005, 0.02], 1e-7, 1,
              "Un diametro per classe: fini (limo/argilla), sabbia, ghiaia.", G),
        Param("f_hill", "Frazioni dei sedimenti prodotti dai versanti", "-", "floatlist", [0.5, 0.4, 0.1], 0, 1,
              "Composizione del sedimento prodotto dai versanti; la somma deve essere 1.", G),
        Param("f_bed", "Frazioni del letto dell'alveo", "-", "floatlist", [0.05, 0.35, 0.60], 0, 1,
              "Composizione del letto erodibile; la somma deve essere 1.", G)))
    s2 = Section(("!", "! ---------------- PHYSICAL ----------------"), (
        Param("rho_s", "Densita' del sedimento", "kg/m3", "float", 2650.0, 1000, 4000, "Densita' dei grani.", P_),
        Param("poros", "Porosita' del letto", "-", "float", 0.4, 0, 0.9, "Porosita' dello strato di letto.", P_),
        Param("hb0", "Spessore dello strato di letto erodibile", "m", "float", 0.3, 0, None,
              "Domina il risultato: verificare con dati di campagna.", P_),
        Param("Q_bf", "Portata a bordo pieno alla chiusura", "m3/s", "float", 10.0, 0, None,
              "Dimensiona il volume iniziale del letto; per ogni link scala con (area a monte/area bacino)^0.8.", P_),
        Param("tau_ce", "Sforzo critico di erosione dei fini", "Pa", "float", 1.0, 0, None, "Letto coesivo.", P_),
        Param("M_ero", "Costante di erosione dei fini (Partheniades)", "kg/m2/s", "float", 1.0e-4, 0, None,
              "Tasso di erosione.", P_)))
    s3 = Section(("!", "! ---------------- MUSLE (uniform on the basin) ----------------"), (
        Param("K_usle", "Erodibilita' del suolo K", "unita' SWAT", "float", 0.30, 0, 1,
              "Numericamente uguale a K US customary (tipico 0.1-0.5). Dal valore SI di ESDAC dividere per 0.1317.", M),
        Param("LS_usle", "Fattore topografico LS", "-", "float", 1.0, 0, None,
              "Usato dove mancano i CSV per elemento.", M),
        Param("C_usle", "Fattore di copertura C", "-", "float", 0.1, 0, 1, "Usato dove mancano i CSV per elemento.", M),
        Param("P_usle", "Fattore di pratica di conservazione P", "-", "float", 1.0, 0, 1,
              "1 se non ci sono informazioni.", M),
        Param("CFRG_usle", "Fattore dei frammenti grossolani", "-", "float", 1.0, 0, 1, "Coarse fragment factor.", M),
        Param("f_gwf_musle", "Peso del deflusso sotterraneo in MUSLE", "-", "float", 1.0, 0, 1,
              "Il deflusso di MUSLE e' Q_sf + f * Q_gwf: 0 solo superficiale, 1 tutto il flusso laterale.", M)))
    return FileSchema("input_sed.dat", "Parametri del sedimento (sf_sed)", (s1, s2, s3),
                      "L'ordine delle righe e' fisso; il testo prima di `=` e' solo un'etichetta. "
                      "Niente `=` nei commenti.", align="left")


_YN = (("N", "Nord"), ("S", "Sud"))


def _theta_schema() -> FileSchema:
    G = "Evento"
    sec = Section(
        (DASH, "! THETA_GEN: umidita' iniziale del suolo da ERA5-Land",
         "! (copiare questo file nella cartella di run con il nome input_theta.dat)",
         "! (run THETA_GEN, che aggiorna rk_theta_up e rk_theta_low in constant_mph.dat, poi PAR_GEN, RG, SF)", DASH),
        (Param("Data inizio evento (aaaa-mm-gg)", "Data di inizio evento", "aaaa-mm-gg", "date", "2026-03-31",
               None, None, "Data (UTC) dell'inizio dell'evento.", G),
         Param("Ora inizio evento UTC (0-23)", "Ora di inizio evento (UTC)", "h", "int", 0, 0, 23, "Ora UTC.", G),
         Param("Fuso UTM", "Fuso UTM", "-", "int", 33, 1, 60, "Fuso UTM del bacino.", G),
         Param("Emisfero (N o S)", "Emisfero", "-", "choice", "N", None, None, "N o S.", G, False, _YN),
         Param("Passo punti di campionamento (km)", "Passo dei punti di campionamento", "km", "float", 5.0, 0.1,
               None, "Passo dei punti ERA5-Land sul bacino.", G),
         Param("Aggiorna constant_mph.dat (1 si, 0 no)", "Aggiorna constant_mph.dat", "", "bool", 1, 0, 1,
               "1 scrive i nuovi rk_theta in constant_mph.dat (copia in constant_mph_prev.dat).", G)))
    return FileSchema("input_theta.dat", "theta_gen: umidita' iniziale del suolo (ERA5-Land)", (sec,),
                      "Richiede internet.", closing=DASH)


def _rk1_schema() -> FileSchema:
    G = "Suolo"
    sec = Section(
        (DASH, "! RK1_GEN: conducibilita' idraulica a saturazione rK_1 da SoilGrids",
         "! (copiare questo file nella cartella di run con il nome input_rk1.dat)",
         "! (run RK1_GEN, che aggiorna rK_1 in constant_mph.dat, poi PAR_GEN, RG, SF)", DASH),
        (Param("Fuso UTM", "Fuso UTM", "-", "int", 33, 1, 60, "Fuso UTM del bacino.", G),
         Param("Emisfero (N o S)", "Emisfero", "-", "choice", "N", None, None, "N o S.", G, False, _YN),
         Param("Aggiorna constant_mph.dat (1 si, 0 no)", "Aggiorna constant_mph.dat", "", "bool", 1, 0, 1,
               "1 scrive rK_1 in constant_mph.dat.", G)))
    return FileSchema("input_rk1.dat", "rk1_gen: conducibilita' idraulica da SoilGrids", (sec,),
                      "Richiede internet.", closing=DASH)


def _manning(label: str, it: str) -> Param:
    return Param(label, it, "s/m^(1/3)", "float", 0.035, 0.005, 0.5, "Coefficiente di Manning della classe.",
                 "Scabrezza")


def _geom_schema() -> FileSchema:
    G1, G2 = "Sezioni", "Scabrezza"
    s1 = Section(
        (DASH, "! GEOM_GEN: geometria degli alvei (W_R0_sn_c, P_R0_sn_c) dalle sezioni del DTM",
         "! e, se richiesto, scabrezza (rkS_sf_c) dalla copertura del suolo a 10 m.",
         "! Copiare questo file come input_geom.dat nella cartella di run.",
         "! Il DTM deve essere un GeoTIFF senza compressione, nello stesso sistema di",
         "! coordinate della griglia del modello. Si puo' scrivere anche il percorso completo.", DASH), (
        Param("File DTM ad alta risoluzione", "DTM ad alta risoluzione", "", "str", "DTM_1m.tif", None, None,
              "GeoTIFF non compresso, stesso sistema di coordinate del modello.", G1),
        Param("Area drenata minima delle sezioni (km2)", "Area drenata minima delle sezioni", "km2", "float", 10.0,
              0, None, "Sezioni solo a valle di questa area.", G1),
        Param("Passo delle sezioni lungo i link (m)", "Passo delle sezioni lungo i link", "m", "float", 200.0, 1,
              None, "Distanza fra sezioni.", G1),
        Param("Semi-larghezza delle sezioni (m)", "Semi-larghezza delle sezioni", "m", "float", 150.0, 1, None,
              "Meta' della larghezza della sezione rilevata sul DTM.", G1),
        Param("Portata di riferimento alla chiusura (m3/s)", "Portata di riferimento alla chiusura", "m3/s",
              "float", 500.0, 0, None, "Portata alla quale si misurano larghezza e perimetro.", G1),
        Param("Aggiorna constant_mph.dat (1 si, 0 no)", "Aggiorna constant_mph.dat", "", "bool", 1, 0, 1,
              "1 scrive W_R0_sn_c e P_R0_sn_c in constant_mph.dat.", G1)))
    s2 = Section(
        (DASH, "! Scabrezza: con 1 scarica la copertura del suolo (serve internet) e aggiorna",
         "! anche rkS_sf_c; con 0 usa il valore di rkS_sf_c presente in constant_mph.dat.",
         "! I coefficienti di Manning delle classi si possono cambiare.", DASH), (
        Param("Scabrezza da copertura del suolo (1 si, 0 no)", "Scabrezza da copertura del suolo", "", "bool", 0, 0,
              1, "1 scarica la copertura (internet) e aggiorna rkS_sf_c.", G2),
        Param("Fuso UTM", "Fuso UTM", "-", "int", 33, 1, 60, "Fuso UTM del bacino.", G2),
        Param("Emisfero (N o S)", "Emisfero", "-", "choice", "N", None, None, "N o S.", G2, False, _YN),
        _manning("Manning acqua (alveo attivo)", "Manning: acqua"),
        _manning("Manning suolo nudo (barre di ghiaia)", "Manning: suolo nudo"),
        _manning("Manning colture", "Manning: colture"),
        _manning("Manning prati e arbusti", "Manning: prati e arbusti"),
        _manning("Manning vegetazione allagata", "Manning: vegetazione allagata"),
        _manning("Manning edificato", "Manning: edificato"),
        _manning("Manning alberi", "Manning: alberi")))
    return FileSchema("input_geom.dat", "geom_gen: geometria degli alvei dalle sezioni del DTM", (s1, s2),
                      "Richiede un DTM ad alta risoluzione; la scabrezza richiede internet.", closing=DASH)


_SAVE = ((0, "Nessuno"), (1, "Solo SHP"), (2, "Solo BIN"), (3, "BIN e SHP"))


def _lm_schema() -> FileSchema:
    H, O, S = "Intestazione", "Opzioni LANDMARK", "Salvataggio"
    s1 = Section((DASH, "! HEADER", DASH), (
        Param("Grid spacing along the x-direction", "Passo della griglia in x", "m", "float", 25.0, 0.001, None,
              "Passo del DTM.", H),
        Param("Grid spacing along the y-direction", "Passo della griglia in y", "m", "float", 25.0, 0.001, None,
              "Passo del DTM.", H),
        Param("Number of row, DEM size along the y-direction", "Righe del DTM (N)", "-", "int", 1, 1, None, "", H),
        Param("Number of column, DEM size along the x-direction", "Colonne del DTM (M)", "-", "int", 1, 1, None, "", H),
        Param("X low left corner coordinate", "X angolo in basso a sinistra", "m", "float", 0.0, None, None, "", H),
        Param("Y low left corner coordinate", "Y angolo in basso a sinistra", "m", "float", 0.0, None, None, "", H),
        Param("NoData", "Valore NoData", "-", "float", -9999.0, None, None, "", H)))
    s2 = Section((DASH79, "! LANDMARKS options", DASH79), (
        Param("Type of landscape (Natural drainage basin:0, Flood Plane:1)", "Tipo di paesaggio", "", "choice", 0,
              0, 1, "0 bacino idrografico naturale, 1 pianura alluvionale.", O, False,
              ((0, "Bacino naturale"), (1, "Pianura alluvionale"))),
        Param("Lenth threshold (m)", "Soglia di lunghezza", "m", "float", 0.0, 0, None, "", O, True),
        Param("Difference in height threshold (m)", "Soglia di dislivello", "m", "float", 0.0, 0, None, "", O, True),
        Param("Slope threshold", "Soglia di pendenza", "-", "float", 0.0, 0, None, "", O, True),
        Param("Area inflow threshold", "Soglia di area drenata per il reticolo", "m2", "float", 1000000.0, 0, None,
              "Area minima drenata per definire un canale.", O),
        Param("Horton Stream Order threshold", "Soglia ordine di Horton", "-", "int", 0, 0, 20, "", O, True),
        Param("Ridge network starting at thalweg junctions (NO:0, YES:1)", "Creste dalle giunzioni dei talweg", "",
              "choice", 1, 0, 1, "", O, True, ((0, "No"), (1, "Si"))),
        Param("Number of river sections", "Numero di sezioni (rs.dat)", "-", "int", 0, 0, None,
              "Se > 0 legge rs.dat.", O, True),
        Param("Main channel choice (area:0, length:1, hso:2)", "Criterio del canale principale", "", "choice", 0, 0,
              2, "", O, False, ((0, "Area"), (1, "Lunghezza"), (2, "Ordine di Horton")))))
    save_rows = (
        ("1. Thalweg points saving", "Salvataggio punti del talweg", 2, False),
        ("2. Thalweg network saving", "Salvataggio rete dei talweg", 3, False),
        ("3. Endorheic points saving", "Salvataggio punti endoreici", 0, True),
        ("4. Saddle points saving", "Salvataggio selle", 0, True),
        ("5. Saddle spill saving", "Salvataggio sversamenti delle selle", 0, True),
        ("6. Ridgelines points saving", "Salvataggio punti delle creste", 0, True),
        ("7. Ridgelines network saving", "Salvataggio rete delle creste", 0, True),
    )
    s3 = Section((DASH79, "! Saving options (NO: 0 | SHP only: 1 | BIN only: 2 | BIN and SHP: 3)", DASH79), tuple(
        Param(lbl, it, "", "choice", d, 0, 3, "GU richiede thalweg_pnt.bin e thalweg_net.bin.", S, adv, _SAVE)
        for lbl, it, d, adv in save_rows))
    return FileSchema("input_lm.dat", "LANDMARK: griglia e opzioni di estrazione del reticolo", (s1, s2, s3),
                      "Le righe d'intestazione sono posizionali (3 + 3 + 3).")


def _simple_schema(filename, title, group, rows, header, desc) -> FileSchema:
    sec = Section(tuple(header), tuple(Param(r[0], r[1], r[2], r[3], r[4], None, None, r[5], group) for r in rows))
    return FileSchema(filename, title, (sec,), desc, align="left")


def _dam_schema() -> FileSchema:
    rows = (
        ("A_min_km2", "Area minima sottesa", "km2", "float", 20.0, "Area minima sottesa dalla sezione."),
        ("step_m", "Distanza fra sezioni candidate", "m", "float", 500.0, "Distanza lungo il reticolo."),
        ("H_list", "Altezze di sbarramento provate", "m", "floatlist", [30, 35, 40, 45, 50, 55, 60],
         "Altezze sul talweg."),
        ("freeboard", "Franco", "m", "float", 3.0, "Livello massimo di regolazione = coronamento - franco."),
        ("crest_width", "Larghezza del coronamento", "m", "float", 8.0, ""),
        ("slope_up", "Scarpa di monte", "-", "float", 3.0, "Orizzontale/verticale."),
        ("slope_down", "Scarpa di valle", "-", "float", 2.5, "Orizzontale/verticale."),
        ("L_crest_max", "Lunghezza massima del coronamento", "m", "float", 250.0, "Sinistra + destra."),
        ("V_min_Mm3", "Volume d'invaso minimo", "Mm3", "float", 1.0, "Per la classifica."),
        ("n_best", "Numero di sezioni migliori", "-", "int", 30, "Sezioni riportate nella maschera degli invasi."),
        ("write_masks", "Scrive dam_reservoirs.shp", "", "bool", 1, "1 scrive la maschera."),
        ("smooth_m", "Tratto per la direzione della valle", "m", "float", 150.0, "A monte e a valle."),
        ("axis_angles", "Rotazioni dell'asse provate", "gradi", "floatlist", [-30, -15, 0, 15, 30], ""),
        ("D_dn", "Tratto a valle per l'aggiramento della spalla", "m", "float", 1000.0, ""),
    )
    return _simple_schema("dam_siting.dat", "DAM_SITING: sezioni di sbarramento", "Sbarramenti", rows,
                          ("! DAM_SITING - parametri (chiave = valore; commenti con ! o #)",),
                          "Facoltativo: se presente LANDMARK attiva il modulo.")


def _hand_schema() -> FileSchema:
    rows = (
        ("A_ch_km2", "Area minima per definire il reticolo", "km2", "float", 1.0, ""),
        ("h_storage", "Tirante massimo per le zone di accumulo", "m", "float", 1.0, ""),
        ("d_max", "Distanza massima dal reticolo", "m", "float", 1500.0, "Lungo il deflusso."),
        ("slope_max", "Pendenza massima delle zone di accumulo", "-", "float", 0.03, ""),
        ("A_zone_min_ha", "Area minima di una zona", "ha", "float", 5.0, ""),
        ("write_slope", "Scrive la mappa delle pendenze", "", "bool", 1, ""),
    )
    return _simple_schema("hand.dat", "HAND_MAP: zone di accumulo", "HAND", rows, ("! HAND_MAP - parametri",),
                          "Facoltativo: se presente LANDMARK attiva il modulo.")


def _build() -> dict[str, FileSchema]:
    out = {}
    for fn in (_dhm_schema, _const_schema, _sed_schema, _theta_schema, _rk1_schema, _geom_schema,
               _lm_schema, _dam_schema, _hand_schema):
        s = fn()
        out[s.filename] = s
    return out


SCHEMAS: dict[str, FileSchema] = _build()
INPUT_FILES = tuple(SCHEMAS)


def get_schema(filename: str) -> FileSchema:
    """Schema di un file di input (KeyError con messaggio chiaro se sconosciuto)."""
    try:
        return SCHEMAS[filename]
    except KeyError:
        raise KeyError(f"File di input sconosciuto: {filename}. Disponibili: {', '.join(SCHEMAS)}") from None


def all_params(filename: str) -> list[Param]:
    return [p for s in get_schema(filename).sections for p in s.params]


def find_param(filename: str, key: str) -> Param | None:
    """Parametro per etichetta (la corrispondenza esatta ha la precedenza, poi il prefisso)."""
    k = norm_label(key)
    ps = all_params(filename)
    for p in ps:
        if norm_label(p.key_prefix) == k:
            return p
    for p in ps:
        if norm_label(p.key_prefix).startswith(k):
            return p
    return None


def groups(filename: str) -> dict[str, list[Param]]:
    """Parametri raggruppati (ordine di apparizione) per costruire i moduli di modifica."""
    out: dict[str, list[Param]] = {}
    for p in all_params(filename):
        out.setdefault(p.group or "Generale", []).append(p)
    return out


def unknown_items(filename: str, dat: DatFile):
    """Righe del file non descritte dallo schema (tabella avanzata)."""
    known = [norm_label(p.key_prefix) for p in all_params(filename)]
    if filename == "input_dhm.dat":
        known += [norm_label(x) for x in RS_Y_LABELS]
    return [it for it in dat.items() if not any(norm_label(it.label).startswith(k) for k in known)]


def validate_dat(filename: str, dat: DatFile) -> list[str]:
    """Controlli di coerenza: valori mancanti, non numerici o fuori limite. Messaggi in italiano."""
    msgs: list[str] = []
    for p in all_params(filename):
        v = dat.get(p.key_prefix)
        if v is None and p.key_prefix == RS_Y_LABELS[0]:
            v = dat.get(RS_Y_LABELS[1])
        if v is None:
            msgs.append(f"{filename}: manca il parametro '{p.key_prefix}'.")
            continue
        numeric = p.kind in ("float", "int", "bool") or (p.kind == "choice" and not isinstance(p.default, str))
        if numeric:
            try:
                x = float(v.split()[0].replace("D", "E").replace("d", "e"))
            except (ValueError, IndexError):
                msgs.append(f"{filename}: '{p.key_prefix}' non e' un numero ({v!r}).")
                continue
            if p.vmin is not None and x < p.vmin:
                msgs.append(f"{filename}: '{p.key_prefix}' = {v} e' sotto il minimo ({p.vmin}).")
            if p.vmax is not None and x > p.vmax:
                msgs.append(f"{filename}: '{p.key_prefix}' = {v} e' sopra il massimo ({p.vmax}).")
        elif p.kind == "floatlist":
            try:
                [float(t.replace("D", "E")) for t in v.split()]
            except ValueError:
                msgs.append(f"{filename}: '{p.key_prefix}' deve essere un elenco di numeri ({v!r}).")
    if filename == "input_sed.dat":
        n = dat.get_int("nc_sed", 0)
        for k in ("d_c", "f_hill", "f_bed"):
            lst = dat.get_floats(k, [])
            if n and len(lst) != n:
                msgs.append(f"input_sed.dat: '{k}' deve avere {n} valori (ne ha {len(lst)}).")
        for k in ("f_hill", "f_bed"):
            lst = dat.get_floats(k, [])
            if lst and abs(sum(lst) - 1.0) > 1e-3:
                msgs.append(f"input_sed.dat: la somma di '{k}' deve essere 1 (e' {sum(lst):g}).")
    return msgs


def render_default(filename: str, values: dict | None = None) -> str:
    """Testo del file con i valori predefiniti (o `values[key_prefix]`), nel formato letto dai programmi."""
    sch = get_schema(filename)
    values = values or {}
    out: list[str] = []
    for sec in sch.sections:
        out.extend(sec.header)
        for p in sec.params:
            txt = fmt_value(values.get(p.key_prefix, p.default))
            if sch.align == "right":
                out.append(f"{p.key_prefix} =".ljust(46) + txt.rjust(24))
            else:
                out.append(f"{p.key_prefix} =".ljust(28) + txt)
    if sch.closing:
        out.append(sch.closing)
    return "\n".join(out) + "\n"


if __name__ == "__main__":
    logging.basicConfig(level=logging.INFO)
    for name in SCHEMAS:
        log.info("%s: %d parametri", name, len(all_params(name)))
