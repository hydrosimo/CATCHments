"""Lettori dei file binari di CATCHments (little endian).

Formati ricavati da ``matlab/dhm_bin_v2.m`` e ``matlab/read_sed.m``:

* ``node.bin`` / ``link.bin``: int64 e double (record a lunghezza variabile);
* ``*_met.bin``, ``*_par.bin``, ``*_flow_par.bin``, ``*_runoff.bin``, ``*_iuh.bin``,
  ``*_flow.bin``, ``*_sed.bin``: double, un blocco per elemento (stesso ordine di node/link.bin);
* ``thalweg_pnt.bin`` (LANDMARK): int32/float32, record a lunghezza variabile;
* ``thalweg_pnt_gu.bin`` (GU): int32, record a lunghezza variabile.

I valori della simulazione (passi, nr_sf, griglia...) si leggono per ETICHETTA da
``input_dhm.dat``, mai per posizione.
"""
from __future__ import annotations

import logging
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, List, Optional, Tuple

import numpy as np

log = logging.getLogger(__name__)

__all__ = [
    "DataError", "InputDHM", "read_input_dhm", "read_label_values",
    "read_node_bin", "read_link_bin", "read_thalweg_bin", "read_thalweg_gu_bin",
    "read_flow", "read_runoff", "read_iuh", "read_sed", "read_met", "read_par",
    "read_flow_par", "FLOW_VARS_NODE", "FLOW_VARS_LINK", "RUNOFF_VARS", "PAR_VARS",
]


class DataError(Exception):
    """File mancante o incoerente (messaggio leggibile dall'utente)."""


# --------------------------------------------------------------------------- input_dhm.dat
def read_label_values(path: Path | str) -> List[Tuple[str, str]]:
    """Coppie (etichetta, valore) di un file ``etichetta = valore``.

    Il valore e' dopo l'ULTIMO ``=``; si saltano commenti (``!``) e righe di trattini.
    """
    path = Path(path)
    if not path.is_file():
        raise DataError(f"File non trovato: {path}")
    out: List[Tuple[str, str]] = []
    with open(path, "r", errors="replace") as fh:
        for raw in fh:
            s = raw.strip()
            if not s or s.startswith("!") or s.startswith("-") or "=" not in s:
                continue
            lab, val = s.rsplit("=", 1)
            out.append((lab.strip(), val.strip()))
    return out


def _find(items: List[Tuple[str, str]], prefix: str, numeric: bool = True) -> Optional[str]:
    p = prefix.lower().replace(" ", "")
    for lab, val in items:
        if lab.lower().replace(" ", "").startswith(p):
            if not numeric:
                return val
            try:
                float(val.split()[0].replace("D", "E").replace("d", "e"))
                return val
            except (ValueError, IndexError):
                continue
    return None


def _num(val: str) -> float:
    return float(val.split()[0].replace("D", "E").replace("d", "e"))


@dataclass
class InputDHM:
    """Parametri di ``input_dhm.dat`` usati dai lettori."""
    delta_x: float
    delta_y: float
    n_rows: int
    n_cols: int
    xll: float
    yll: float
    nodata: float
    id_ch_main: int
    delta_t: float
    k_db: int
    k_isim: int
    k_fsim: int
    nr_sf: int
    rs_x: Optional[float] = None
    rs_y: Optional[float] = None
    met_types: Optional[Dict[str, int]] = None

    @property
    def nt(self) -> int:
        """Numero di passi di calcolo di sf (gli istanti salvati sono nt+1)."""
        return self.nr_sf * (self.k_fsim - (self.k_isim - 1))

    @property
    def delta_tt(self) -> float:
        return self.delta_t / self.nr_sf


_MET_LABELS = [
    ("p", "Precipitation p input type"),
    ("p_a", "Atm pressure p_a input type"),
    ("T_z1", "Temperature T_z1 input type"),
    ("T_z2", "Temperature T_z2 input type"),
    ("u_z2", "Wind velocity u_z2 input type"),
    ("rh_z2", "Umidity rh_z2 input type"),
    ("Qn", "Net Radiation Qn input type"),
]


def read_input_dhm(path: Path | str) -> InputDHM:
    """Legge ``input_dhm.dat`` per etichetta."""
    items = read_label_values(path)

    def req(prefix: str) -> float:
        v = _find(items, prefix)
        if v is None:
            raise DataError(f'"{prefix}" non trovato (o non numerico) in {Path(path).name}')
        return _num(v)

    def opt(prefix: str) -> Optional[float]:
        v = _find(items, prefix)
        return None if v is None else _num(v)

    types = {}
    for key, lab in _MET_LABELS:
        v = opt(lab)
        if v is not None:
            types[key] = int(v)
    return InputDHM(
        delta_x=req("Grid spacing along the x"), delta_y=req("Grid spacing along the y"),
        n_rows=int(req("Number of row")), n_cols=int(req("Number of column")),
        xll=req("X low left corner"), yll=req("Y low left corner"),
        nodata=opt("NoData") if opt("NoData") is not None else -9999.0,
        id_ch_main=int(opt("ID of the outlet main channel") or 0),
        delta_t=req("Time interval"), k_db=int(req("Total number of intervals")),
        k_isim=int(req("Start simulation interval")), k_fsim=int(req("End simulation interval")),
        nr_sf=int(req("nr_sf")), rs_x=opt("River section x-coordinate rs_x"),
        rs_y=opt("River section x-coordinate rs_y"), met_types=types or None,
    )


# --------------------------------------------------------------------------- helpers
def _need(path: Path) -> Path:
    if not Path(path).is_file():
        raise DataError(f"File non trovato: {path}")
    return Path(path)


def _f64(path: Path) -> np.ndarray:
    return np.memmap(_need(path), dtype="<f8", mode="r")


def _block(path: Path, n_el: int, per_el: int, name: str) -> np.ndarray:
    a = _f64(path)
    if a.size != n_el * per_el:
        raise DataError(
            f"{Path(path).name}: {a.size} valori, attesi {n_el * per_el} "
            f"({n_el} elementi x {per_el}). Il file non corrisponde a input_dhm.dat o a node/link.bin.")
    return a.reshape(n_el, per_el)


# --------------------------------------------------------------------------- node.bin / link.bin
def read_node_bin(path: Path | str) -> Dict[str, object]:
    """Topologia dei nodi. Chiavi: id_node, id_twpt, n_lkin, id_lkin (lista di array),
    id_lkout, Z, dim_dac, d (lista), A (lista, celle drenate)."""
    w = np.fromfile(_need(Path(path)), dtype="<i8")
    n = int(w[0])
    p = 1
    ids, twpt, nin, lkin, lkout, zz, dim, dd, aa = [], [], [], [], [], [], [], [], []
    for _ in range(n):
        ids.append(w[p]); twpt.append(w[p + 1]); k = int(w[p + 2]); nin.append(k)
        lkin.append(w[p + 3:p + 3 + k].copy()); p += 3 + k
        lkout.append(w[p]); zz.append(w[p + 1:p + 2].view("<f8")[0]); m = int(w[p + 2]); dim.append(m)
        dd.append(w[p + 3:p + 3 + m].copy()); aa.append(w[p + 3 + m:p + 3 + 2 * m].copy())
        p += 3 + 2 * m
    if p != w.size:
        raise DataError(f"{Path(path).name}: lunghezza inattesa ({p} parole lette su {w.size})")
    return dict(id_node=np.array(ids, dtype=np.int64), id_twpt=np.array(twpt, dtype=np.int64),
                n_lkin=np.array(nin, dtype=np.int64), id_lkin=lkin,
                id_lkout=np.array(lkout, dtype=np.int64), Z=np.array(zz, dtype=float),
                dim_dac=np.array(dim, dtype=np.int64), d=dd, A=aa)


def read_link_bin(path: Path | str) -> Dict[str, object]:
    """Topologia e geometria dei link. Chiavi: id_link, n_pt, id_pt (lista di array,
    indici 1-based in thalweg_pnt.bin), id_start, id_end, length, slope, dim_dac, d, A."""
    w = np.fromfile(_need(Path(path)), dtype="<i8")
    n = int(w[0])
    p = 1
    ids, npt, ipt, st, en, ln, sl, dim, dd, aa = [], [], [], [], [], [], [], [], [], []
    for _ in range(n):
        ids.append(w[p]); k = int(w[p + 1]); npt.append(k)
        ipt.append(w[p + 2:p + 2 + k].copy()); p += 2 + k
        st.append(w[p]); en.append(w[p + 1])
        ln.append(w[p + 2:p + 3].view("<f8")[0]); sl.append(w[p + 3:p + 4].view("<f8")[0])
        m = int(w[p + 4]); dim.append(m)
        dd.append(w[p + 5:p + 5 + m].copy()); aa.append(w[p + 5 + m:p + 5 + 2 * m].copy())
        p += 5 + 2 * m
    if p != w.size:
        raise DataError(f"{Path(path).name}: lunghezza inattesa ({p} parole lette su {w.size})")
    return dict(id_link=np.array(ids, dtype=np.int64), n_pt=np.array(npt, dtype=np.int64), id_pt=ipt,
                id_start=np.array(st, dtype=np.int64), id_end=np.array(en, dtype=np.int64),
                length=np.array(ln, dtype=float), slope=np.array(sl, dtype=float),
                dim_dac=np.array(dim, dtype=np.int64), d=dd, A=aa)


# --------------------------------------------------------------------------- thalweg
def _record_offsets(w: np.ndarray, n: int, base: int, fixed: int, count_at: int,
                    extra_after: int = 0, chunk: int = 1 << 21) -> np.ndarray:
    """Offset (in parole int32) di n record con ``count`` parole variabili.

    Il record k occupa ``fixed + count + extra_after`` parole e il suo contatore sta alla parola
    ``count_at``. Inseguimento sequenziale a blocchi (poca memoria, ~1 s per 3 milioni di punti).
    """
    pos = np.empty(n, dtype=np.int64)
    p, k, total = base, 0, w.size
    while k < n and p < total:
        s = p
        seg = w[s:min(s + chunk + fixed + 64, total)].tolist()
        limit = s + chunk
        while k < n and p < limit:
            q = p - s
            if q + count_at >= len(seg):
                break
            pos[k] = p
            p += fixed + seg[q + count_at] + extra_after
            k += 1
    if k < n:
        raise DataError("File thalweg troncato o corrotto")
    return pos


def read_thalweg_bin(path: Path | str, ids: Optional[np.ndarray] = None) -> Dict[str, np.ndarray]:
    """Punti del talweg da ``thalweg_pnt.bin`` (LANDMARK): id_pt, i, j (1-based), z (float32), a_in.

    Se ``ids`` (indici 1-based dei punti) e' dato, ritorna solo quei punti, nell'ordine richiesto.
    """
    path = _need(Path(path))
    n = int(np.fromfile(path, dtype="<i8", count=1)[0])
    w = np.memmap(path, dtype="<i4", mode="r")
    pos = _record_offsets(w, n, base=2, fixed=11, count_at=10)
    sel = pos if ids is None else pos[np.asarray(ids, dtype=np.int64) - 1]
    return dict(id_pt=np.asarray(w[sel]), i=np.asarray(w[sel + 1]), j=np.asarray(w[sel + 2]),
                z=np.asarray(w[sel + 3]).view("<f4").astype(float), a_in=np.asarray(w[sel + 6]))


def read_thalweg_gu_bin(path: Path | str, n_pt: int) -> Dict[str, np.ndarray]:
    """``thalweg_pnt_gu.bin`` (GU): per punto pos_node, n_ptin, id_ptin[n_ptin], id_gu (int32).

    Il file non contiene il numero di punti: va passato (``n_pt`` da thalweg_pnt.bin).
    id_gu > 0: id del nodo, < 0: -id link, 0: fuori bacino.
    """
    path = _need(Path(path))
    w = np.memmap(path, dtype="<i4", mode="r")
    pos = _record_offsets(w, n_pt, base=0, fixed=3, count_at=1)
    return dict(pos_node=np.asarray(w[pos]), n_ptin=np.asarray(w[pos + 1]),
                id_gu=np.asarray(w[pos + 2 + w[pos + 1].astype(np.int64)]))


# --------------------------------------------------------------------------- serie temporali
FLOW_VARS_NODE = ("Q_hm_sf", "Q_hm_gwf", "Q_sf")
FLOW_VARS_LINK = ("Q_hm_sf", "Q_hm_gwf", "Q_out_sf", "qq_overland")
RUNOFF_VARS = ("Storage", "theta_up", "theta_low", "e_ip", "e_r", "e_i", "p_n", "f_e", "f_i", "dfd",
               "evaporazione", "wd", "surface_water", "subsurface_water", "delta", "gamma", "r_a")
PAR_VARS = ("rk_Storage", "rk_theta_up", "rk_theta_low", "h", "rl_min", "LAI", "Cc", "rn", "rm", "psi_1",
            "rK_1", "Z_low", "Z_up", "theta_r", "rl_max")
_FLOW_PAR_NODE = ("v_sf", "v_gwf")
_FLOW_PAR_LINK = ("v_sf", "v_gwf", "eQ_sf_outflow", "W_R0_sn_c", "P_R0_sn_c", "b1_sn_c", "d1_sn_c",
                  "b2_sn_c", "d2_sn_c", "Q_sf_outlet_i", "rkS_sf_c")


def _count(run_dir: Path, kind: str) -> int:
    f = Path(run_dir) / f"{kind}.bin"
    _need(f)
    return int(np.fromfile(f, dtype="<i8", count=1)[0])


def read_flow(run_dir: Path | str, kind: str, nt: int) -> Dict[str, np.ndarray]:
    """Portate di ``node_flow.bin`` o ``link_flow.bin`` (kind 'node'|'link').

    Ritorna dict nome -> array (n_elementi, nt+1) (``qq_overland`` ha nt colonne); memmap, nessuna copia.
    Nodi: Q_hm_sf, Q_hm_gwf, Q_sf. Link: Q_hm_sf, Q_hm_gwf, Q_out_sf, qq_overland.
    """
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    t = nt + 1
    if kind == "node":
        a = _block(run_dir / "node_flow.bin", n, 3 * t, "node_flow")
        return {v: a[:, i * t:(i + 1) * t] for i, v in enumerate(FLOW_VARS_NODE)}
    if kind == "link":
        a = _block(run_dir / "link_flow.bin", n, 3 * t + nt, "link_flow")
        out = {v: a[:, i * t:(i + 1) * t] for i, v in enumerate(FLOW_VARS_LINK[:3])}
        out["qq_overland"] = a[:, 3 * t:]
        return out
    raise ValueError("kind deve essere 'node' o 'link'")


def read_runoff(run_dir: Path | str, kind: str, k_db: int) -> Dict[str, np.ndarray]:
    """``*_runoff.bin``: Storage, theta_up, theta_low (k_db+1 colonne) e 14 grandezze di k_db colonne."""
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    a = _block(run_dir / f"{kind}_runoff.bin", n, 3 * (k_db + 1) + 14 * k_db, "runoff")
    out, c = {}, 0
    for i, v in enumerate(RUNOFF_VARS):
        w = k_db + 1 if i < 3 else k_db
        out[v] = a[:, c:c + w]
        c += w
    return out


def read_iuh(run_dir: Path | str, kind: str, nt: int) -> Dict[str, np.ndarray]:
    """``*_iuh.bin``: A_H_sf (nt+1), IUH_sf (nt), A_H_gwf (nt+1), IUH_gwf (nt)."""
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    a = _block(run_dir / f"{kind}_iuh.bin", n, 4 * nt + 2, "iuh")
    sizes = [("A_H_sf", nt + 1), ("IUH_sf", nt), ("A_H_gwf", nt + 1), ("IUH_gwf", nt)]
    out, c = {}, 0
    for v, w in sizes:
        out[v] = a[:, c:c + w]
        c += w
    return out


def read_sed(run_dir: Path | str, kind: str, nt: int) -> np.ndarray:
    """``node_sed.bin`` / ``link_sed.bin``: portata solida in kg/s, array (n_elementi, nc, nt+1).

    Il numero di classi si ricava dalla dimensione del file (come in read_sed.m).
    """
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    f = _need(run_dir / f"{kind}_sed.bin")
    nvals = f.stat().st_size // 8
    per = n * (nt + 1)
    if nvals % per != 0 or f.stat().st_size % 8:
        raise DataError(f"Dimensione di {f.name} incompatibile con nt = {nt} e {n} elementi")
    nc = nvals // per
    # per ogni elemento: (nt+1) x nc, column-major = classe per classe
    return np.memmap(f, dtype="<f8", mode="r").reshape(n, nc, nt + 1)


def read_met(run_dir: Path | str, kind: str, k_db: int,
             met_types: Optional[Dict[str, int]] = None) -> Dict[str, np.ndarray]:
    """``*_met.bin``: per ogni variabile con tipo != 0, k_db valori per elemento."""
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    names = [k for k, _ in _MET_LABELS]
    if met_types:
        names = [k for k in names if met_types.get(k, 0) != 0]
    f = _need(run_dir / f"{kind}_met.bin")
    a = _block(f, n, len(names) * k_db, "met")
    return {v: a[:, i * k_db:(i + 1) * k_db] for i, v in enumerate(names)}


def read_par(run_dir: Path | str, kind: str) -> Dict[str, np.ndarray]:
    """``*_par.bin``: 15 parametri del bilancio idrologico per elemento."""
    run_dir = Path(run_dir)
    n = _count(run_dir, kind)
    a = _block(run_dir / f"{kind}_par.bin", n, len(PAR_VARS), "par")
    return {v: a[:, i] for i, v in enumerate(PAR_VARS)}


def read_flow_par(run_dir: Path | str, kind: str) -> Dict[str, np.ndarray]:
    """``*_flow_par.bin``: nodi v_sf, v_gwf; link anche eQ_sf_outflow, W_R0, P_R0, b1, d1, b2, d2,
    Q_sf_outlet_i, rkS_sf_c."""
    run_dir = Path(run_dir)
    names = _FLOW_PAR_NODE if kind == "node" else _FLOW_PAR_LINK
    n = _count(run_dir, kind)
    a = _block(run_dir / f"{kind}_flow_par.bin", n, len(names), "flow_par")
    return {v: a[:, i] for i, v in enumerate(names)}
