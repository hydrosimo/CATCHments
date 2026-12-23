"""Risultati di un run: portate, sedimento, riepiloghi, profilo longitudinale, esportazione CSV."""
from __future__ import annotations

import csv
import logging
from dataclasses import dataclass
from pathlib import Path
from typing import Dict, Iterable, List, Optional, Sequence, Tuple

import numpy as np

from . import binio
from .binio import DataError, InputDHM
from .network import Link, Network

log = logging.getLogger(__name__)

__all__ = ["Table", "Profile", "RunResults", "CLASS_NAMES_3"]

CLASS_NAMES_3 = ("fini", "sabbia", "ghiaia")


# --------------------------------------------------------------------------- tabella minima
class Table:
    """Tabella a colonne numpy (o stringhe) con ordine delle colonne; niente pandas."""

    def __init__(self, columns: Dict[str, np.ndarray]):
        self._cols = {k: np.asarray(v) for k, v in columns.items()}
        lens = {len(v) for v in self._cols.values()}
        if len(lens) > 1:
            raise ValueError("Colonne di lunghezza diversa")
        self._n = lens.pop() if lens else 0

    @property
    def columns(self) -> List[str]:
        return list(self._cols)

    def __len__(self) -> int:
        return self._n

    def __getitem__(self, name: str) -> np.ndarray:
        return self._cols[name]

    def __contains__(self, name: str) -> bool:
        return name in self._cols

    def rows(self) -> List[tuple]:
        return list(zip(*self._cols.values()))

    def row(self, key_col: str, value) -> Dict[str, object]:
        i = int(np.flatnonzero(self._cols[key_col] == value)[0])
        return {k: v[i] for k, v in self._cols.items()}

    def sorted(self, by: str, descending: bool = False) -> "Table":
        o = np.argsort(self._cols[by], kind="stable")
        if descending:
            o = o[::-1]
        return Table({k: v[o] for k, v in self._cols.items()})

    def to_csv(self, path: Path | str, float_fmt: str = "%.9g") -> Path:
        path = Path(path)
        with open(path, "w", newline="", encoding="utf-8") as fh:
            w = csv.writer(fh)
            w.writerow(self.columns)
            for r in self.rows():
                w.writerow([(float_fmt % v) if isinstance(v, (float, np.floating)) else v for v in r])
        return path

    def __repr__(self) -> str:
        return f"Table({self._n} righe: {', '.join(self.columns)})"


@dataclass
class Profile:
    """Profilo longitudinale dell'asta principale (da monte a valle)."""
    link_ids: np.ndarray
    chainage: np.ndarray        # m dalla testata, un valore per punto
    z_bed: np.ndarray           # quota iniziale del fondo (m), per punto
    z_bed_end: np.ndarray       # quota a fine evento: z_bed + variazione del letto del link (m)
    link_of_point: np.ndarray   # id link di ciascun punto
    table: Table                # una riga per link

    @property
    def length(self) -> float:
        return float(self.chainage[-1]) if len(self.chainage) else 0.0


# --------------------------------------------------------------------------- input_sed.dat
def read_input_sed(path: Path | str) -> Dict[str, object]:
    """Valori scalari/vettori di ``input_sed.dat`` per etichetta (nc_sed, d_c, f_bed, hb0, rho_s, poros...)."""
    out: Dict[str, object] = {}
    for lab, val in binio.read_label_values(path):
        parts = val.replace(",", " ").split()
        try:
            nums = [float(p.replace("D", "E").replace("d", "e")) for p in parts]
        except ValueError:
            continue
        if nums and lab not in out:
            out[lab] = nums[0] if len(nums) == 1 else np.array(nums)
    return out


def _read_csv_table(path: Path) -> Table:
    a = np.genfromtxt(path, delimiter=",", names=True, dtype=float, encoding="utf-8")
    a = np.atleast_1d(a)
    return Table({n: a[n] for n in a.dtype.names})


# --------------------------------------------------------------------------- risultati
class RunResults:
    """Risultati di una cartella di run (letti per etichetta da ``input_dhm.dat``).

    Gli array di portata e sedimento sono memmap: si legge solo cio' che serve.
    Gli elementi sono indicizzati per ID (come nei file di riepilogo); l'ordine delle righe degli
    array e' quello di ``node.bin``/``link.bin`` (``network.nodes``/``links``).
    """

    def __init__(self, run_dir: Path | str, outlet_node_id: Optional[int] = None):
        self.run_dir = Path(run_dir)
        f = self.run_dir / "input_dhm.dat"
        if not f.is_file():
            raise DataError(f"input_dhm.dat non trovato in {self.run_dir}")
        self.input: InputDHM = binio.read_input_dhm(f)
        self._network: Optional[Network] = None
        self._net_has_geom = False
        self._flow: Dict[str, Dict[str, np.ndarray]] = {}
        self._sed: Dict[str, np.ndarray] = {}
        self._outlet_id = outlet_node_id
        self._sed_par: Optional[Dict[str, object]] = None

    # ---- base
    @property
    def nt(self) -> int:
        return self.input.nt

    @property
    def delta_tt(self) -> float:
        return self.input.delta_tt

    @property
    def time_axis(self) -> np.ndarray:
        """Istanti dei risultati di sf (s), nt+1 valori."""
        return np.arange(self.nt + 1) * self.delta_tt

    @property
    def time_hours(self) -> np.ndarray:
        return self.time_axis / 3600.0

    @property
    def network(self) -> Network:
        """Reticolo (senza geometria dei punti: veloce)."""
        if self._network is None:
            self._network = Network.load(self.run_dir, self.input, geometry=False)
        return self._network

    def network_with_geometry(self) -> Network:
        """Reticolo con coordinate e quote dei link (legge thalweg_pnt.bin, ~1 s)."""
        if not self._net_has_geom:
            self._network = Network.load(self.run_dir, self.input, geometry=True)
            self._net_has_geom = True
        return self._network

    def _flow_of(self, kind: str) -> Dict[str, np.ndarray]:
        if kind not in self._flow:
            self._flow[kind] = binio.read_flow(self.run_dir, kind, self.nt)
        return self._flow[kind]

    @property
    def has_flow(self) -> bool:
        return (self.run_dir / "node_flow.bin").is_file() and (self.run_dir / "link_flow.bin").is_file()

    @property
    def has_sediment(self) -> bool:
        return (self.run_dir / "node_sed.bin").is_file() and (self.run_dir / "link_sed.bin").is_file()

    # ---- nodo di chiusura
    @property
    def outlet_node_id(self) -> int:
        """Nodo di chiusura: quello dato, altrimenti l'unico senza link uscente; in mancanza,
        il nodo con la portata di picco maggiore (come read_sed.m)."""
        if self._outlet_id:
            return int(self._outlet_id)
        try:
            return self.network.outlet_node.id
        except DataError:
            pk = self.node_peak_Q()
            return int(self.network.nodes[int(np.argmax(pk))].id)

    # ---- portate
    def outlet_discharge(self) -> Tuple[np.ndarray, np.ndarray]:
        """(t in s, Q in m3/s) al nodo di chiusura."""
        return self.time_axis, np.asarray(self.node_series(self.outlet_node_id, "Q_sf")[1])

    def node_peak_Q(self) -> np.ndarray:
        """Portata di picco (m3/s) di ogni nodo, nell'ordine di node.bin."""
        return np.asarray(self._flow_of("node")["Q_sf"]).max(axis=1)

    def link_peak_Q(self) -> np.ndarray:
        """Portata di picco in uscita (m3/s) di ogni link, nell'ordine di link.bin."""
        return np.asarray(self._flow_of("link")["Q_out_sf"]).max(axis=1)

    def _series(self, kind: str, id_el: int, var: str) -> Tuple[np.ndarray, np.ndarray]:
        net = self.network
        idx = net.node_index(id_el) if kind == "node" else net.link_index(id_el)
        if var in (binio.FLOW_VARS_NODE if kind == "node" else binio.FLOW_VARS_LINK):
            y = np.asarray(self._flow_of(kind)[var][idx])
            return self.time_axis[:len(y)], y
        if var in ("Qs", "Qs_tot") or var.startswith("Qs_c"):
            qs = self.sediment_series(kind, id_el)
            if var.startswith("Qs_c"):
                return self.time_axis, qs[int(var[4:]) - 1]
            return self.time_axis, qs.sum(axis=0)
        if var in binio.RUNOFF_VARS:
            ro = binio.read_runoff(self.run_dir, kind, self.input.k_db)
            y = np.asarray(ro[var][idx])
            return np.arange(len(y)) * self.input.delta_t, y
        raise KeyError(f"Variabile sconosciuta: {var}")

    def link_series(self, id_link: int, var: str = "Q_out_sf") -> Tuple[np.ndarray, np.ndarray]:
        """Serie di un link: Q_hm_sf, Q_hm_gwf, Q_out_sf, qq_overland, Qs (totale, kg/s), Qs_c<i>,
        o una grandezza di ``link_runoff.bin``. Ritorna (t in s, valori)."""
        return self._series("link", id_link, var)

    def node_series(self, id_node: int, var: str = "Q_sf") -> Tuple[np.ndarray, np.ndarray]:
        """Come ``link_series`` per i nodi (Q_hm_sf, Q_hm_gwf, Q_sf, Qs...)."""
        return self._series("node", id_node, var)

    # ---- sedimento
    def _sed_of(self, kind: str) -> np.ndarray:
        if not self.has_sediment:
            raise DataError("Risultati di sedimento assenti: lanciare sf_sed (node_sed.bin / link_sed.bin).")
        if kind not in self._sed:
            self._sed[kind] = binio.read_sed(self.run_dir, kind, self.nt)
        return self._sed[kind]

    @property
    def n_classes(self) -> int:
        return int(self._sed_of("node").shape[1]) if self.has_sediment else 0

    @property
    def class_names(self) -> List[str]:
        nc = self.n_classes
        return list(CLASS_NAMES_3) if nc == 3 else [f"classe {i + 1}" for i in range(nc)]

    def sediment_series(self, kind: str, id_el: int) -> np.ndarray:
        """Portata solida (kg/s) per classe, array (nc, nt+1), di un nodo o link."""
        net = self.network
        idx = net.node_index(id_el) if kind == "node" else net.link_index(id_el)
        return np.asarray(self._sed_of(kind)[idx])

    def sediment_by_class(self, kind: str, id_el: int) -> Dict[str, np.ndarray]:
        """Serie per classe (fini, sabbia, ghiaia) in kg/s."""
        s = self.sediment_series(kind, id_el)
        return dict(zip(self.class_names, s))

    def cumulative_export(self, node_id: Optional[int] = None) -> Tuple[np.ndarray, np.ndarray]:
        """Cumulato esportato (t) per classe al nodo (default chiusura), array (nc, nt+1):
        ``cumsum(Qs)*delta_tt/1000``, come ``read_sed.m``."""
        qs = self.sediment_series("node", node_id or self.outlet_node_id)
        return self.time_axis, np.cumsum(qs, axis=1) * self.delta_tt / 1000.0

    def sediment_params(self) -> Dict[str, object]:
        """Parametri di ``input_sed.dat`` (vuoto se il file manca)."""
        if self._sed_par is None:
            f = self.run_dir / "input_sed.dat"
            self._sed_par = read_input_sed(f) if f.is_file() else {}
        return self._sed_par

    def _csv(self, name: str) -> Optional[Table]:
        f = self.run_dir / name
        return _read_csv_table(f) if f.is_file() else None

    def _bed_arrays(self, tab: Table) -> Tuple[np.ndarray, np.ndarray]:
        ini = np.column_stack([tab[c] for c in tab.columns if c.startswith("bed_ini")])
        end = np.column_stack([tab[c] for c in tab.columns if c.startswith("bed_end")])
        return ini, end

    def sediment_summary_tables(self) -> Tuple[Table, Table]:
        """Tabelle di riepilogo (link, nodi): le colonne dei CSV di sf_sed piu' derivate.

        Link: id_link, area_m2, V_sf_m3, Y_musle_t, bed_ini_t_c*, bed_end_t_c*, bed_ini_t, bed_end_t,
        dbed_t (>0 deposito, <0 erosione), dh_m (variazione di quota del letto), Q_peak_m3s,
        Qs_peak_kgs, export_t_c* e export_t (sedimento uscito dal link nell'evento).
        Nodi: id_node, area_m2, V_sf_m3, Y_musle_t, Q_peak_m3s, Qs_peak_kgs, export_t.
        """
        lk = self._csv("sed_link_summary.csv")
        nd = self._csv("sed_node_summary.csv")
        if lk is None or nd is None:
            raise DataError("sed_link_summary.csv / sed_node_summary.csv non trovati: lanciare sf_sed.")
        net = self.network
        out = []
        for tab, kind, idcol in ((lk, "link", "id_link"), (nd, "node", "id_node")):
            cols: Dict[str, np.ndarray] = {}
            for c in tab.columns:
                cols[c] = tab[c].astype(np.int64) if c == idcol else tab[c]
            ids = cols[idcol]
            idx = np.array([net.link_index(int(i)) if kind == "link" else net.node_index(int(i)) for i in ids])
            if kind == "link":
                ini, end = self._bed_arrays(tab)
                for k in range(ini.shape[1]):
                    cols[f"bed_ini_t_c{k + 1}"] = ini[:, k] / 1000.0
                    cols[f"bed_end_t_c{k + 1}"] = end[:, k] / 1000.0
                i_t, e_t = ini.sum(1) / 1000.0, end.sum(1) / 1000.0
                for c in [c for c in list(cols) if c.startswith(("bed_ini_kg", "bed_end_kg"))]:
                    del cols[c]
                cols["bed_ini_t"], cols["bed_end_t"], cols["dbed_t"] = i_t, e_t, e_t - i_t
                hb0 = self.sediment_params().get("hb0")
                with np.errstate(divide="ignore", invalid="ignore"):
                    cols["dh_m"] = (float(hb0) * (e_t - i_t) / i_t) if hb0 is not None else np.full(len(ids), np.nan)
                cols["Q_peak_m3s"] = self.link_peak_Q()[idx]
            else:
                cols["Q_peak_m3s"] = self.node_peak_Q()[idx]
            if self.has_sediment:
                s = np.asarray(self._sed_of(kind))[idx]          # (n, nc, nt+1)
                cols["Qs_peak_kgs"] = s.sum(axis=1).max(axis=1)
                ex = s.sum(axis=2) * self.delta_tt / 1000.0        # (n, nc), t
                if kind == "link":
                    for k in range(ex.shape[1]):
                        cols[f"export_t_c{k + 1}"] = ex[:, k]
                cols["export_t"] = ex.sum(axis=1)
            out.append(Table(cols))
        return out[0], out[1]

    def net_bed_change_per_link(self) -> Table:
        """Variazione netta del letto per link: id_link, dbed_t (>0 deposito), dbed_t_c*, dh_m.

        ``dh_m = hb0 * (M_fin - M_ini) / M_ini``: spessore equivalente uniforme sul link
        (la massa iniziale e' rho_s (1-poros) hb0 W L, quindi larghezza e lunghezza si semplificano).
        """
        lk = self._csv("sed_link_summary.csv")
        if lk is None:
            raise DataError("sed_link_summary.csv non trovato: lanciare sf_sed.")
        ini, end = self._bed_arrays(lk)
        cols: Dict[str, np.ndarray] = {"id_link": lk["id_link"].astype(np.int64)}
        d = (end - ini) / 1000.0
        cols["dbed_t"] = d.sum(axis=1)
        for k in range(d.shape[1]):
            cols[f"dbed_t_c{k + 1}"] = d[:, k]
        hb0 = self.sediment_params().get("hb0")
        with np.errstate(divide="ignore", invalid="ignore"):
            cols["dh_m"] = (float(hb0) * (end.sum(1) - ini.sum(1)) / ini.sum(1)) if hb0 is not None \
                else np.full(len(d), np.nan)
        return Table(cols)

    def sediment_balance(self) -> Dict[str, float]:
        """Bilancio del sedimento (t): apporto dai versanti (MUSLE), letto iniziale, esportato alla
        chiusura, letto finale e quota ancora in transito a fine evento (residuo)."""
        lk, nd = self.sediment_summary_tables()
        hill = float(lk["Y_musle_t"].sum() + nd["Y_musle_t"].sum())
        bed0, bed1 = float(lk["bed_ini_t"].sum()), float(lk["bed_end_t"].sum())
        exp = float(self.cumulative_export()[1][:, -1].sum())
        return dict(hillslope_input_t=hill, bed_initial_t=bed0, exported_t=exp, bed_final_t=bed1,
                    in_transit_t=hill + bed0 - exp - bed1)

    # ---- profilo longitudinale
    def main_stem_profile(self, outlet_node_id: Optional[int] = None) -> Profile:
        """Profilo longitudinale dell'asta principale (da monte a valle): quota del fondo, quota a
        fine evento (variazione netta del letto) e pendenza per tratto (link)."""
        net = self.network_with_geometry()
        chain = net.main_stem(outlet_node_id or self.outlet_node_id)
        if not chain:
            raise DataError("Asta principale vuota")
        bed = None
        if self.has_sediment and (self.run_dir / "sed_link_summary.csv").is_file():
            t = self.net_bed_change_per_link()
            bed = dict(zip(t["id_link"].tolist(), t["dh_m"].tolist()))
        qpk = self.link_peak_Q()
        qs = None
        if self.has_sediment:
            qs = np.asarray(self._sed_of("link")).sum(axis=1).max(axis=1)
        ch, zz, zend, lid = [], [], [], []
        rows: Dict[str, list] = {k: [] for k in (
            "id_link", "x_up_m", "x_down_m", "length_m", "z_up_m", "z_down_m", "slope_file", "slope_calc",
            "area_km2", "dh_m", "Q_peak_m3s", "Qs_peak_kgs")}
        x0 = 0.0
        for lk in chain:
            if lk.z is not None and lk.x is not None and len(lk.z) > 1:
                seg = np.hypot(np.diff(lk.x), np.diff(lk.y))
                s = np.concatenate([[0.0], np.cumsum(seg)])
                s = s / s[-1] * lk.length if s[-1] > 0 else np.linspace(0, lk.length, len(s))
                z = np.asarray(lk.z, dtype=float)
            else:  # senza talweg: quota del nodo di monte e pendenza del link
                s = np.array([0.0, lk.length])
                z0 = net.node(lk.id_start).z
                z = np.array([z0, z0 - lk.slope * lk.length])
            dh = (bed or {}).get(lk.id, 0.0)
            dh = 0.0 if not np.isfinite(dh) else dh
            ch.append(x0 + s)
            zz.append(z)
            zend.append(z + dh)
            lid.append(np.full(len(s), lk.id))
            r = rows
            r["id_link"].append(lk.id)
            r["x_up_m"].append(x0)
            r["x_down_m"].append(x0 + lk.length)
            r["length_m"].append(lk.length)
            r["z_up_m"].append(z[0])
            r["z_down_m"].append(z[-1])
            r["slope_file"].append(lk.slope)
            r["slope_calc"].append((z[0] - z[-1]) / lk.length if lk.length > 0 else np.nan)
            r["area_km2"].append(lk.drained_area_m2 / 1e6)
            r["dh_m"].append(dh)
            r["Q_peak_m3s"].append(qpk[lk.index])
            r["Qs_peak_kgs"].append(qs[lk.index] if qs is not None else np.nan)
            x0 += lk.length
        return Profile(np.array(rows["id_link"]), np.concatenate(ch), np.concatenate(zz),
                       np.concatenate(zend), np.concatenate(lid),
                       Table({k: np.array(v) for k, v in rows.items()}))

    # ---- esportazione
    def outlet_table(self) -> Table:
        """Serie alla chiusura: t_h, Q, Qs per classe (kg/s), Qs totale, cumulato per classe (t)."""
        t, q = self.outlet_discharge()
        cols: Dict[str, np.ndarray] = {"t_h": t / 3600.0, "Q_m3s": q}
        if self.has_sediment:
            qs = self.sediment_series("node", self.outlet_node_id)
            _, cum = self.cumulative_export()
            names = [f"c{i + 1}" for i in range(qs.shape[0])]
            for n, s in zip(names, qs):
                cols[f"Qs_{n}_kgs"] = s
            cols["Qs_tot_kgs"] = qs.sum(axis=0)
            for n, c in zip(names, cum):
                cols[f"cum_{n}_t"] = c
            cols["cum_tot_t"] = cum.sum(axis=0)
        return Table(cols)

    def series_table(self, kind: str, ids: Sequence[int], var: str) -> Table:
        """Serie di ``var`` per piu' elementi, una colonna per id (``kind`` 'node' o 'link')."""
        t = None
        cols: Dict[str, np.ndarray] = {}
        for i in ids:
            tt, y = self._series(kind, int(i), var)
            if t is None:
                t = tt
                cols["t_h"] = tt / 3600.0
            cols[f"{kind}{int(i)}_{var}"] = y
        return Table(cols)

    def export_csv(self, path: Path | str, what: str = "outlet", ids: Optional[Sequence[int]] = None,
                   var: Optional[str] = None) -> Path:
        """Esporta in CSV.

        ``what``: 'outlet' (serie alla chiusura), 'link_summary', 'node_summary' (riepiloghi del
        sedimento), 'bed_change', 'profile' (asta principale), 'link_series' / 'node_series'
        (richiedono ``ids`` e ``var``), 'peaks' (portata di picco per link).
        """
        path = Path(path)
        if what == "outlet":
            tab = self.outlet_table()
        elif what == "link_summary":
            tab = self.sediment_summary_tables()[0]
        elif what == "node_summary":
            tab = self.sediment_summary_tables()[1]
        elif what == "bed_change":
            tab = self.net_bed_change_per_link()
        elif what == "profile":
            tab = self.main_stem_profile().table
        elif what in ("link_series", "node_series"):
            if not ids or not var:
                raise ValueError("Servono 'ids' e 'var'")
            tab = self.series_table(what.split("_")[0], ids, var)
        elif what == "peaks":
            net = self.network
            tab = Table({"id_link": net.link_ids, "Q_peak_m3s": self.link_peak_Q()})
        else:
            raise ValueError(f"Esportazione sconosciuta: {what}")
        return tab.to_csv(path)
