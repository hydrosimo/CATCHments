"""Reticolo di nodi e link (topologia e geometria) di una cartella di run."""
from __future__ import annotations

import logging
from dataclasses import dataclass, field
from pathlib import Path
from typing import Dict, List, Optional, Sequence, Tuple

import numpy as np

from . import binio
from .binio import DataError, InputDHM

log = logging.getLogger(__name__)

__all__ = ["Node", "Link", "Network"]


@dataclass
class Node:
    id: int
    index: int                 # posizione nei file binari
    id_twpt: int
    lk_in: List[int]           # id dei link entranti
    lk_out: int                # id del link uscente (0 per il nodo di chiusura)
    z: float                   # quota (m); attenzione: nel nodo di chiusura puo' non essere significativa
    area_m2: float             # area dei versanti propri del nodo (non cumulata)
    drained_area_m2: float = 0.0   # area drenata totale a monte (cumulata), calcolata dalla topologia


@dataclass
class Link:
    id: int
    index: int
    id_start: int              # id nodo di monte
    id_end: int                # id nodo di valle
    length: float              # m
    slope: float               # -
    area_m2: float             # area dei versanti propri del link (non cumulata)
    id_pt: np.ndarray          # indici (1-based) in thalweg_pnt.bin
    drained_area_m2: float = 0.0   # area drenata alla fine del link (cumulata)
    x: Optional[np.ndarray] = None
    y: Optional[np.ndarray] = None
    z: Optional[np.ndarray] = None   # quota del fondo dei punti del talweg (m)

    @property
    def xy(self) -> Optional[np.ndarray]:
        return None if self.x is None else np.column_stack([self.x, self.y])


class Network:
    """Reticolo letto da ``node.bin``, ``link.bin`` e dai punti del talweg.

    Attributi: ``nodes``, ``links`` (liste nell'ordine dei file binari, che e' anche l'ordine degli
    array dei risultati), ``input`` (InputDHM). ``node(id)`` / ``link(id)`` cercano per id.
    """

    def __init__(self, nodes: List[Node], links: List[Link], inp: Optional[InputDHM] = None,
                 run_dir: Optional[Path] = None):
        self.nodes = nodes
        self.links = links
        self.input = inp
        self.run_dir = run_dir
        self._node_idx = {n.id: n.index for n in nodes}
        self._link_idx = {l.id: l.index for l in links}
        self.has_z = any(l.z is not None for l in links)
        self._accumulate_areas()

    def _accumulate_areas(self) -> None:
        """Area drenata cumulata di nodi e link (le aree nei file sono quelle dei versanti propri)."""
        done: Dict[int, float] = {}

        def node_area(nid: int) -> float:
            if nid in done:
                return done[nid]
            n = self.nodes[self._node_idx[nid]]
            tot = n.area_m2
            for lid in n.lk_in:
                l = self.links[self._link_idx[lid]]
                if l.drained_area_m2 == 0.0:
                    l.drained_area_m2 = l.area_m2 + node_area(l.id_start)
                tot += l.drained_area_m2
            n.drained_area_m2 = done[nid] = tot
            return tot

        for n in self.nodes:
            node_area(n.id)
        for l in self.links:
            if l.drained_area_m2 == 0.0:
                l.drained_area_m2 = l.area_m2 + node_area(l.id_start)

    # ---- costruzione
    @classmethod
    def load(cls, run_dir: Path | str, inp: Optional[InputDHM] = None, geometry: bool = True,
             use_shapefile: bool = True) -> "Network":
        """Legge la rete dalla cartella di run.

        ``geometry=False`` salta i punti del talweg (thalweg_pnt.bin pesa centinaia di MB).
        Le coordinate vengono da ``thalweg_pnt.bin`` (con le quote); se c'e' ``link.shp`` e
        ``use_shapefile`` le coordinate planimetriche sono quelle dello shapefile.
        """
        run_dir = Path(run_dir)
        if inp is None:
            f = run_dir / "input_dhm.dat"
            inp = binio.read_input_dhm(f) if f.is_file() else None
        nb = binio.read_node_bin(run_dir / "node.bin")
        lb = binio.read_link_bin(run_dir / "link.bin")
        cell = (inp.delta_x * inp.delta_y) if inp else 1.0
        nodes = []
        for k in range(len(nb["id_node"])):
            A = nb["A"][k]
            nodes.append(Node(int(nb["id_node"][k]), k, int(nb["id_twpt"][k]),
                              [int(v) for v in nb["id_lkin"][k]], int(nb["id_lkout"][k]),
                              float(nb["Z"][k]), float(A[-1]) * cell if A.size else 0.0))
        links = []
        for k in range(len(lb["id_link"])):
            A = lb["A"][k]
            links.append(Link(int(lb["id_link"][k]), k, int(lb["id_start"][k]), int(lb["id_end"][k]),
                              float(lb["length"][k]), float(lb["slope"][k]),
                              float(A[-1]) * cell if A.size else 0.0, lb["id_pt"][k]))
        net = cls(nodes, links, inp, run_dir)
        if geometry:
            net._load_geometry(use_shapefile)
        return net

    def _load_geometry(self, use_shapefile: bool) -> None:
        run_dir = self.run_dir
        inp = self.input
        tw = run_dir / "thalweg_pnt.bin"
        if inp is not None and tw.is_file():
            all_ids = np.concatenate([l.id_pt for l in self.links])
            th = binio.read_thalweg_bin(tw, all_ids)
            x = inp.xll + th["j"] * inp.delta_x - inp.delta_x / 2
            y = inp.yll + (inp.n_rows - th["i"]) * inp.delta_y + inp.delta_y / 2
            c = 0
            for l in self.links:
                k = len(l.id_pt)
                l.x, l.y, l.z = x[c:c + k], y[c:c + k], th["z"][c:c + k]
                c += k
        else:
            log.info("thalweg_pnt.bin assente: geometria dei link non disponibile da LANDMARK")
        shp = run_dir / "link.shp"
        if use_shapefile and shp.is_file():
            try:
                self._geometry_from_shapefile(shp)
            except Exception as exc:  # shapefile illeggibile: si resta con il talweg
                log.warning("link.shp non letto (%s)", exc)

    def _geometry_from_shapefile(self, shp: Path) -> None:
        import shapefile  # pyshp
        sf = shapefile.Reader(str(shp))
        names = [f[0] for f in sf.fields[1:]]
        if "id_link" not in names:
            return
        col = names.index("id_link")
        for rec, shape in zip(sf.records(), sf.shapes()):
            idx = self._link_idx.get(int(rec[col]))
            if idx is None or not shape.points:
                continue
            l = self.links[idx]
            pts = np.asarray(shape.points, dtype=float)
            if l.z is not None and len(l.z) != len(pts):
                # numero di punti diverso: le quote si reinterpolano sulla lunghezza
                s_old = np.linspace(0, 1, len(l.z))
                s_new = np.linspace(0, 1, len(pts))
                l.z = np.interp(s_new, s_old, l.z)
            l.x, l.y = pts[:, 0], pts[:, 1]

    # ---- accesso
    def node(self, id_node: int) -> Node:
        return self.nodes[self._node_idx[id_node]]

    def link(self, id_link: int) -> Link:
        return self.links[self._link_idx[id_link]]

    def node_index(self, id_node: int) -> int:
        return self._node_idx[id_node]

    def link_index(self, id_link: int) -> int:
        return self._link_idx[id_link]

    @property
    def node_ids(self) -> np.ndarray:
        return np.array([n.id for n in self.nodes], dtype=np.int64)

    @property
    def link_ids(self) -> np.ndarray:
        return np.array([l.id for l in self.links], dtype=np.int64)

    @property
    def link_lengths(self) -> np.ndarray:
        return np.array([l.length for l in self.links])

    @property
    def link_slopes(self) -> np.ndarray:
        return np.array([l.slope for l in self.links])

    @property
    def link_areas(self) -> np.ndarray:
        return np.array([l.area_m2 for l in self.links])

    @property
    def outlet_node(self) -> Node:
        """Nodo di chiusura: l'unico senza link uscente."""
        out = [n for n in self.nodes if n.lk_out <= 0]
        if not out:
            raise DataError("Nessun nodo di chiusura (link uscente nullo) in node.bin")
        return out[0] if len(out) == 1 else max(out, key=lambda n: n.drained_area_m2)

    # ---- geometria per la mappa
    def link_geometry_arrays(self) -> List[np.ndarray]:
        """Lista di array (n,2) (x, y) in coordinate di griglia, uno per link (ordine dei file)."""
        if not any(l.x is not None for l in self.links):
            raise DataError("Geometria dei link non disponibile (manca thalweg_pnt.bin o link.shp)")
        return [l.xy if l.x is not None else np.empty((0, 2)) for l in self.links]

    def link_geometry_wkt(self) -> List[str]:
        """WKT ``LINESTRING`` per ogni link."""
        out = []
        for a in self.link_geometry_arrays():
            out.append("LINESTRING (" + ", ".join(f"{x:.3f} {y:.3f}" for x, y in a) + ")" if len(a)
                       else "LINESTRING EMPTY")
        return out

    def node_xy(self) -> np.ndarray:
        """Coordinate (n_nodi, 2): primo punto del link uscente; per il nodo di chiusura l'ultimo
        punto del link entrante di area maggiore."""
        if not any(l.x is not None for l in self.links):
            raise DataError("Geometria dei link non disponibile")
        xy = np.full((len(self.nodes), 2), np.nan)
        for l in self.links:
            if l.x is None:
                continue
            xy[self._node_idx[l.id_start]] = (l.x[0], l.y[0])
            e = self._node_idx[l.id_end]
            if np.isnan(xy[e, 0]):
                xy[e] = (l.x[-1], l.y[-1])
        return xy

    def bounds(self) -> Tuple[float, float, float, float]:
        arr = [a for a in self.link_geometry_arrays() if len(a)]
        allp = np.vstack(arr)
        return (float(allp[:, 0].min()), float(allp[:, 1].min()),
                float(allp[:, 0].max()), float(allp[:, 1].max()))

    # ---- topologia
    def main_stem(self, outlet_node_id: Optional[int] = None) -> List[Link]:
        """Asta principale, da monte a valle: dal nodo di chiusura risale sempre il link entrante
        con area drenata maggiore fino alla sorgente."""
        node = self.node(outlet_node_id) if outlet_node_id else self.outlet_node
        chain: List[Link] = []
        while node.lk_in:
            lk = max((self.link(i) for i in node.lk_in), key=lambda l: l.drained_area_m2)
            chain.append(lk)
            node = self.node(lk.id_start)
        chain.reverse()
        return chain

    def upstream_links(self, node_id: int) -> List[int]:
        """Id di tutti i link a monte di un nodo."""
        out: List[int] = []
        stack = [node_id]
        while stack:
            n = self.node(stack.pop())
            for i in n.lk_in:
                out.append(i)
                stack.append(self.link(i).id_start)
        return out
