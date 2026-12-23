"""Risultati: idrogrammi, sedimentogrammi, bilancio, profilo, tabelle, confronto di scenari, mappa dei risultati."""
from __future__ import annotations

import logging
import shutil
from pathlib import Path

import numpy as np
from PySide6 import QtCore, QtGui, QtWidgets
from PySide6.QtCore import Qt, Signal

from ..data import RunResults, Table
from ..gis import NetworkLayer
from .plots import PlotCanvas, draw_balance, draw_hydro_sed, draw_profile

log = logging.getLogger(__name__)

__all__ = ["ResultsPage", "MapResultsBar", "MAP_VARS", "make_result_layer", "save_scenario", "HIDDEN_COLUMNS"]

# `dh_m` (variazione di quota del letto) e' un'ipotesi che non fa parte del modello: non va mai mostrato.
HIDDEN_COLUMNS = ("dh_m", "dbed_t_c1", "dbed_t_c2", "dbed_t_c3")

HEADERS = {
    "id_link": "Tratto", "id_node": "Nodo", "area_m2": "Area propria (m²)", "V_sf_m3": "Volume di deflusso (m³)",
    "Y_musle_t": "Sedimento prodotto (t)", "bed_ini_t": "Letto iniziale (t)", "bed_end_t": "Letto finale (t)",
    "dbed_t": "Bilancio del letto (t)", "Q_peak_m3s": "Portata massima (m³/s)", "Qs_peak_kgs": "Sedimento max (kg/s)",
    "export_t": "Sedimento transitato (t)", "length_m": "Lunghezza (m)", "slope": "Pendenza", "erosion_t": "Erosione (t)",
    "deposit_t": "Deposito (t)", "export_t_c1": "Transitato: fini (t)", "export_t_c2": "Transitato: sabbia (t)",
    "export_t_c3": "Transitato: ghiaia (t)",
}

MAP_VARS = [
    ("peak", "Portata massima (m³/s)"),
    ("qt", "Animazione della piena (m³/s)"),
    ("prod", "Sedimento prodotto dai versanti (t)"),
    ("transit", "Sedimento che transita (t)"),
    ("erosion", "Erosione dell'alveo (t)"),
    ("deposit", "Deposito nell'alveo (t)"),
    ("net", "Erosione e deposito: bilancio (t)"),
]
# titoli brevi per la barra colori della mappa
MAP_SHORT = {"peak": "Portata massima\n(m³/s)", "qt": "Portata\n(m³/s)", "prod": "Sedimento\nprodotto (t)",
             "transit": "Sedimento\ntransitato (t)", "erosion": "Erosione\n(t)", "deposit": "Deposito\n(t)",
             "net": "Bilancio letto (t)\n+ deposito, - erosione"}
SED_VARS = {"prod", "transit", "erosion", "deposit", "net"}


def _drop(t: Table, names=HIDDEN_COLUMNS) -> Table:
    return Table({c: t[c] for c in t.columns if c not in names})


def save_scenario(project, name: str) -> Path:
    """Copia i risultati del run corrente in `results/<name>` (cartella leggibile da RunResults)."""
    dst = project.results_dir / name
    if dst.exists():
        raise FileExistsError(f"Lo scenario '{name}' esiste gia' in {project.results_dir}.")
    dst.mkdir(parents=True)
    for p in project.run_dir.iterdir():
        if p.is_file() and (p.suffix.lower() in (".bin", ".csv") or p.name in ("input_dhm.dat", "input_sed.dat")):
            shutil.copy2(p, dst / p.name)
    return dst


def make_result_layer(res: RunResults, var: str):
    """NetworkLayer colorato per la variabile `var` (vedi MAP_VARS) e lista di etichette temporali (o None)."""
    net = res.network_with_geometry()
    lines = net.link_geometry_arrays()
    ids = net.link_ids
    title = dict(MAP_VARS)[var]
    kw = dict(ids=ids, name=title, label=MAP_SHORT.get(var, title), wmin=1.6, wmax=7.0)
    if var == "peak":
        return NetworkLayer(lines, res.link_peak_Q(), ramp="idro", **kw), None
    if var == "qt":
        q = np.asarray(res._flow_of("link")["Q_out_sf"], float).T   # (T, L)
        labels = [f"t = {t / 3600:.1f} h" for t in res.time_axis[:q.shape[0]]]
        lay = NetworkLayer(lines, q, ramp="idro", vmin=0.0, **kw)
        return lay, labels
    if not res.has_sediment:
        raise ValueError("Il sedimento non e' ancora stato calcolato: usare il passo 3 (Sedimento).")
    lk, _ = res.sediment_summary_tables()
    pos = {int(i): k for k, i in enumerate(lk["id_link"])}
    order = np.array([pos[int(i)] for i in ids])
    d = np.asarray(lk["dbed_t"], float)[order]
    if var == "prod":
        return NetworkLayer(lines, np.asarray(lk["Y_musle_t"], float)[order], ramp="caldo", **kw), None
    if var == "transit":
        return NetworkLayer(lines, np.asarray(lk["export_t"], float)[order], ramp="plasma", **kw), None
    if var == "erosion":
        return NetworkLayer(lines, np.maximum(-d, 0), ramp="caldo", **kw), None
    if var == "deposit":
        return NetworkLayer(lines, np.maximum(d, 0), ramp="viridis", **kw), None
    m = float(np.nanmax(np.abs(d))) or 1.0
    return NetworkLayer(lines, d, ramp="blu-rosso", vmin=-m, vmax=m, **kw), None


class MapResultsBar(QtWidgets.QWidget):
    """Barra sopra la mappa: sceglie la grandezza da colorare sul reticolo."""

    variable_changed = Signal(str)

    def __init__(self, parent=None):
        super().__init__(parent)
        lay = QtWidgets.QHBoxLayout(self)
        lay.setContentsMargins(0, 0, 0, 0)
        self.combo = QtWidgets.QComboBox()
        self.combo.addItem("Solo il reticolo", "")
        for k, lab in MAP_VARS:
            self.combo.addItem(lab, k)
        self.combo.setMinimumWidth(270)
        self.combo.setToolTip("Cosa mostrare colorato sulla mappa")
        lay.addWidget(self.combo)
        lay.addStretch(1)
        self.combo.currentIndexChanged.connect(lambda i: self.variable_changed.emit(self.combo.itemData(i) or ""))

    def set_variable(self, key: str) -> None:
        i = self.combo.findData(key)
        self.combo.setCurrentIndex(max(i, 0))


class _TableModel(QtCore.QAbstractTableModel):
    def __init__(self, table: Table, parent=None):
        super().__init__(parent)
        self.t = table
        self.cols = table.columns
        self.data_cols = [np.asarray(table[c]) for c in self.cols]

    def rowCount(self, parent=QtCore.QModelIndex()):
        return len(self.t)

    def columnCount(self, parent=QtCore.QModelIndex()):
        return len(self.cols)

    def headerData(self, s, o, role=Qt.DisplayRole):
        if role == Qt.DisplayRole and o == Qt.Horizontal:
            return HEADERS.get(self.cols[s], self.cols[s])
        return None

    def data(self, idx, role=Qt.DisplayRole):
        v = self.data_cols[idx.column()][idx.row()]
        if role == Qt.EditRole:
            return float(v) if np.issubdtype(type(v), np.number) else str(v)
        if role == Qt.DisplayRole:
            if isinstance(v, (np.integer, int)):
                return str(int(v))
            if isinstance(v, (np.floating, float)):
                return f"{v:.4g}" if abs(v) < 1e5 else f"{v:.0f}"
            return str(v)
        if role == Qt.TextAlignmentRole:
            return int(Qt.AlignRight | Qt.AlignVCenter)
        return None


class _SortedTable(QtWidgets.QTableView):
    row_activated = Signal(int)

    def __init__(self, id_col: str, parent=None):
        super().__init__(parent)
        self.id_col = id_col
        self.table: Table | None = None
        self.proxy = QtCore.QSortFilterProxyModel(self)
        self.proxy.setSortRole(Qt.EditRole)
        self.setModel(self.proxy)
        self.setSortingEnabled(True)
        self.setAlternatingRowColors(True)
        self.setSelectionBehavior(QtWidgets.QAbstractItemView.SelectRows)
        self.horizontalHeader().setSectionResizeMode(QtWidgets.QHeaderView.ResizeToContents)
        self.doubleClicked.connect(self._dbl)

    def set_table(self, t: Table | None) -> None:
        self.table = t
        self.proxy.setSourceModel(_TableModel(t) if t is not None else None)

    def _dbl(self, idx):
        if self.table is None:
            return
        src = self.proxy.mapToSource(idx)
        self.row_activated.emit(int(self.table[self.id_col][src.row()]))

    def select_id(self, i: int) -> None:
        if self.table is None:
            return
        hit = np.where(np.asarray(self.table[self.id_col]) == i)[0]
        if len(hit):
            p = self.proxy.mapFromSource(self.proxy.sourceModel().index(int(hit[0]), 0))
            self.selectRow(p.row())
            self.scrollTo(p)


class ResultsPage(QtWidgets.QWidget):
    """Schede dei risultati. `element_selected(kind, id)` quando l'utente sceglie un link/nodo."""

    element_selected = Signal(str, int)
    message = Signal(str, str)

    def __init__(self, parent=None):
        super().__init__(parent)
        self.res: RunResults | None = None
        self.label = "Run corrente"
        self.compare: list[tuple[str, RunResults]] = []
        self.sel: tuple[str, int] = ("node", 0)
        self.project = None
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(0, 0, 0, 0)
        lay.setSpacing(10)
        bar = QtWidgets.QHBoxLayout()
        bar.setSpacing(8)
        self.kind = QtWidgets.QComboBox()
        self.kind.addItem("Tratto", "link")
        self.kind.addItem("Nodo", "node")
        self.idc = QtWidgets.QComboBox()
        self.idc.setEditable(True)
        self.idc.setMinimumWidth(100)
        self.btn_outlet = QtWidgets.QPushButton("Vai alla chiusura")
        self.btn_outlet.setProperty("kind", "link")
        # azioni secondarie raccolte in un solo menu "Altro"
        self.btn_cmp = QtGui.QAction("Confronta con un altro scenario...", self)
        self.btn_cmp_clear = QtGui.QAction("Togli il confronto", self)
        self.btn_save_scn = QtGui.QAction("Salva questo risultato come scenario...", self)
        self.btn_png = QtGui.QAction("Salva il grafico come immagine (PNG)...", self)
        self.btn_csv = QtGui.QAction("Salva la tabella (CSV, apribile con Excel)...", self)
        self.more = QtWidgets.QToolButton()
        self.more.setText("Altro")
        self.more.setProperty("kind", "menu")
        self.more.setPopupMode(QtWidgets.QToolButton.InstantPopup)
        self.more.setCursor(Qt.PointingHandCursor)
        m = QtWidgets.QMenu(self.more)
        for a in (self.btn_png, self.btn_csv):
            m.addAction(a)
        m.addSeparator()
        for a in (self.btn_cmp, self.btn_cmp_clear, self.btn_save_scn):
            m.addAction(a)
        self.more.setMenu(m)
        lb = QtWidgets.QLabel("Elemento")
        lb.setProperty("role", "muted")
        for w in (lb, self.kind, self.idc, self.btn_outlet):
            bar.addWidget(w)
        bar.addStretch(1)
        bar.addWidget(self.more)
        lay.addLayout(bar)
        self.info = QtWidgets.QLabel("Nessun risultato: calcola l'idrologia (passo 2).")
        self.info.setProperty("role", "muted")
        self.info.setWordWrap(True)
        lay.addWidget(self.info)
        self.tabs = QtWidgets.QTabWidget()
        self.tabs.setStyleSheet("QTabWidget::pane { border: 0; border-top: 1px solid #dbe3ec; border-radius: 0;"
                                " background: transparent; }")
        lay.addWidget(self.tabs, 1)
        self.p_hydro = PlotCanvas()
        self.p_bal = PlotCanvas()
        self.p_prof = PlotCanvas()
        self.t_link = _SortedTable("id_link")
        self.t_node = _SortedTable("id_node")
        sub = QtWidgets.QTabWidget()
        sub.addTab(self.t_link, "Tratti")
        sub.addTab(self.t_node, "Nodi")
        self.sub = sub
        self.tabs.addTab(self.p_hydro, "Grafico")
        self.tabs.addTab(self.p_bal, "Bilancio")
        self.tabs.addTab(self.p_prof, "Profilo")
        self.tabs.addTab(sub, "Tabelle")
        self.kind.currentIndexChanged.connect(self._kind_changed)
        self.idc.activated.connect(lambda *_: self._id_changed())
        self.idc.lineEdit().editingFinished.connect(self._id_changed)
        self.btn_outlet.clicked.connect(self.select_outlet)
        self.btn_cmp.triggered.connect(self._choose_compare)
        self.btn_cmp_clear.triggered.connect(self.clear_compare)
        self.btn_save_scn.triggered.connect(self._save_scenario)
        self.btn_png.triggered.connect(self._export_png)
        self.btn_csv.triggered.connect(self._export_csv)
        self.t_link.row_activated.connect(lambda i: self.select_element("link", i))
        self.t_node.row_activated.connect(lambda i: self.select_element("node", i))
        self._busy = False
        self._enable()

    # ------------------------------------------------------------------ stato
    def _enable(self) -> None:
        on = self.res is not None
        for w in (self.kind, self.idc, self.btn_outlet, self.btn_cmp, self.btn_png, self.btn_csv, self.more):
            w.setEnabled(on)
        self.btn_cmp_clear.setEnabled(on and bool(self.compare))
        self.btn_save_scn.setEnabled(on and self.project is not None)

    def set_project(self, project) -> None:
        self.project = project
        self._enable()

    def set_results(self, res: RunResults | None, label: str = "Run corrente") -> None:
        self.res, self.label = res, label
        self.compare.clear()
        self._enable()
        if res is None:
            self.info.setText("Nessun risultato: calcola l'idrologia (passo 2).")
            for p in (self.p_hydro, self.p_bal, self.p_prof):
                p.fig.clear()
                p.redraw()
            self.t_link.set_table(None)
            self.t_node.set_table(None)
            return
        sed = "con sedimento" if res.has_sediment else "solo idrologia"
        self.info.setText("Il grafico mostra la chiusura del bacino. Fai clic su un tratto della mappa per cambiarlo.")
        self._fill_ids()
        self._fill_tables()
        self.select_outlet()
        self._draw_static()

    def _fill_ids(self) -> None:
        kind = self.kind.currentData()
        ids = self.res.network.link_ids if kind == "link" else self.res.network.node_ids
        self.idc.blockSignals(True)
        self.idc.clear()
        for i in ids:
            self.idc.addItem(str(int(i)), int(i))
        self.idc.blockSignals(False)

    def _kind_changed(self) -> None:
        if self.res is None or self._busy:
            return
        self._fill_ids()
        k = self.kind.currentData()
        first = self.idc.itemData(0)
        if k == "node":
            first = self.res.outlet_node_id
        self.select_element(k, int(first))

    def _id_changed(self) -> None:
        if self.res is None or self._busy:
            return
        try:
            i = int(self.idc.currentText())
        except ValueError:
            return
        k = self.kind.currentData()
        ids = self.res.network.link_ids if k == "link" else self.res.network.node_ids
        if i in set(int(x) for x in ids):
            self.select_element(k, i, emit=True)
        else:
            self.message.emit(f"{'Link' if k == 'link' else 'Nodo'} {i} inesistente.", "warning")

    def select_outlet(self) -> None:
        if self.res is not None:
            self.select_element("node", self.res.outlet_node_id)

    def select_element(self, kind: str, i: int, emit: bool = True) -> None:
        if self.res is None:
            return
        self._busy = True
        if self.kind.currentData() != kind:
            self.kind.setCurrentIndex(self.kind.findData(kind))
            self._fill_ids()
        j = self.idc.findData(int(i))
        if j >= 0:
            self.idc.setCurrentIndex(j)
        self._busy = False
        self.sel = (kind, int(i))
        self._draw_hydro()
        (self.t_link if kind == "link" else self.t_node).select_id(int(i))
        if emit:
            self.element_selected.emit(kind, int(i))

    # ------------------------------------------------------------------ grafici
    def _runs(self):
        return [(self.label, self.res)] + self.compare

    def _draw_hydro(self) -> None:
        if self.res is None:
            return
        try:
            draw_hydro_sed(self.p_hydro.fig, self._runs(), self.sel[0], self.sel[1])
        except Exception as exc:
            log.exception("grafico idrogramma")
            self.p_hydro.fig.clear()
            self.p_hydro.fig.text(0.5, 0.5, f"Impossibile disegnare il grafico:\n{exc}", ha="center", color="#c62828")
        self.p_hydro.redraw()

    def _draw_static(self) -> None:
        res = self.res
        try:
            if res.has_sediment:
                draw_balance(self.p_bal.fig, res.sediment_balance())
            else:
                self.p_bal.fig.clear()
                self.p_bal.fig.text(0.5, 0.5, "Il sedimento non e' ancora stato calcolato.\nVai al passo 3 (Sedimento).",
                                    ha="center", color="#66778a", fontsize=12)
        except Exception as exc:
            self.p_bal.fig.clear()
            self.p_bal.fig.text(0.5, 0.5, f"Bilancio non disponibile:\n{exc}", ha="center", color="#c62828")
        self.p_bal.redraw()
        try:
            draw_profile(self.p_prof.fig, res.main_stem_profile(), res)
        except Exception as exc:
            self.p_prof.fig.clear()
            self.p_prof.fig.text(0.5, 0.5, f"Profilo non disponibile:\n{exc}", ha="center", color="#c62828")
        self.p_prof.redraw()

    def _fill_tables(self) -> None:
        res = self.res
        net = res.network_with_geometry()
        qk = res.link_peak_Q()
        qn = res.node_peak_Q()
        if res.has_sediment and (res.run_dir / "sed_link_summary.csv").is_file():
            lk, nd = res.sediment_summary_tables()
            lk, nd = _drop(lk), _drop(nd)
            # erosione/deposito dalla variazione netta (t)
            d = np.asarray(lk["dbed_t"], float)
            cols = {c: lk[c] for c in lk.columns}
            cols["erosion_t"] = np.maximum(-d, 0)
            cols["deposit_t"] = np.maximum(d, 0)
            cols = {k: v for k, v in cols.items() if not k.startswith(("export_t_c", "bed_ini_t_c", "bed_end_t_c"))}
            self.t_link.set_table(Table(cols))
            self.t_node.set_table(nd)
        else:
            self.t_link.set_table(Table({"id_link": net.link_ids, "length_m": net.link_lengths,
                                         "slope": net.link_slopes, "area_m2": net.link_areas, "Q_peak_m3s": qk}))
            self.t_node.set_table(Table({"id_node": net.node_ids, "Q_peak_m3s": qn}))

    # ------------------------------------------------------------------ confronto
    def set_compare(self, res: RunResults, label: str) -> None:
        self.compare = [(label, res)]
        self._enable()
        self._draw_hydro()
        self.message.emit(f"Confronto attivo con '{label}'.", "info")

    def clear_compare(self) -> None:
        self.compare.clear()
        self._enable()
        self._draw_hydro()

    def _choose_compare(self) -> None:
        start = str(self.project.results_dir) if self.project else str(Path.home())
        scen = []
        if self.project and self.project.results_dir.is_dir():
            scen = [p for p in sorted(self.project.results_dir.iterdir()) if (p / "input_dhm.dat").is_file()]
        if scen:
            names = [p.name for p in scen] + ["Altra cartella di run..."]
            choice, ok = QtWidgets.QInputDialog.getItem(self, "Confronta con run", "Scenario salvato:", names, 0, False)
            if not ok:
                return
            folder = scen[names.index(choice)] if choice != names[-1] else None
        else:
            folder = None
        if folder is None:
            d = QtWidgets.QFileDialog.getExistingDirectory(self, "Cartella di run da confrontare (con input_dhm.dat)", start)
            if not d:
                return
            folder = Path(d)
        try:
            other = RunResults(folder)
            if not other.has_flow:
                raise ValueError("la cartella non contiene risultati di portata (node_flow.bin / link_flow.bin)")
            self.set_compare(other, folder.name)
        except Exception as exc:
            QtWidgets.QMessageBox.warning(self, "Confronto non possibile",
                                          f"Impossibile caricare i risultati da:\n{folder}\n\n{exc}\n\n"
                                          "Serve una cartella con input_dhm.dat e i file .bin dei risultati "
                                          "(ad esempio uno scenario salvato con 'Salva run come scenario').")

    def _save_scenario(self) -> None:
        if self.project is None:
            return
        name, ok = QtWidgets.QInputDialog.getText(self, "Salva scenario", "Nome dello scenario:", text="scenario_1")
        if not ok or not name.strip():
            return
        safe = "".join(c if c.isalnum() or c in "-_." else "_" for c in name.strip())
        try:
            dst = save_scenario(self.project, safe)
            self.message.emit(f"Scenario salvato in {dst}", "success")
        except Exception as exc:
            QtWidgets.QMessageBox.warning(self, "Salvataggio non riuscito", str(exc))

    # ------------------------------------------------------------------ esportazione
    def _current_table(self) -> Table | None:
        i = self.tabs.currentIndex()
        res = self.res
        if i == 0:
            from .plots import element_series
            t, q, qs = element_series(res, *self.sel)
            cols = {"t_h": t, "Q_m3s": q}
            if qs is not None:
                for n, s in zip(res.class_names, qs):
                    cols[f"Qs_{n}_kgs"] = s
                cols["Qs_tot_kgs"] = qs.sum(axis=0)
                cols["cum_tot_t"] = np.cumsum(qs.sum(axis=0)) * res.delta_tt / 1000
            return Table(cols)
        if i == 2:
            return _drop(res.main_stem_profile().table)
        if i == 3:
            return (self.t_link if self.sub.currentIndex() == 0 else self.t_node).table
        return None

    def _export_png(self) -> None:
        pc = [self.p_hydro, self.p_bal, self.p_prof][min(self.tabs.currentIndex(), 2)] \
            if self.tabs.currentIndex() < 3 else self.p_hydro
        f, _ = QtWidgets.QFileDialog.getSaveFileName(self, "Esporta grafico", "grafico.png", "PNG (*.png)")
        if f:
            pc.save_png(f)
            self.message.emit(f"Grafico salvato in {f}", "success")

    def _export_csv(self) -> None:
        t = self._current_table()
        if t is None:
            QtWidgets.QMessageBox.information(self, "Esporta CSV", "Questa scheda non ha dati tabellari da esportare.")
            return
        f, _ = QtWidgets.QFileDialog.getSaveFileName(self, "Esporta CSV", "risultati.csv", "CSV (*.csv)")
        if f:
            t.to_csv(f)
            self.message.emit(f"Tabella salvata in {f}", "success")
