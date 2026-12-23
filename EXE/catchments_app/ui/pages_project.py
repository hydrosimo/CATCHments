"""Progetto: procedura guidata "Nuovo progetto", progetti recenti, utilita' per i raster."""
from __future__ import annotations

import csv
import logging
import shutil
from pathlib import Path

import numpy as np
from PySide6 import QtCore, QtWidgets
from PySide6.QtCore import Qt

from .. import paths
from ..core import prepare, schemas
from ..core.project import Project, ProjectError
from ..data import geo
from ..gis import MapView, RasterLayer

log = logging.getLogger(__name__)

__all__ = ["NewProjectWizard", "raster_layer", "recent_projects", "add_recent", "ONLINE_NOTICE"]

ONLINE_NOTICE = ("Le stime automatiche scaricano dati da internet: SoilGrids (CC-BY 4.0), ESA WorldCover / Esri land "
                 "cover e ERA5-Land tramite Open-Meteo (solo uso NON commerciale). Abilitando l'opzione si dichiara "
                 "di avere letto e accettato queste licenze.")

_ORG, _APP = "CATCHments", "CATCHments GUI"


def _settings() -> QtCore.QSettings:
    return QtCore.QSettings(_ORG, _APP)


def recent_projects() -> list[str]:
    v = _settings().value("recent", [])
    if isinstance(v, str):
        v = [v]
    return [p for p in (v or []) if (Path(p) / "project.catchments.json").is_file()]


def add_recent(folder: Path | str) -> None:
    lst = [p for p in recent_projects() if Path(p) != Path(folder)]
    lst.insert(0, str(folder))
    _settings().setValue("recent", lst[:8])


def raster_layer(path: Path | str, max_pixels: int = 4_000_000, **kw) -> RasterLayer:
    """RasterLayer da GeoTIFF o ASC (con sottocampionamento per la visualizzazione)."""
    r = geo.read_raster(path, max_pixels=max_pixels)
    h, w = r.data.shape
    ext = (r.xmin, r.ymax - h * r.dy, r.xmin + w * r.dx, r.ymax)
    kw.setdefault("name", Path(path).stem)
    return RasterLayer(r.data, ext, **kw)


_GUESS = {"p": ("prec", "rain", "pioggia", "p_", "precip"), "T_z1": ("temp", "t2m", "tair", "t_"),
          "p_a": ("press", "pa"), "u_z2": ("wind", "vento", "u_"), "rh_z2": ("rh", "umid", "humid"),
          "Qn": ("rad", "qn", "rn")}


class _PageName(QtWidgets.QWizardPage):
    def __init__(self):
        super().__init__()
        self.setTitle("Nome e cartella")
        self.setSubTitle("Il progetto contiene le cartelle input, run e results. Il nome diventa anche il nome della cartella.")
        g = QtWidgets.QFormLayout(self)
        self.name = QtWidgets.QLineEdit()
        self.name.setPlaceholderText("es. Bacino_A_TR30")
        self.base = QtWidgets.QLineEdit(str(paths.default_projects_dir()))
        b = QtWidgets.QPushButton("Sfoglia...")
        b.clicked.connect(self._browse)
        row = QtWidgets.QHBoxLayout()
        row.addWidget(self.base, 1)
        row.addWidget(b)
        g.addRow("Nome del progetto:", self.name)
        g.addRow("Cartella dei progetti:", row)
        self.lab = QtWidgets.QLabel("")
        self.lab.setStyleSheet("color:#4a5560;")
        g.addRow("Verra' creata:", self.lab)
        self.registerField("name*", self.name)
        self.name.textChanged.connect(self._upd)
        self.base.textChanged.connect(self._upd)

    def _browse(self):
        d = QtWidgets.QFileDialog.getExistingDirectory(self, "Cartella dei progetti", self.base.text())
        if d:
            self.base.setText(d)

    def folder(self) -> Path:
        safe = "".join(c if c.isalnum() or c in "-_." else "_" for c in self.name.text().strip())
        return Path(self.base.text()) / safe

    def _upd(self):
        self.lab.setText(str(self.folder()))
        self.completeChanged.emit()

    def isComplete(self):
        f = self.folder()
        return bool(self.name.text().strip()) and not (f.exists() and any(f.iterdir()))

    def validatePage(self):
        f = self.folder()
        if f.exists() and any(f.iterdir()):
            QtWidgets.QMessageBox.warning(self, "Cartella non vuota", f"{f} esiste gia' e non e' vuota.")
            return False
        return True


class _PageDTM(QtWidgets.QWizardPage):
    def __init__(self):
        super().__init__()
        self.setTitle("Modello digitale del terreno (DTM)")
        self.setSubTitle("GeoTIFF o ASCII grid con celle quadrate, in un sistema di coordinate metrico (es. UTM).")
        lay = QtWidgets.QVBoxLayout(self)
        row = QtWidgets.QHBoxLayout()
        self.path = QtWidgets.QLineEdit()
        b = QtWidgets.QPushButton("Scegli il DTM...")
        b.clicked.connect(self._browse)
        row.addWidget(self.path, 1)
        row.addWidget(b)
        lay.addLayout(row)
        self.info = QtWidgets.QLabel("Nessun DTM scelto (si puo' anche importarlo dopo dal menu Progetto).")
        self.info.setWordWrap(True)
        lay.addWidget(self.info)
        lay.addStretch(1)
        self.layer = None
        self.path.textChanged.connect(self._load)

    def _browse(self):
        f, _ = QtWidgets.QFileDialog.getOpenFileName(self, "DTM", "", "Raster (*.tif *.tiff *.asc);;Tutti (*.*)")
        if f:
            self.path.setText(f)

    def _load(self):
        self.layer = None
        p = Path(self.path.text())
        if p.is_file():
            try:
                self.layer = raster_layer(p, max_pixels=1_500_000, name="DTM", ramp="terrain", shaded=True, is_dtm=True)
                e = self.layer.extent()
                v = np.nanmin(self.layer.data), np.nanmax(self.layer.data)
                self.info.setText(f"DTM letto. Estensione X {e[0]:.0f}..{e[2]:.0f}, Y {e[1]:.0f}..{e[3]:.0f}; "
                                  f"quota {v[0]:.0f}..{v[1]:.0f} m.")
            except Exception as exc:
                self.info.setText(f"Impossibile leggere il DTM: {exc}")
        elif self.path.text():
            self.info.setText("Il file indicato non esiste.")
        self.completeChanged.emit()

    def isComplete(self):
        return not self.path.text() or self.layer is not None


class _PageOutlet(QtWidgets.QWizardPage):
    def __init__(self, dtm_page: _PageDTM):
        super().__init__()
        self.dtm_page = dtm_page
        self.setTitle("Sezione di chiusura")
        self.setSubTitle("Fare clic sulla mappa nel punto di chiusura del bacino (si puo' saltare e impostarla in seguito).")
        lay = QtWidgets.QVBoxLayout(self)
        self.map = MapView()
        self.map.setMinimumSize(520, 340)
        self.map.set_tool("pick_closure")
        lay.addWidget(self.map, 1)
        self.lab = QtWidgets.QLabel("Nessun punto scelto.")
        lay.addWidget(self.lab)
        self.xy: tuple[float, float] | None = None
        self.map.point_picked.connect(self._pick)

    def initializePage(self):
        for L in list(self.map.layers):
            self.map.remove_layer(L)
        if self.dtm_page.layer is not None:
            self.map.add_layer(self.dtm_page.layer)
            self.lab.setText("Nessun punto scelto.")
        else:
            self.lab.setText("Nessun DTM: la sezione di chiusura va impostata dopo l'importazione.")
        self.xy = None

    def _pick(self, x, y):
        self.xy = (float(x), float(y))
        self.map.set_marker(self.xy)
        self.lab.setText(f"Chiusura: x = {x:.1f}, y = {y:.1f}")


class _PageMeteo(QtWidgets.QWizardPage):
    def __init__(self):
        super().__init__()
        self.setTitle("Dati meteorologici")
        self.setSubTitle("Serie temporali da CSV (colonne = variabili) oppure una cartella gia' nel formato meteo/<variabile>/input_dhm.")
        lay = QtWidgets.QVBoxLayout(self)
        self.mode = QtWidgets.QComboBox()
        self.mode.addItems(["Nessuno per ora (valori costanti)", "File CSV", "Cartella meteo"])
        lay.addWidget(self.mode)
        row = QtWidgets.QHBoxLayout()
        self.path = QtWidgets.QLineEdit()
        self.btn = QtWidgets.QPushButton("Sfoglia...")
        row.addWidget(self.path, 1)
        row.addWidget(self.btn)
        lay.addLayout(row)
        opt = QtWidgets.QHBoxLayout()
        self.delim = QtWidgets.QComboBox()
        for lab, v in (("auto", None), ("virgola ,", ","), ("punto e virgola ;", ";"), ("tab", "\t")):
            self.delim.addItem(lab, v)
        self.dec = QtWidgets.QComboBox()
        self.dec.addItem("decimale: punto", ".")
        self.dec.addItem("decimale: virgola", ",")
        self.skip = QtWidgets.QSpinBox()
        self.skip.setRange(0, 100)
        opt.addWidget(QtWidgets.QLabel("Separatore:"))
        opt.addWidget(self.delim)
        opt.addWidget(self.dec)
        opt.addWidget(QtWidgets.QLabel("Righe da saltare:"))
        opt.addWidget(self.skip)
        opt.addStretch(1)
        lay.addLayout(opt)
        self.table = QtWidgets.QTableWidget()
        self.table.setMaximumHeight(170)
        lay.addWidget(QtWidgets.QLabel("Anteprima (prime righe):"))
        lay.addWidget(self.table)
        self.map_box = QtWidgets.QGroupBox("Associazione colonne -> variabili")
        self.map_form = QtWidgets.QFormLayout(self.map_box)
        self.combos: dict[str, QtWidgets.QComboBox] = {}
        for v in schemas.METEO_VARS:
            c = QtWidgets.QComboBox()
            self.combos[v[0]] = c
            self.map_form.addRow(f"{v[4]} [{v[5]}]", c)
        sc = QtWidgets.QScrollArea()
        sc.setWidgetResizable(True)
        sc.setWidget(self.map_box)
        lay.addWidget(sc, 1)
        self.msg = QtWidgets.QLabel("")
        self.msg.setWordWrap(True)
        lay.addWidget(self.msg)
        self.header: list[str] = []
        self.has_header = False
        self.btn.clicked.connect(self._browse)
        self.mode.currentIndexChanged.connect(self._mode)
        for w in (self.path, self.delim, self.dec, self.skip):
            sig = getattr(w, "textChanged", None) or getattr(w, "currentIndexChanged", None) or w.valueChanged
            sig.connect(self._preview)
        self._mode()

    def _mode(self):
        m = self.mode.currentIndex()
        for w in (self.path, self.btn):
            w.setEnabled(m > 0)
        self.map_box.setEnabled(m == 1)
        self._preview()

    def _browse(self):
        if self.mode.currentIndex() == 1:
            f, _ = QtWidgets.QFileDialog.getOpenFileName(self, "CSV meteo", "", "CSV (*.csv *.txt *.dat);;Tutti (*.*)")
        else:
            f = QtWidgets.QFileDialog.getExistingDirectory(self, "Cartella meteo")
        if f:
            self.path.setText(f)

    def _preview(self, *a):
        m = self.mode.currentIndex()
        self.table.clear()
        self.table.setRowCount(0)
        self.table.setColumnCount(0)
        for c in self.combos.values():
            c.clear()
        self.msg.setText("")
        p = Path(self.path.text())
        if m == 2:
            if p.is_dir():
                src = p / "meteo" if (p / "meteo").is_dir() else p
                found = sorted(d.name for d in src.iterdir() if d.is_dir())
                self.msg.setText("Variabili trovate: " + (", ".join(found) or "nessuna (cartella non valida)"))
            self.completeChanged.emit()
            return
        if m != 1 or not p.is_file():
            self.completeChanged.emit()
            return
        try:
            lines = p.read_text(encoding="utf-8-sig", errors="replace").splitlines()[self.skip.value():]
            d = self.delim.currentData()
            if d is None:
                try:
                    d = csv.Sniffer().sniff("\n".join(lines[:5]), delimiters=",;\t ").delimiter
                except csv.Error:
                    d = ","
            rows = [r for r in csv.reader(lines[:2000], delimiter=d) if r and any(c.strip() for c in r)]
        except OSError as exc:
            self.msg.setText(f"Lettura impossibile: {exc}")
            return
        if not rows:
            self.msg.setText("Il file e' vuoto.")
            return

        def isnum(s):
            try:
                float(s.strip().replace(",", "."))
                return True
            except ValueError:
                return False
        self.has_header = not all(isnum(c) for c in rows[0] if c.strip())
        self.header = [c.strip() for c in rows[0]] if self.has_header else [f"colonna {i + 1}" for i in range(len(rows[0]))]
        self.table.setColumnCount(len(self.header))
        self.table.setHorizontalHeaderLabels(self.header)
        show = rows[1:9] if self.has_header else rows[:8]
        self.table.setRowCount(len(show))
        for i, r in enumerate(show):
            for j, v in enumerate(r[:len(self.header)]):
                self.table.setItem(i, j, QtWidgets.QTableWidgetItem(v))
        for key, c in self.combos.items():
            c.addItem("(non mappata)", None)
            for j, h in enumerate(self.header):
                c.addItem(h, j)
            for j, h in enumerate(self.header):
                if any(h.lower().startswith(g) or g in h.lower() for g in _GUESS.get(key, ())):
                    c.setCurrentIndex(j + 1)
                    break
        self.msg.setText(f"{len(rows) - (1 if self.has_header else 0)} righe di dati, {len(self.header)} colonne. "
                         "I valori restano nelle unita' del CSV: verificare i fattori di conversione in input_dhm.dat.")
        self.completeChanged.emit()

    def isComplete(self):
        m = self.mode.currentIndex()
        if m == 0:
            return True
        return Path(self.path.text()).exists() and (m == 2 or any(c.currentData() is not None for c in self.combos.values()))

    def mapping(self) -> dict:
        out = {}
        for k, c in self.combos.items():
            j = c.currentData()
            if j is not None:
                out[k] = self.header[j] if self.has_header else int(j)
        return out


class _PageOptions(QtWidgets.QWizardPage):
    def __init__(self):
        super().__init__()
        self.setTitle("Opzioni di stima dei parametri")
        self.setSubTitle("Facoltative: se non attivate, si usano i valori di constant_mph.dat (modificabili in seguito).")
        lay = QtWidgets.QVBoxLayout(self)
        self.rk1 = QtWidgets.QCheckBox("Stima automatica della conducibilita' idraulica rK_1 (SoilGrids)")
        self.geom = QtWidgets.QCheckBox("Stima della geometria degli alvei (richiede un DTM ad alta risoluzione)")
        self.theta = QtWidgets.QCheckBox("Stima dell'umidita' iniziale theta (ERA5-Land, alla data dell'evento)")
        for c in (self.rk1, self.geom, self.theta):
            lay.addWidget(c)
        box = QtWidgets.QGroupBox("Uso di internet")
        b = QtWidgets.QVBoxLayout(box)
        n = QtWidgets.QLabel(ONLINE_NOTICE)
        n.setWordWrap(True)
        b.addWidget(n)
        self.online = QtWidgets.QCheckBox("Acconsento all'uso di internet e accetto le licenze dei dati esterni")
        b.addWidget(self.online)
        lay.addWidget(box)
        lay.addStretch(1)
        self.chk = (self.rk1, self.theta)
        for c in (self.rk1, self.geom, self.theta):
            c.toggled.connect(self._sync)

    def _sync(self):
        if any(c.isChecked() for c in (self.rk1, self.theta)) and not self.online.isChecked():
            self.online.setStyleSheet("color:#b36b00; font-weight:bold;")
        else:
            self.online.setStyleSheet("")

    def validatePage(self):
        needs = self.rk1.isChecked() or self.theta.isChecked()
        if needs and not self.online.isChecked():
            r = QtWidgets.QMessageBox.question(
                self, "Consenso a internet",
                "Le stime di rK_1 e theta richiedono internet, ma non hai dato il consenso.\n\n"
                "Continuare lasciando questi passi disattivati?")
            if r != QtWidgets.QMessageBox.Yes:
                return False
            self.rk1.setChecked(False)
            self.theta.setChecked(False)
        return True


class _PageSummary(QtWidgets.QWizardPage):
    def __init__(self, wiz):
        super().__init__()
        self.wiz = wiz
        self.setTitle("Riepilogo")
        self.setFinalPage(True)
        lay = QtWidgets.QVBoxLayout(self)
        self.text = QtWidgets.QLabel()
        self.text.setWordWrap(True)
        self.text.setTextFormat(Qt.RichText)
        lay.addWidget(self.text)
        lay.addStretch(1)

    def initializePage(self):
        w = self.wiz
        meteo = ["nessuno", "CSV", "cartella"][w.p_meteo.mode.currentIndex()]
        if w.p_meteo.mode.currentIndex():
            meteo += f": {w.p_meteo.path.text()}"
        o = w.p_opt
        stime = [n for n, c in (("rK_1", o.rk1), ("geometria", o.geom), ("theta", o.theta)) if c.isChecked()]
        xy = w.p_outlet.xy
        self.text.setText(
            f"<b>Nome:</b> {w.p_name.name.text()}<br><b>Cartella:</b> {w.p_name.folder()}<br>"
            f"<b>DTM:</b> {w.p_dtm.path.text() or '(da importare)'}<br>"
            f"<b>Chiusura:</b> {('x=%.1f, y=%.1f' % xy) if xy else '(da impostare)'}<br>"
            f"<b>Meteo:</b> {meteo}<br><b>Stime automatiche:</b> {', '.join(stime) or 'nessuna'}<br>"
            f"<b>Internet:</b> {'consentito' if o.online.isChecked() else 'non consentito'}<br><br>"
            "Premere <i>Fine</i> per creare il progetto. Poi: eseguire LANDMARK/GU (albero del progetto) e IDROLOGIA.")


class NewProjectWizard(QtWidgets.QWizard):
    """Procedura guidata. Dopo `exec()` il progetto creato e' in `self.project` (None se annullata)."""

    def __init__(self, parent=None):
        super().__init__(parent)
        self.setWindowTitle("Nuovo progetto")
        self.setWizardStyle(QtWidgets.QWizard.ModernStyle)
        self.setMinimumSize(720, 560)
        self.project: Project | None = None
        self.notes: list[str] = []
        self.p_name = _PageName()
        self.p_dtm = _PageDTM()
        self.p_outlet = _PageOutlet(self.p_dtm)
        self.p_meteo = _PageMeteo()
        self.p_opt = _PageOptions()
        self.p_sum = _PageSummary(self)
        for p in (self.p_name, self.p_dtm, self.p_outlet, self.p_meteo, self.p_opt, self.p_sum):
            self.addPage(p)
        for b, t in ((QtWidgets.QWizard.NextButton, "Avanti >"), (QtWidgets.QWizard.BackButton, "< Indietro"),
                     (QtWidgets.QWizard.FinishButton, "Fine"), (QtWidgets.QWizard.CancelButton, "Annulla")):
            self.setButtonText(b, t)

    def accept(self):
        folder = self.p_name.folder()
        try:
            proj = Project.create(folder, self.p_name.name.text().strip(), "empty")
        except (ProjectError, OSError) as exc:
            QtWidgets.QMessageBox.critical(self, "Creazione non riuscita", str(exc))
            return
        notes = []
        try:
            if self.p_dtm.path.text():
                r = prepare.import_dtm(proj, self.p_dtm.path.text())
                notes.append(f"DTM importato: {r['n_valid']} celle valide.")
            if self.p_outlet.xy:
                r = prepare.outlet_from_point(proj, *self.p_outlet.xy)
                notes.append("Sezione di chiusura impostata." + (f" {r['warning']}" if r.get("warning") else ""))
            m = self.p_meteo
            if m.mode.currentIndex() == 1:
                mp = m.mapping()
                r = prepare.import_meteo_csv(proj, m.path.text(), mp, delimiter=m.delim.currentData(),
                                             decimal=m.dec.currentData(), skip_rows=m.skip.value())
                notes.append(f"Meteo importato ({r['n_steps']} intervalli): {', '.join(r['variables'])}.")
                notes += r.get("notes", [])
            elif m.mode.currentIndex() == 2:
                src = Path(m.path.text())
                src = src / "meteo" if (src / "meteo").is_dir() else src
                shutil.copytree(src, proj.run_dir / "meteo", dirs_exist_ok=True)
                notes.append("Cartella meteo copiata in run/meteo.")
        except Exception as exc:  # il progetto resta creato; si segnala cosa non e' andato
            log.exception("creazione guidata")
            QtWidgets.QMessageBox.warning(self, "Importazione parziale",
                                          f"Il progetto e' stato creato in {folder}, ma un'importazione e' fallita:\n\n{exc}\n\n"
                                          "Si puo' ripetere dal menu Progetto.")
            notes.append(f"ATTENZIONE: {exc}")
        o = self.p_opt
        proj.allow_online = o.online.isChecked()
        proj.set_step_enabled("rk1_gen", o.rk1.isChecked())
        proj.set_step_enabled("geom_gen", o.geom.isChecked())
        proj.set_step_enabled("theta_gen", o.theta.isChecked())
        proj.save()
        self.project, self.notes = proj, notes
        super().accept()
