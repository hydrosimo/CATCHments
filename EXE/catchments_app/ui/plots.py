"""Grafici (matplotlib incorporato in Qt) con uno stile unico: idrogrammi, sedimentogrammi, profilo, bilancio."""
from __future__ import annotations

import logging
import os
import sys

os.environ.setdefault("QT_API", "pyside6")

import numpy as np
from matplotlib import font_manager, rcParams
from matplotlib.backends.backend_qtagg import FigureCanvasQTAgg, NavigationToolbar2QT
from matplotlib.figure import Figure
from PySide6 import QtWidgets

log = logging.getLogger(__name__)

__all__ = ["PlotCanvas", "draw_hydro_sed", "draw_profile", "draw_balance", "CLASS_COLORS", "RUN_COLORS", "element_series",
           "apply_plot_style", "INK", "MUTED", "FLOW"]

INK, MUTED, GRID, FLOW = "#14283f", "#66778a", "#e3e9f0", "#1f5fa8"
CLASS_COLORS = ["#8fa8bd", "#e3a93a", "#8a5a3c", "#12a39a", "#9467bd", "#e377c2"]   # fini, sabbia, ghiaia
RUN_COLORS = [FLOW, "#d9822b", "#12a39a"]
RUN_STYLES = ["-", "--", ":"]


def _pick_font() -> list[str]:
    have = {f.name for f in font_manager.fontManager.ttflist}
    pref = ("Inter", "Segoe UI", "Arial") if sys.platform.startswith("win") else ("Inter", "Noto Sans", "DejaVu Sans")
    return [f for f in pref if f in have] + ["DejaVu Sans"]


def apply_plot_style() -> None:
    """Stile unico: niente bordi superflui, griglia leggera, testi in blu-grigio scuro."""
    rcParams.update({
        "font.family": _pick_font(), "font.size": 10, "text.color": INK, "axes.labelcolor": MUTED,
        "axes.edgecolor": "#c9d4e0", "axes.linewidth": 0.9, "axes.titlesize": 12.5, "axes.titleweight": "bold",
        "axes.titlecolor": INK, "axes.titlepad": 12, "axes.labelsize": 10, "axes.spines.top": False,
        "axes.spines.right": False, "axes.grid": True, "axes.axisbelow": True, "grid.color": GRID, "grid.linewidth": 0.8,
        "xtick.color": MUTED, "ytick.color": MUTED, "xtick.major.size": 0, "ytick.major.size": 0,
        "xtick.major.pad": 6, "ytick.major.pad": 6, "figure.facecolor": "white", "axes.facecolor": "white",
        "legend.frameon": False, "legend.fontsize": 9.5, "legend.labelcolor": INK, "lines.solid_capstyle": "round",
        "figure.dpi": 100, "savefig.facecolor": "white",
    })


apply_plot_style()


class PlotCanvas(QtWidgets.QWidget):
    """Figura matplotlib. La barra standard (zoom, sposta) e' nascosta: si salva dal menu 'Altro' dei risultati."""

    def __init__(self, parent=None, figsize=(7, 5)):
        super().__init__(parent)
        self.fig = Figure(figsize=figsize, dpi=100)
        self.canvas = FigureCanvasQTAgg(self.fig)
        self.toolbar = NavigationToolbar2QT(self.canvas, self)
        self.toolbar.hide()
        lay = QtWidgets.QVBoxLayout(self)
        lay.setContentsMargins(0, 0, 0, 0)
        lay.addWidget(self.canvas, 1)

    def redraw(self) -> None:
        self.canvas.draw_idle()

    def save_png(self, path, dpi: int = 200) -> None:
        self.fig.savefig(str(path), dpi=dpi, bbox_inches="tight")


def _qvar(kind: str) -> str:
    return "Q_sf" if kind == "node" else "Q_out_sf"


def element_series(res, kind: str, id_el: int):
    """(t_h, Q, qs[nc,nt] o None) di un nodo o link."""
    f = res.node_series if kind == "node" else res.link_series
    t, q = f(id_el, _qvar(kind))
    qs = None
    if res.has_sediment:
        try:
            qs = res.sediment_series(kind, id_el)
        except Exception as exc:  # dati assenti o incoerenti
            log.warning("sedimento non disponibile per %s %s: %s", kind, id_el, exc)
    return np.asarray(t) / 3600.0, np.asarray(q), qs


def _fmt_it(v: float, dec: int = 0) -> str:
    s = f"{v:,.{dec}f}"
    return s.replace(",", "X").replace(".", ",").replace("X", ".")


def _annotate_peak(ax, t, y, unit: str, color: str = INK, fmt_dec: int = 1) -> None:
    """Etichetta automatica del picco: punto, linea tratteggiata e valore con l'ora."""
    if len(y) == 0 or not np.isfinite(y).any():
        return
    i = int(np.nanargmax(y))
    if y[i] <= 0:
        return
    ax.plot([t[i]], [y[i]], "o", ms=7, mfc="white", mec=color, mew=2, zorder=5)
    ymax = ax.get_ylim()[1]
    left = t[i] > (t[-1] * 0.62)
    ax.annotate(f"picco {_fmt_it(y[i], fmt_dec)} {unit}\nalle {_fmt_it(t[i], 1)} h", (t[i], y[i]),
                xytext=(-14 if left else 14, -4), textcoords="offset points", ha="right" if left else "left", va="top",
                fontsize=9.5, color=color, fontweight="bold",
                bbox=dict(boxstyle="round,pad=0.35", fc="white", ec="#d5deea", lw=0.8), zorder=6)
    ax.set_ylim(top=max(ymax, y[i] * 1.08))


def _soft_axes(ax) -> None:
    from matplotlib.ticker import FuncFormatter
    ax.yaxis.set_major_formatter(FuncFormatter(lambda v, _: _fmt_it(v, 0)))
    ax.grid(True, axis="y")
    ax.grid(False, axis="x")
    ax.tick_params(length=0)
    ax.margins(x=0)


def draw_hydro_sed(fig: Figure, runs: list, kind: str, id_el: int, sediment: bool = True) -> None:
    """Portata (alto), portata solida per classe (centro) e sedimento cumulato che esce (basso).

    `runs`: lista di (etichetta, RunResults); il primo e' il run principale (aree per classe), gli altri sono
    confronti (linee tratteggiate del totale).
    """
    fig.clear()
    data = [(lab, *element_series(res, kind, id_el), res) for lab, res in runs]
    has_sed = sediment and any(d[3] is not None for d in data)
    n = 3 if has_sed else 1
    axs = fig.subplots(n, 1, sharex=True, gridspec_kw={"height_ratios": [1.25, 1, 0.9][:n]})
    axs = np.atleast_1d(axs)
    res0 = data[0][4]
    is_out = kind == "node" and int(id_el) == int(res0.outlet_node_id)
    name = "Chiusura del bacino" if is_out else (("Nodo " if kind == "node" else "Tratto ") + str(id_el))
    ax = axs[0]
    for i, (lab, t, q, qs, res) in enumerate(data):
        col = RUN_COLORS[i % 3]
        if i == 0:
            ax.fill_between(t, q, color=col, alpha=0.16, lw=0)
        ax.plot(t, q, RUN_STYLES[i % 3], color=col, lw=2.2 if i == 0 else 1.8, label=lab if len(data) > 1 else None)
    ax.set_ylabel("Portata (m³/s)")
    ax.set_title(name, loc="left")
    ax.set_ylim(bottom=0)
    _soft_axes(ax)
    _annotate_peak(ax, data[0][1], data[0][2], "m³/s", FLOW)
    if len(data) > 1:
        ax.legend(loc="upper right", ncol=3)
    if has_sed:
        lab0, t0, q0, qs0, res0 = data[0]
        names = ["fini", "sabbia", "ghiaia"] if res0.n_classes == 3 else (res0.class_names if qs0 is not None else [])
        ax = axs[1]
        if qs0 is not None:
            ax.stackplot(t0, qs0, labels=names, colors=CLASS_COLORS[:len(names)], alpha=0.92, lw=0)
        for i, (lab, t, q, qs, res) in enumerate(data[1:], start=1):
            if qs is not None:
                ax.plot(t, qs.sum(axis=0), RUN_STYLES[i % 3], color=RUN_COLORS[i % 3], lw=1.8, label=f"totale {lab}")
        ax.set_ylabel("Sedimento (kg/s)")
        ax.set_ylim(bottom=0)
        _soft_axes(ax)
        ax.legend(loc="lower right", bbox_to_anchor=(1.0, 0.99), ncol=4, handlelength=1.1, handleheight=1.0,
                  borderaxespad=0.2, columnspacing=1.2)
        if qs0 is not None:
            _annotate_peak(ax, t0, qs0.sum(axis=0), "kg/s", INK, 0)
        ax = axs[2]
        dt = res0.delta_tt
        if qs0 is not None:
            cum0 = np.cumsum(qs0, axis=1) * dt / 1000.0
            ax.stackplot(t0, cum0, labels=names, colors=CLASS_COLORS[:len(names)], alpha=0.92, lw=0)
            tot = cum0[:, -1].sum()
            ax.annotate(f"totale {_fmt_it(tot, 0)} t", (t0[-1], tot), xytext=(-10, -6), textcoords="offset points",
                        ha="right", va="top", fontsize=9.5, fontweight="bold", color=INK,
                        bbox=dict(boxstyle="round,pad=0.35", fc="white", ec="#d5deea", lw=0.8))
        for i, (lab, t, q, qs, res) in enumerate(data[1:], start=1):
            if qs is not None:
                tot = np.cumsum(qs.sum(axis=0)) * res.delta_tt / 1000.0
                ax.plot(t, tot, RUN_STYLES[i % 3], color=RUN_COLORS[i % 3], lw=1.8,
                        label=f"totale {lab} ({_fmt_it(tot[-1], 0)} t)")
        ax.set_ylabel("Sedimento uscito (t)", labelpad=8)
        ax.set_ylim(bottom=0)
        _soft_axes(ax)
        if len(data) > 1:
            ax.legend(loc="upper left")
    axs[-1].set_xlabel("Tempo dall'inizio dell'evento (ore)")
    axs[-1].set_xlim(left=0)
    fig.subplots_adjust(left=0.19, right=0.97, top=0.92, bottom=0.10, hspace=0.34 if has_sed else 0.2)


def draw_profile(fig: Figure, prof, res) -> None:
    """Profilo longitudinale dell'asta principale (quota del fondo) con la portata di picco per tratto."""
    fig.clear()
    ax = fig.add_subplot(111)
    x = prof.chainage / 1000.0
    base = prof.z_bed.min() - 0.06 * np.ptp(prof.z_bed)
    ax.fill_between(x, prof.z_bed, base, color="#e8dcc4", alpha=0.9, lw=0)
    ax.plot(x, prof.z_bed, color=PROFILE_LINE, lw=2.2, label="Fondo dell'alveo")
    ax.set_ylim(bottom=base)
    ax.set_xlabel("Distanza dalla testata (km)")
    ax.set_ylabel("Quota (m s.l.m.)")
    ax.set_title("Profilo del torrente", loc="left")
    tab = prof.table
    ax2 = ax.twinx()
    ax2.spines["right"].set_visible(False)
    xs = np.concatenate([[tab["x_up_m"][0]], tab["x_down_m"]]) / 1000.0
    ax2.stairs(tab["Q_peak_m3s"], xs, color=FLOW, lw=2, label="Portata massima", fill=False)
    ax2.set_ylabel("Portata massima (m³/s)", color=FLOW)
    ax2.set_ylim(bottom=0)
    ax2.grid(False)
    ax2.tick_params(length=0, colors=FLOW)
    ax.grid(True, axis="x", alpha=0)
    h1, l1 = ax.get_legend_handles_labels()
    h2, l2 = ax2.get_legend_handles_labels()
    ax.legend(h1 + h2, l1 + l2, loc="lower right", bbox_to_anchor=(1.0, 1.0), ncol=2, borderaxespad=0.3)
    ax.margins(x=0)
    fig.subplots_adjust(left=0.12, right=0.88, top=0.89, bottom=0.12)


PROFILE_LINE = "#8a5a3c"


def draw_balance(fig: Figure, bal: dict) -> None:
    """Bilancio del sedimento (t) come barre orizzontali con valori."""
    fig.clear()
    ax = fig.add_subplot(111)
    items = [("Prodotto dai versanti", bal["hillslope_input_t"], CLASS_COLORS[2]),
             ("Gia' presente nel letto", bal["bed_initial_t"], "#c9b28f"),
             ("Uscito dalla chiusura", bal["exported_t"], FLOW),
             ("Rimasto nel letto", bal["bed_final_t"], "#8fa8bd"),
             ("Ancora in viaggio", bal["in_transit_t"], CLASS_COLORS[1])]
    names = [i[0] for i in items]
    vals = [i[1] for i in items]
    ypos = np.arange(len(items))[::-1]
    ax.barh(ypos, vals, color=[i[2] for i in items], height=0.58)
    ax.set_yticks(ypos, names)
    top = max(vals) * 1.22 if max(vals) > 0 else 1
    for y, v in zip(ypos, vals):
        ax.text(v + top * 0.012, y, f"{_fmt_it(v, 0)} t", va="center", fontsize=10.5, fontweight="bold", color=INK)
    ax.set_xlabel("Quantita' di sedimento (tonnellate)")
    ax.set_title("Dove va a finire il sedimento", loc="left")
    ax.set_xlim(0, top)
    ax.grid(True, axis="x")
    ax.grid(False, axis="y")
    ax.tick_params(length=0)
    ax.spines["left"].set_visible(False)
    ax.spines["bottom"].set_visible(False)
    fig.subplots_adjust(left=0.36, right=0.95, top=0.9, bottom=0.13)
