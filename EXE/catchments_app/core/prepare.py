"""Preparazione dei dati: DTM -> `dtm.dat`/`input_lm.dat`/intestazione di `input_dhm.dat`, meteo da CSV, chiusura.

Formati (verificati su `landmark/v3.5/load_data.f90`, `sgwf-v3/load_input.f90` e `meteo_gen.f90`):
  - `dtm.dat`: N righe di M quote separate da spazi (la prima riga e' il bordo NORD), letto con lettura a lista;
    i punti con quota <= NoData (-9999) sono esclusi.
  - `input_lm.dat` / `input_dhm.dat`: tre righe di commento, poi `etichetta = valore` nell'ordine passo x, passo y,
    righe N, colonne M, X e Y dell'angolo in basso a sinistra, NoData (le righe senza `=` sono saltate).
  - serie meteo: `meteo/<var>/input_dhm/<var>.dat`, un valore per riga e per intervallo (k_db righe), in unita' dei
    dati (poi moltiplicate/divise dai fattori SI di input_dhm.dat).
Ogni file esistente viene salvato in `.bak` prima di essere modificato.
"""
from __future__ import annotations

import csv
import logging
import math
from pathlib import Path

import numpy as np

from . import schemas
from .dat_io import DatFile, backup_file, read_dat
from .sedprep import read_asc

log = logging.getLogger(__name__)

__all__ = ["PrepareError", "read_dem", "import_dtm", "import_meteo_csv", "outlet_from_point", "write_dtm_dat",
           "set_grid_header", "DEFAULT_NODATA"]

DEFAULT_NODATA = -9999.0
_HEADER_KEYS = ("Grid spacing along the x-direction", "Grid spacing along the y-direction",
                "Number of row, DEM size along the y-direction", "Number of column, DEM size along the x-direction",
                "X low left corner coordinate", "Y low left corner coordinate", "NoData")


class PrepareError(Exception):
    """Errore comprensibile all'utente."""


# ---------------------------------------------------------------- DTM
def read_dem(path: Path | str) -> tuple[np.ndarray, dict]:
    """Legge un DTM (GeoTIFF o ASC). Ritorna (matrice float64 con NaN per i NoData, intestazione).

    Intestazione: dx, dy, nrows, ncols, xll, yll, epsg (None se ignoto).
    """
    p = Path(path)
    if not p.is_file():
        raise PrepareError(f"Il file del DTM non esiste: {p}")
    ext = p.suffix.lower()
    if ext in (".asc", ".txt"):
        z, g = read_asc(p)
        epsg = None
        prj = p.with_suffix(".prj")
        if prj.is_file():
            try:
                from rasterio.crs import CRS
                epsg = CRS.from_wkt(prj.read_text(errors="replace")).to_epsg()
            except Exception:
                epsg = None
        return z, {"dx": g.res, "dy": g.res, "nrows": g.ny, "ncols": g.nx, "xll": g.xmin, "yll": g.ymin, "epsg": epsg}
    try:
        import rasterio
    except ImportError as exc:  # pragma: no cover
        raise PrepareError("Per leggere i GeoTIFF serve il modulo rasterio.") from exc
    try:
        with rasterio.open(p) as ds:
            t = ds.transform
            if abs(t.b) > 1e-9 or abs(t.d) > 1e-9:
                raise PrepareError("Il DTM e' ruotato: riproiettarlo con le righe allineate al nord.")
            if t.e > 0:
                raise PrepareError("Il DTM ha l'origine in basso (righe da sud a nord): capovolgerlo.")
            arr = ds.read(1, masked=True)
            z = np.ma.filled(arr.astype(np.float64), np.nan)
            if ds.nodata is not None and not np.isnan(ds.nodata):
                z[z == ds.nodata] = np.nan
            z[z < -1e30] = np.nan
            dx, dy = abs(t.a), abs(t.e)
            hdr = {"dx": dx, "dy": dy, "nrows": ds.height, "ncols": ds.width, "xll": t.c,
                   "yll": t.f + t.e * ds.height, "epsg": ds.crs.to_epsg() if ds.crs else None}
    except PrepareError:
        raise
    except Exception as exc:
        raise PrepareError(f"Impossibile leggere il DTM {p}: {exc}") from exc
    return z, hdr


def write_dtm_dat(path: Path, z: np.ndarray, nodata: float = DEFAULT_NODATA, decimals: int = 2) -> None:
    """Scrive la matrice nel formato di LANDMARK (righe di valori separati da spazio; NaN -> NoData)."""
    zz = np.where(np.isnan(z), nodata, z)
    fmt = f"{{:.{decimals}f}}".format
    with open(path, "w", newline="\n") as f:
        for row in zz:
            f.write(" ".join(map(fmt, row)))
            f.write("\n")


def _num(v: float) -> str:
    return repr(float(v)) if float(v) != int(v) else f"{float(v):.1f}"


def set_grid_header(dat: DatFile, hdr: dict, nodata: float) -> None:
    """Imposta le sette righe di intestazione (stesso ordine in input_lm.dat e input_dhm.dat)."""
    vals = (hdr["dx"], hdr["dy"], int(hdr["nrows"]), int(hdr["ncols"]), hdr["xll"], hdr["yll"], nodata)
    for key, v in zip(_HEADER_KEYS, vals):
        if not dat.set(key, v if isinstance(v, int) else _num(v)):
            raise PrepareError(f"Riga '{key}' non trovata in {dat.path.name if dat.path else 'file'}: il file non ha "
                               "il formato atteso.")


def _update_or_create(project, fname: str, hdr: dict, nodata: float) -> str:
    p = project.run_file(fname)
    if p.is_file():
        d = read_dat(p)
    else:
        d = DatFile.from_text(schemas.render_default(fname), p)
    set_grid_header(d, hdr, nodata)
    d.save(p, backup=True)
    return fname


def import_dtm(project, src_path: Path | str, nodata: float = DEFAULT_NODATA, update_lm: bool = True,
               update_dhm: bool = True) -> dict:
    """Importa un DTM (GeoTIFF/ASC): scrive `run/dtm.dat` e aggiorna le intestazioni di `input_lm.dat` e
    `input_dhm.dat` (creati con i valori predefiniti se mancano; gli esistenti vanno in `.bak`).

    Ritorna l'intestazione (dx, dy, nrows, ncols, xll, yll, epsg), il numero di celle valide e i file scritti.
    """
    z, hdr = read_dem(src_path)
    valid = ~np.isnan(z)
    if not valid.any():
        raise PrepareError("Il DTM non contiene celle con quota valida.")
    if abs(hdr["dx"] - hdr["dy"]) > 1e-6 * hdr["dx"]:
        log.warning("Celle non quadrate (dx=%s, dy=%s)", hdr["dx"], hdr["dy"])
    project.run_dir.mkdir(parents=True, exist_ok=True)
    dst = project.run_file("dtm.dat")
    backup_file(dst)
    write_dtm_dat(dst, z, nodata)
    written = ["dtm.dat"]
    if update_lm:
        written.append(_update_or_create(project, "input_lm.dat", hdr, nodata))
    if update_dhm:
        written.append(_update_or_create(project, "input_dhm.dat", hdr, nodata))
    if hdr.get("epsg"):
        project.settings["epsg"] = int(hdr["epsg"])
    project.settings["dtm_source"] = str(src_path)
    project.save()
    out = dict(hdr)
    out.update(n_valid=int(valid.sum()), zmin=float(np.nanmin(z)), zmax=float(np.nanmax(z)), written=written,
               nodata=nodata)
    return out


# ---------------------------------------------------------------- meteo
def _parse_float(s: str, decimal: str) -> float:
    s = s.strip()
    if decimal == ",":
        s = s.replace(".", "").replace(",", ".") if ("," in s and "." in s) else s.replace(",", ".")
    return float(s)


def import_meteo_csv(project, csv_path: Path | str, mapping: dict[str, str | int], delimiter: str | None = None,
                     decimal: str = ".", skip_rows: int = 0, update_time: bool = True,
                     unmapped_to_constant: bool = True, unit_factors: dict[str, float] | None = None) -> dict:
    """Converte colonne di un CSV in serie `meteo/<var>/input_dhm/<var>.dat` e imposta il tipo di input a 3.

    `mapping`: {variabile: nome colonna (con intestazione) o indice 0-based}, variabili in
    `schemas.METEO_KEYS` (p, p_a, T_z1, T_z2, u_z2, rh_z2, Qn). I valori restano nelle unita' del CSV: i fattori SI
    in `input_dhm.dat` devono essere coerenti (`unit_factors` li imposta). Se il numero di righe differisce da k_db
    e `update_time`, aggiorna k_db e k_fsim. Le variabili non mappate con tipo 3 senza serie passano al tipo 1
    (valore costante di constant_mph.dat) se `unmapped_to_constant`. Ritorna un riepilogo con le note.
    """
    p = Path(csv_path)
    if not p.is_file():
        raise PrepareError(f"Il file CSV non esiste: {p}")
    bad = [k for k in mapping if k not in schemas.METEO_KEYS]
    if bad:
        raise PrepareError(f"Variabili sconosciute: {', '.join(bad)}. Ammesse: {', '.join(schemas.METEO_KEYS)}.")
    if not mapping:
        raise PrepareError("Nessuna variabile da importare (mapping vuoto).")
    text = p.read_text(encoding="utf-8-sig", errors="replace")
    lines = text.splitlines()[skip_rows:]
    if delimiter is None:
        try:
            delimiter = csv.Sniffer().sniff("\n".join(lines[:5]), delimiters=",;\t ").delimiter
        except csv.Error:
            delimiter = ","
    rows = [r for r in csv.reader(lines, delimiter=delimiter) if r and any(c.strip() for c in r)]
    if not rows:
        raise PrepareError("Il CSV e' vuoto.")
    header: list[str] | None = None
    if any(isinstance(v, str) for v in mapping.values()):
        header = [c.strip() for c in rows[0]]
        rows = rows[1:]
    cols: dict[str, int] = {}
    for var, c in mapping.items():
        if isinstance(c, int):
            cols[var] = c
        else:
            if header is None or c.strip() not in header:
                raise PrepareError(f"Colonna '{c}' non trovata nel CSV (colonne: {', '.join(header or [])}).")
            cols[var] = header.index(c.strip())
    series: dict[str, list[float]] = {v: [] for v in cols}
    for n, r in enumerate(rows, start=1 + (1 if header else 0) + skip_rows):
        for var, ci in cols.items():
            try:
                series[var].append(_parse_float(r[ci], decimal))
            except (IndexError, ValueError):
                raise PrepareError(f"Riga {n} del CSV: valore non numerico o mancante per '{var}' (colonna {ci + 1}).") from None
    n_steps = len(rows)
    dhm_path = project.run_file("input_dhm.dat")
    if dhm_path.is_file():
        dhm = read_dat(dhm_path)
    else:
        dhm = DatFile.from_text(schemas.render_default("input_dhm.dat"), dhm_path)
    notes: list[str] = []
    k_db = dhm.get_int("Total number of intervals (k_db)", 0)
    if n_steps != k_db:
        if update_time:
            dhm.set("Total number of intervals (k_db)", n_steps)
            dhm.set("Start simulation interval (k_isim)", 1)
            dhm.set("End simulation interval (k_fsim)", n_steps)
            notes.append(f"k_db aggiornato da {k_db} a {n_steps} (e k_fsim = {n_steps}).")
        else:
            raise PrepareError(f"Il CSV ha {n_steps} righe ma input_dhm.dat dice k_db = {k_db}.")
    written = []
    for var, vals in series.items():
        d = project.run_dir / "meteo" / var / "input_dhm"
        d.mkdir(parents=True, exist_ok=True)
        f = d / f"{var}.dat"
        backup_file(f)
        f.write_text("".join(f"{v:.10g}\n" for v in vals), encoding="utf-8", newline="\n")
        written.append(str(f.relative_to(project.run_dir)).replace("\\", "/"))
        label = next(v[1] for v in schemas.METEO_VARS if v[0] == var)
        dhm.set(label, 3)
        if unit_factors and var in unit_factors:
            dhm.set(next(v[2] for v in schemas.METEO_VARS if v[0] == var), unit_factors[var])
    if unmapped_to_constant:
        for v in schemas.METEO_VARS:
            if v[0] in series:
                continue
            t = dhm.get_int(v[1], 1)
            if t == 3 and not (project.run_dir / "meteo" / v[0] / "input_dhm" / f"{v[0]}.dat").is_file():
                dhm.set(v[1], 1)
                notes.append(f"{v[4]}: nessuna serie, passa a valore costante (tipo 1, da constant_mph.dat).")
    dhm.save(dhm_path, backup=True)
    return {"n_steps": n_steps, "variables": list(series), "written": written, "notes": notes,
            "stats": {k: (min(v), max(v), sum(v) / len(v)) for k, v in series.items()}}


# ---------------------------------------------------------------- chiusura
def _find_shp(run_dir: Path) -> Path | None:
    for n in ("thalweg_net.shp", "thalweg_net.SHP", "thalweg_net.Shp"):
        if (run_dir / n).is_file():
            return run_dir / n
    return None


def _nearest_on_polyline(pts: np.ndarray, x: float, y: float) -> tuple[float, float, float]:
    """(distanza, xp, yp) del punto piu' vicino alla spezzata `pts` (n x 2)."""
    a, b = pts[:-1], pts[1:]
    ab = b - a
    L2 = np.einsum("ij,ij->i", ab, ab)
    L2 = np.where(L2 == 0, 1.0, L2)
    t = np.clip(((x - a[:, 0]) * ab[:, 0] + (y - a[:, 1]) * ab[:, 1]) / L2, 0.0, 1.0)
    px, py = a[:, 0] + t * ab[:, 0], a[:, 1] + t * ab[:, 1]
    d = np.hypot(px - x, py - y)
    i = int(np.argmin(d))
    return float(d[i]), float(px[i]), float(py[i])


def outlet_from_point(project, x: float, y: float, snap: bool = True, max_distance: float | None = None) -> dict:
    """Imposta la sezione di chiusura (`rs_x`, `rs_y`) e l'ID del canale principale in `input_dhm.dat`.

    Con `thalweg_net.shp` (LANDMARK, opzione di salvataggio SHP) trova il canale piu' vicino al punto
    (`id_ch` = ID del canale principale per GU) e, con `snap`, sposta la sezione sul canale. Senza lo shapefile
    imposta solo le coordinate. `max_distance` (m) rifiuta punti troppo lontani dal reticolo.
    """
    path = project.run_file("input_dhm.dat")
    d = read_dat(path) if path.is_file() else DatFile.from_text(schemas.render_default("input_dhm.dat"), path)
    result: dict = {"x": float(x), "y": float(y), "id_ch_main": None, "distance": None, "snapped": False,
                    "warning": ""}
    shp = _find_shp(project.run_dir)
    if shp is None:
        result["warning"] = ("thalweg_net.shp non trovato: impostate solo le coordinate della sezione; "
                             "l'ID del canale principale va indicato a mano (eseguire LANDMARK con salvataggio SHP).")
    else:
        try:
            import shapefile
        except ImportError as exc:  # pragma: no cover
            raise PrepareError("Per leggere lo shapefile serve il modulo pyshp.") from exc
        best = None
        with shapefile.Reader(str(shp)) as r:
            names = [f[0].strip() for f in r.fields[1:]]
            if "id_ch" not in names:
                raise PrepareError(f"{shp.name} non ha il campo 'id_ch': non e' l'output di LANDMARK.")
            i_id = names.index("id_ch")
            for sr in r.iterShapeRecords():
                pts = np.asarray(sr.shape.points, dtype=float)
                if len(pts) < 2:
                    continue
                dist, px, py = _nearest_on_polyline(pts, x, y)
                if best is None or dist < best[0]:
                    best = (dist, px, py, int(sr.record[i_id]))
        if best is None:
            raise PrepareError(f"{shp.name} non contiene canali.")
        dist, px, py, idc = best
        if max_distance is not None and dist > max_distance:
            raise PrepareError(f"Il punto dista {dist:.0f} m dal reticolo (limite {max_distance:.0f} m): "
                               "scegliere un punto piu' vicino a un canale.")
        result.update(id_ch_main=idc, distance=dist)
        if snap:
            result.update(x=px, y=py, snapped=True)
        d.set("ID of the outlet main channel", idc)
    d.set("River section x-coordinate rs_x", _num(result["x"]) if abs(result["x"]) < 1e15 else result["x"])
    if not d.set(schemas.RS_Y_LABELS[0], _num(result["y"])):
        d.set(schemas.RS_Y_LABELS[1], _num(result["y"]))
    d.save(path, backup=True)
    return result


if __name__ == "__main__":
    import sys
    from .project import Project
    logging.basicConfig(level=logging.INFO)
    pr = Project.open(sys.argv[1])
    log.info("%s", import_dtm(pr, sys.argv[2]))
