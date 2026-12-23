"""sed_prepare in Python nativo: fattori MUSLE K, LS, C per ogni nodo e link (senza QGIS/GDAL di sistema).

Porta di `CATCHments/sed_prepare.py` con gli stessi default e fattori:
  - K: formula EPIC/Williams (unita' SWAT) da SoilGrids 2.0 (sand, silt, clay, soc; 0-5 e 5-15 cm, pesi 5 e 10);
  - C: tabella per classe ESA WorldCover 2021;
  - LS: RUSLE (McCool) per cella, lunghezza del versante = area/(2 L) limitata a 25-150 m;
  - P = 1.
Legge `gu.asc` (valore > 0 = id nodo, < 0 = -id link), `link_valori.csv` e `node_valori.csv` (separatore `;`,
colonne `id_link`, `length_m`, `id_node`) e il DTM (`dtm.asc` oppure `dtm.dat` con la griglia di input_dhm.dat).
Scarica SoilGrids/WorldCover solo con `allow_download=True` e mette tutto in cache (`input/cache_v2`, stessi
nomi dell'originale). In alternativa si possono passare raster locali con `sources`.
"""
from __future__ import annotations

import csv
import logging
import math
import shutil
from dataclasses import dataclass
from pathlib import Path
from typing import Callable

import numpy as np

from .dat_io import backup_file, read_dat

log = logging.getLogger(__name__)

__all__ = [
    "SedPrepError", "C_TABLE", "C_DEFAULT", "P_FACTOR", "SLOPE_CAP_PCT", "LAMBDA_MIN", "LAMBDA_MAX", "K_SCALE",
    "DEPTHS", "SOIL_VARS", "k_epic", "rusle_ls", "slope_horn", "read_asc", "run_sed_prepare", "compute_factors",
    "cache_ready", "required_layers", "worldcover_tiles",
]

# ---------------------------------------------------------------- parametri (come sed_prepare.py)
# C per classe ESA WorldCover. Fonte / stato di ogni valore:
#   10 alberi 0.0012 Panagos et al. 2015; 20 arbusti 0.05 ASSUNTO; 30 prati 0.08 ASSUNTO; 40 colture 0.23 Panagos;
#   50 edificato 0.001 ASSUNTO; 60 suolo nudo 0.265 Panagos; 80 acqua 0; 90 zone umide 0.01 ASSUNTO
C_TABLE = {10: 0.0012, 20: 0.05, 30: 0.08, 40: 0.23, 50: 0.001,
           60: 0.265, 70: 0.0, 80: 0.0, 90: 0.01, 95: 0.01, 100: 0.05}
C_DEFAULT = 0.10
P_FACTOR = 1.0
SLOPE_CAP_PCT = 60.0
LAMBDA_MIN, LAMBDA_MAX = 25.0, 150.0
K_SCALE = 1.0
LAMBDA_FALLBACK = 100.0      # lunghezza del versante se mancano le lunghezze dei link (non nell'originale)

WC_URL = ("https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/"
          "ESA_WorldCover_10m_2021_v200_{tile}_Map.tif")
SG_URL = "https://files.isric.org/soilgrids/latest/data/{var}/{var}_{depth}_mean.vrt"
DEPTHS = {"0-5cm": 5.0, "5-15cm": 10.0}      # spessore dello strato, cm (pesi)
SOIL_VARS = ("sand", "silt", "clay", "soc")
CACHE_NAME = "cache_v2"


class SedPrepError(Exception):
    """Errore comprensibile all'utente (dati mancanti, internet non consentito, ...)."""


def _noop(msg: str, level: str = "info") -> None:
    log.info(msg)


# ---------------------------------------------------------------- formule
def slope_horn(z: np.ndarray, dx: float) -> np.ndarray:
    """Pendenza (tan) con il metodo di Horn; NaN dove lo stencil e' incompleto."""
    zp = np.pad(z, 1, mode="constant", constant_values=np.nan)
    z1, z2, z3 = zp[:-2, :-2], zp[:-2, 1:-1], zp[:-2, 2:]
    z4, z6 = zp[1:-1, :-2], zp[1:-1, 2:]
    z7, z8, z9 = zp[2:, :-2], zp[2:, 1:-1], zp[2:, 2:]
    dzdx = ((z3 + 2 * z6 + z9) - (z1 + 2 * z4 + z7)) / (8 * dx)
    dzdy = ((z7 + 2 * z8 + z9) - (z1 + 2 * z2 + z3)) / (8 * dx)
    return np.hypot(dzdx, dzdy)


def k_epic(sand, silt, clay, oc):
    """Erodibilita' di Williams (EPIC) come in SWAT: unita' US customary. Ingressi in %."""
    fcsand = 0.2 + 0.3 * np.exp(-0.256 * sand * (1.0 - silt / 100.0))
    fclsi = (silt / np.maximum(clay + silt, 1e-6)) ** 0.3
    forgc = 1.0 - 0.25 * oc / (oc + np.exp(3.72 - 2.95 * oc))
    s = 1.0 - sand / 100.0
    fhisand = 1.0 - 0.7 * s / (s + np.exp(-5.51 + 22.9 * s))
    return fcsand * fclsi * forgc * fhisand


def rusle_ls(slope_pct, lam):
    """Fattore LS di RUSLE (McCool) per cella."""
    s = np.minimum(slope_pct, SLOPE_CAP_PCT) / 100.0
    st = np.sin(np.arctan(s))
    beta = (st / 0.0896) / (3.0 * st ** 0.8 + 0.56)
    m = beta / (1.0 + beta)
    L = (lam / 22.13) ** m
    S = np.where(s < 0.09, 10.8 * st + 0.03, 16.8 * st - 0.50)
    return L * np.maximum(S, 0.05)


# ---------------------------------------------------------------- griglie
@dataclass
class Grid:
    nx: int
    ny: int
    res: float
    xmin: float
    ymin: float
    xmax: float
    ymax: float

    @property
    def bounds(self):
        return (self.xmin, self.ymin, self.xmax, self.ymax)

    def transform(self):
        from rasterio.transform import from_origin
        return from_origin(self.xmin, self.ymax, self.res, self.res)


def read_asc(path: Path) -> tuple[np.ndarray, Grid]:
    """Legge un raster ESRI ASCII (`ncols nrows xllcorner yllcorner cellsize NODATA_value`). Nodata -> NaN."""
    hdr: dict[str, float] = {}
    with open(path, "r", encoding="utf-8", errors="replace") as f:
        pos = 0
        while True:
            pos = f.tell()
            line = f.readline()
            parts = line.split()
            if len(parts) == 2 and parts[0].lower() in (
                    "ncols", "nrows", "xllcorner", "yllcorner", "xllcenter", "yllcenter", "cellsize", "dx", "dy",
                    "nodata_value"):
                hdr[parts[0].lower()] = float(parts[1])
            else:
                break
        f.seek(pos)
        data = np.loadtxt(f, dtype=np.float64, ndmin=2)
    try:
        nx, ny = int(hdr["ncols"]), int(hdr["nrows"])
        res = hdr.get("cellsize", hdr.get("dx"))
        if res is None:
            raise KeyError("cellsize")
    except KeyError as exc:
        raise SedPrepError(f"Intestazione ASC incompleta in {path} (manca {exc}).") from exc
    if data.shape != (ny, nx):
        raise SedPrepError(f"{path}: la matrice ha forma {data.shape}, l'intestazione dice {(ny, nx)}.")
    if "xllcorner" in hdr:
        xll, yll = hdr["xllcorner"], hdr["yllcorner"]
    else:
        xll, yll = hdr["xllcenter"] - res / 2, hdr["yllcenter"] - res / 2
    nd = hdr.get("nodata_value")
    if nd is not None:
        data[data == nd] = np.nan
    return data, Grid(nx, ny, float(res), xll, yll, xll + nx * res, yll + ny * res)


def _read_dtm(run_dir: Path, grid: Grid, epsg: int, log_: Callable) -> np.ndarray:
    """DTM sulla griglia del modello: `dtm.asc`, altrimenti `dtm.dat` (stessa griglia di input_dhm.dat)."""
    asc = run_dir / "dtm.asc"
    if asc.is_file():
        z, g = read_asc(asc)
        if (g.nx, g.ny) == (grid.nx, grid.ny) and abs(g.xmin - grid.xmin) < 1e-6 and abs(g.ymin - grid.ymin) < 1e-6:
            return z
        log_("Il DTM ha una griglia diversa da gu.asc: lo riproietto sulla griglia del modello.", "warning")
        return _regrid(z, g, grid, epsg)
    dat = run_dir / "dtm.dat"
    if dat.is_file():
        z = np.loadtxt(dat, dtype=np.float64, ndmin=2)
        if z.shape != (grid.ny, grid.nx):
            raise SedPrepError(f"dtm.dat ha forma {z.shape}, la griglia di gu.asc e' {(grid.ny, grid.nx)}.")
        nd = -9999.0
        try:
            nd = read_dat(run_dir / "input_dhm.dat").get_float("NoData", -9999.0)
        except OSError:
            pass
        z[z <= nd] = np.nan
        return z
    raise SedPrepError("Manca il DTM: servono dtm.asc oppure dtm.dat nella cartella di run.")


def _regrid(arr: np.ndarray, src: Grid, dst: Grid, epsg: int, resampling: str = "bilinear",
            dtype=np.float32, init=np.nan, src_nodata=None) -> np.ndarray:
    from rasterio.crs import CRS
    from rasterio.warp import Resampling, reproject
    out = np.full((dst.ny, dst.nx), init, dtype=dtype)
    reproject(arr.astype(dtype), out, src_transform=src.transform(), src_crs=CRS.from_epsg(epsg),
              dst_transform=dst.transform(), dst_crs=CRS.from_epsg(epsg), resampling=getattr(Resampling, resampling),
              src_nodata=src_nodata if src_nodata is not None else (np.nan if dtype == np.float32 else None),
              dst_nodata=init)
    return out.astype(np.float64) if dtype == np.float32 else out


# ---------------------------------------------------------------- cache e sorgenti remote
def required_layers() -> list[str]:
    """Nomi dei raster di cache necessari (come nell'originale)."""
    return ["dtm_grid", "worldcover_grid"] + [f"{v}_{d}" for v in SOIL_VARS for d in DEPTHS]


def cache_dir_for(project) -> Path:
    return project.input_dir / CACHE_NAME


def cache_ready(project) -> bool:
    """True se i raster di suolo e copertura sono gia' in cache (nessun download necessario)."""
    c = cache_dir_for(project)
    return all((c / f"{n}.tif").is_file() for n in required_layers() if n != "dtm_grid")


def _write_tif(path: Path, arr: np.ndarray, grid: Grid, epsg: int, nodata=None) -> None:
    import rasterio
    from rasterio.crs import CRS
    path.parent.mkdir(parents=True, exist_ok=True)
    with rasterio.open(path, "w", driver="GTiff", height=grid.ny, width=grid.nx, count=1, dtype=str(arr.dtype),
                       crs=CRS.from_epsg(epsg), transform=grid.transform(), nodata=nodata, compress="deflate") as dst:
        dst.write(arr, 1)


def _read_cached(path: Path, grid: Grid) -> np.ndarray | None:
    """Raster di cache se ha la stessa forma della griglia (altrimenti None: va rifatto)."""
    if not path.is_file():
        return None
    import rasterio
    try:
        with rasterio.open(path) as ds:
            if (ds.width, ds.height) != (grid.nx, grid.ny):
                return None
            return ds.read(1)
    except Exception:  # file corrotto
        return None


def worldcover_tiles(bounds_lonlat: tuple[float, float, float, float]) -> list[str]:
    """Nomi delle tessere WorldCover (3 x 3 gradi) che coprono il riquadro lon/lat."""
    w, s, e, n = bounds_lonlat
    tiles = []
    lat0 = math.floor(s / 3.0) * 3
    while lat0 < n:
        lon0 = math.floor(w / 3.0) * 3
        while lon0 < e:
            tiles.append(f"{'N' if lat0 >= 0 else 'S'}{abs(lat0):02d}{'E' if lon0 >= 0 else 'W'}{abs(lon0):03d}")
            lon0 += 3
        lat0 += 3
    return tiles


def _check_online(url: str) -> None:
    import requests
    try:
        r = requests.head(url, timeout=20, allow_redirects=True)
    except requests.RequestException as exc:
        raise SedPrepError(
            f"Impossibile raggiungere {url}: {exc}. Controllare la connessione a internet oppure fornire i "
            "raster in locale.") from exc
    if r.status_code >= 400:
        raise SedPrepError(f"Il server ha risposto {r.status_code} per {url}.")


def _warp_remote(urls: list[str], grid: Grid, epsg: int, resampling: str, dtype, init, vsicurl=True) -> np.ndarray:
    """Riproietta sulla griglia una o piu' sorgenti (tessere) con rasterio; le celle senza dato restano `init`."""
    import rasterio
    from rasterio.crs import CRS
    from rasterio.warp import Resampling, reproject
    out = np.full((grid.ny, grid.nx), init, dtype=dtype)
    env = dict(GDAL_HTTP_MAX_RETRY="3", GDAL_HTTP_RETRY_DELAY="2", CPL_VSIL_CURL_ALLOWED_EXTENSIONS=".tif,.vrt,.tiff",
               GDAL_DISABLE_READDIR_ON_OPEN="EMPTY_DIR")
    with rasterio.Env(**env):
        for u in urls:
            src_path = f"/vsicurl/{u}" if vsicurl and u.startswith("http") else u
            with rasterio.open(src_path) as src:
                tmp = np.full((grid.ny, grid.nx), init, dtype=dtype)
                reproject(rasterio.band(src, 1), tmp, dst_transform=grid.transform(), dst_crs=CRS.from_epsg(epsg),
                          resampling=getattr(Resampling, resampling), src_nodata=src.nodata,
                          dst_nodata=init)
                if init == init:       # init numerico: sovrascrive solo dove la tessera ha dati
                    m = tmp != init
                else:
                    m = ~np.isnan(tmp)
                out[m] = tmp[m]
    return out


def _layer(name: str, project_cache: Path, grid: Grid, epsg: int, allow_download: bool, sources: dict,
           log_: Callable, should_cancel: Callable) -> np.ndarray:
    """Raster `name` sulla griglia: cache -> sorgente locale -> download (se consentito)."""
    if should_cancel():
        raise SedPrepError("Operazione annullata.")
    cache_path = project_cache / f"{name}.tif"
    cached = _read_cached(cache_path, grid)
    if cached is not None:
        log_(f"  [cache] {name}")
        return cached
    is_wc = name == "worldcover_grid"
    dtype, init, resamp = (np.uint8, 0, "mode") if is_wc else (np.float32, np.nan, "bilinear")
    if name in sources:
        log_(f"  [locale] {name} da {sources[name]}")
        arr = _warp_remote([str(sources[name])], grid, epsg, resamp, dtype, init, vsicurl=False)
    else:
        if not allow_download:
            raise SedPrepError(
                f"Il dato '{name}' non e' in cache ({cache_path}) e il download da internet non e' consentito. "
                "Abilitare l'accesso a internet nelle impostazioni del progetto oppure fornire il raster in locale.")
        if is_wc:
            from rasterio.warp import transform_bounds
            from rasterio.crs import CRS
            lonlat = transform_bounds(CRS.from_epsg(epsg), CRS.from_epsg(4326), *grid.bounds)
            urls = [WC_URL.format(tile=t) for t in worldcover_tiles(lonlat)]
        else:
            var, depth = name.split("_", 1)
            urls = [SG_URL.format(var=var, depth=depth)]
        _check_online(urls[0])
        log_(f"  [download] {name} ({len(urls)} sorgente/i) ...")
        arr = _warp_remote(urls, grid, epsg, resamp, dtype, init)
    _write_tif(cache_path, arr, grid, epsg, nodata=None if is_wc else float("nan"))
    return arr


# ---------------------------------------------------------------- calcolo
def _read_csv(path: Path) -> list[dict]:
    with open(path, encoding="utf-8-sig", newline="") as f:
        return list(csv.DictReader(f, delimiter=";"))


def compute_factors(gu: np.ndarray, res: float, z: np.ndarray, lc: np.ndarray, soil: dict[str, np.ndarray],
                    link_lengths: dict[int, float] | None, node_ids: list[int], link_ids: list[int],
                    log_: Callable = _noop) -> dict:
    """Nucleo numerico (senza I/O): fattori per elemento e griglie. Ritorna un dict con
    `node`/`link` ({id: (K, LS, C, P)}), `diag` (righe diagnostiche) e `grids` (K, C, LS, slope_pct)."""
    valid = ~np.isnan(gu)
    slope_pct = slope_horn(np.where(z < -1000, np.nan, z), res) * 100.0
    Cgrid = np.full(lc.shape, C_DEFAULT)
    for k, v in C_TABLE.items():
        Cgrid[lc == k] = v
    sand = soil["sand"] / 10.0
    silt = soil["silt"] / 10.0
    clay = soil["clay"] / 10.0
    oc = soil["soc"] / 100.0
    Kgrid = K_SCALE * k_epic(sand, silt, clay, oc)

    ny, nx = gu.shape
    idx = np.full(gu.shape, -1, dtype=np.int64)
    off = max(0, int(-np.nanmin(gu)))
    idx[valid] = (gu[valid] + off).astype(np.int64)
    nbin = int(np.nanmax(gu)) + off + 1
    cell = res * res
    count = np.bincount(idx[valid], minlength=nbin)
    if link_lengths:
        sum_len = sum(link_lengths.values())
        tot_area = valid.sum() * cell
        Dd = sum_len / tot_area
        lam_node = float(np.clip(1.0 / (2.0 * Dd), LAMBDA_MIN, LAMBDA_MAX))
        log_(f"  densita' di drenaggio = {Dd * 1000:.2f} km/km2, lunghezza del versante dei nodi = {lam_node:.0f} m")
    else:
        lam_node = LAMBDA_FALLBACK
        link_lengths = {}
        log_("  link_valori.csv assente: lunghezza del versante fissata a "
             f"{LAMBDA_FALLBACK:.0f} m per tutti gli elementi.", "warning")
    lam_el = np.full(nbin, lam_node)
    for i_link, L in link_lengths.items():
        i = -i_link + off
        if 0 <= i < nbin and count[i] > 0:
            lam_el[i] = np.clip(count[i] * cell / (2.0 * L), LAMBDA_MIN, LAMBDA_MAX)
    lam_cell = np.where(valid, lam_el[np.where(valid, idx, 0)], np.nan)
    LSgrid = rusle_ls(slope_pct, lam_cell)

    def zmean(field):
        m = valid & ~np.isnan(field)
        s = np.bincount(idx[m], weights=field[m], minlength=nbin)
        n = np.bincount(idx[m], minlength=nbin)
        with np.errstate(invalid="ignore", divide="ignore"):
            return s / n, n

    K_el, _ = zmean(Kgrid)
    C_el, _ = zmean(Cgrid)
    LS_el, _ = zmean(LSgrid)
    sl_el, _ = zmean(slope_pct)
    sa_el, _ = zmean(sand)
    si_el, _ = zmean(silt)
    cl_el, _ = zmean(clay)
    oc_el, _ = zmean(oc)
    fr = {k: zmean((lc == k).astype(np.float64))[0] for k in (10, 20, 30, 40, 50, 60, 80)}
    log_(f"  medie sul bacino: K = {float(np.nanmean(Kgrid[valid])):.3f} (US), "
         f"C = {float(np.nanmean(Cgrid[valid])):.3f}, LS = {float(np.nanmean(LSgrid[valid])):.2f}")

    def collect(ids, sign):
        out = {}
        for idv in ids:
            i = sign * idv + off
            if not (0 <= i < nbin) or count[i] == 0 or np.isnan(K_el[i]):
                continue
            out[idv] = (float(K_el[i]), float(LS_el[i]), float(C_el[i]), P_FACTOR)
        return out

    diag = []
    for typ, ids, sign in (("link", link_ids, -1), ("node", node_ids, 1)):
        for idv in ids:
            i = sign * idv + off
            if not (0 <= i < nbin) or count[i] == 0:
                continue
            vals = [count[i] * cell, lam_el[i], sl_el[i], sa_el[i], si_el[i], cl_el[i], oc_el[i], K_el[i], LS_el[i],
                    C_el[i]] + [fr[k][i] for k in (10, 20, 30, 40, 50, 60, 80)]
            diag.append((typ, idv, vals))
    return {"node": collect(node_ids, +1), "link": collect(link_ids, -1), "diag": diag,
            "grids": {"K_factor": Kgrid, "C_factor": Cgrid, "LS_factor": LSgrid, "slope_pct": slope_pct},
            "valid": valid}


def _write_outputs(out_dir: Path, res_: dict, grid: Grid, epsg: int, log_: Callable) -> None:
    out_dir.mkdir(parents=True, exist_ok=True)
    for kind, fname in (("link", "sed_par_link.csv"), ("node", "sed_par_node.csv")):
        with open(out_dir / fname, "w", newline="") as f:
            f.write("id,K,LS,C,P\n")
            for idv, (k, ls, c, p) in res_[kind].items():
                f.write(f"{idv},{k:.5f},{ls:.5f},{c:.6f},{p:.3f}\n")
        log_(f"  {fname}: {len(res_[kind])} elementi")
    with open(out_dir / "sed_zonal_diagnostics.csv", "w", newline="") as f:
        f.write("type,id,area_m2,slope_len_m,slope_pct,sand_pct,silt_pct,clay_pct,oc_pct,"
                "K_us,LS,C,frac_tree,frac_shrub,frac_grass,frac_crop,frac_built,frac_bare,frac_water\n")
        for typ, idv, vals in res_["diag"]:
            f.write(f"{typ},{idv}," + ",".join(f"{v:.5g}" for v in vals) + "\n")
    valid = res_["valid"]
    for name, arr in res_["grids"].items():
        a = np.where(valid, arr, np.nan).astype(np.float32)
        a = np.where(np.isnan(a), np.float32(-9999.0), a)
        _write_tif(out_dir / f"{name}.tif", a, grid, epsg, nodata=-9999.0)
    log_("  raster K_factor, C_factor, LS_factor, slope_pct scritti")


def run_sed_prepare(project, allow_download: bool = False, log: Callable = _noop,
                    should_cancel: Callable[[], bool] = lambda: False, sources: dict | None = None,
                    copy_to_run: bool = True, epsg: int | None = None) -> dict:
    """Calcola i fattori MUSLE del progetto.

    Scrive in `input/`: `sed_par_node.csv`, `sed_par_link.csv`, `sed_zonal_diagnostics.csv`, i raster dei fattori e la
    cache `cache_v2/`. Con `copy_to_run` copia i due CSV in `run/` (backup `.bak` se esistevano).
    `sources`: raster locali al posto dei download, chiavi come i nomi di cache (`worldcover_grid`, `sand_0-5cm`, ...).
    """
    log_ = log
    sources = sources or {}
    run_dir, out_dir = project.run_dir, project.input_dir
    epsg = int(epsg or project.settings.get("epsg", 25833))
    gu_path = run_dir / "gu.asc"
    if not gu_path.is_file():
        raise SedPrepError("Manca gu.asc nella cartella di run: eseguire prima GU (nodi, link e versanti).")
    log_("Lettura della griglia da gu.asc")
    gu, grid = read_asc(gu_path)
    valid = ~np.isnan(gu)
    if not valid.any():
        raise SedPrepError("gu.asc non contiene celle valide.")
    log_(f"  {grid.nx} x {grid.ny} celle di {grid.res} m, celle valide = {int(valid.sum())}")

    links = _read_csv(run_dir / "link_valori.csv") if (run_dir / "link_valori.csv").is_file() else None
    nodes = _read_csv(run_dir / "node_valori.csv") if (run_dir / "node_valori.csv").is_file() else None
    if links is not None:
        link_ids = [int(r["id_link"]) for r in links]
        link_len = {int(r["id_link"]): float(r["length_m"]) for r in links}
    else:
        link_ids = sorted({int(-v) for v in np.unique(gu[valid]) if v < 0})
        link_len = None
    node_ids = [int(r["id_node"]) for r in nodes] if nodes is not None else sorted(
        {int(v) for v in np.unique(gu[valid]) if v > 0})

    cache = cache_dir_for(project)
    cache.mkdir(parents=True, exist_ok=True)
    log_("DTM e pendenza")
    z = _read_dtm(run_dir, grid, epsg, log_)
    log_("Copertura del suolo (ESA WorldCover 2021)")
    lc = _layer("worldcover_grid", cache, grid, epsg, allow_download, sources, log_, should_cancel)
    log_("Suolo (SoilGrids 2.0)")
    soil = {}
    for var in SOIL_VARS:
        acc = np.zeros((grid.ny, grid.nx))
        wsum = 0.0
        for depth, w in DEPTHS.items():
            a = _layer(f"{var}_{depth}", cache, grid, epsg, allow_download, sources, log_, should_cancel).astype(np.float64)
            a[a < -9000] = np.nan
            acc += w * a
            wsum += w
        soil[var] = acc / wsum
    log_("Calcolo dei fattori")
    res_ = compute_factors(gu, grid.res, z, lc, soil, link_len, node_ids, link_ids, log_)
    _write_outputs(out_dir, res_, grid, epsg, log_)
    if copy_to_run:
        for fname in ("sed_par_node.csv", "sed_par_link.csv"):
            dst = run_dir / fname
            bak = backup_file(dst)
            if bak:
                log_(f"  copia di sicurezza: {bak.name}")
            shutil.copy2(out_dir / fname, dst)
    return {"summary": f"Fattori MUSLE: {len(res_['node'])} nodi, {len(res_['link'])} link.",
            "n_nodes": len(res_["node"]), "n_links": len(res_["link"]), "result": res_}


if __name__ == "__main__":
    import sys
    from .project import Project
    logging.basicConfig(level=logging.INFO)
    proj = Project.open(sys.argv[1])
    out = run_sed_prepare(proj, allow_download="--online" in sys.argv)
    log.info(out["summary"])
