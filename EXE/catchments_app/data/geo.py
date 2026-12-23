"""Lettura di raster (GeoTIFF/ASC), ombreggiatura, CRS, estensione, campionamento.

Usa rasterio se disponibile; per i file ASCII Esri esiste un lettore puro (fallback) che non
richiede rasterio. Il CRS e' opzionale (``None`` se non noto).
"""
from __future__ import annotations

import logging
import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import Optional, Tuple

import numpy as np

log = logging.getLogger(__name__)

try:  # rasterio e' opzionale per i file ASC
    import rasterio
    from rasterio.enums import Resampling
    HAVE_RASTERIO = True
except Exception:  # pragma: no cover
    rasterio = None
    HAVE_RASTERIO = False

__all__ = ["Raster", "read_raster", "read_asc", "hillshade", "sample", "extent_of", "HAVE_RASTERIO"]


@dataclass
class Raster:
    """Raster a una banda. ``data`` e' float con NaN dove manca il dato; la riga 0 e' il nord."""
    data: np.ndarray
    xmin: float                 # bordo sinistro
    ymax: float                 # bordo superiore
    dx: float
    dy: float                   # positivo (passo verticale)
    crs: Optional[str] = None   # "EPSG:xxxx", WKT o None
    nodata: Optional[float] = None
    path: Optional[Path] = None
    full_shape: Optional[Tuple[int, int]] = None   # dimensioni originali se letto sottocampionato

    @property
    def shape(self) -> Tuple[int, int]:
        return self.data.shape

    @property
    def extent(self) -> Tuple[float, float, float, float]:
        """(xmin, xmax, ymin, ymax) dei bordi, ordine di matplotlib ``imshow(extent=...)`` con origin='upper'."""
        return extent_of(self)

    @property
    def valid_range(self) -> Tuple[float, float]:
        v = self.data[np.isfinite(self.data)]
        return (float(v.min()), float(v.max())) if v.size else (float("nan"), float("nan"))

    def sample(self, x, y):
        return sample(self, x, y)

    def hillshade(self, azimuth: float = 315.0, altitude: float = 45.0, z_factor: float = 1.0) -> np.ndarray:
        return hillshade(self.data, self.dx, self.dy, azimuth, altitude, z_factor)


def extent_of(r: Raster) -> Tuple[float, float, float, float]:
    h, w = r.data.shape
    return (r.xmin, r.xmin + w * r.dx, r.ymax - h * r.dy, r.ymax)


# --------------------------------------------------------------------------- ASC
_ASC_KEYS = ("ncols", "nrows", "xllcorner", "yllcorner", "xllcenter", "yllcenter", "cellsize",
             "dx", "dy", "nodata_value")


def _read_prj(path: Path) -> Optional[str]:
    prj = path.with_suffix(".prj")
    if prj.is_file():
        txt = prj.read_text(errors="replace").strip()
        return txt or None
    return None


def read_asc(path: Path | str, crs: Optional[str] = None) -> Raster:
    """Lettore puro di ASCII grid Esri (anche con ``dx``/``dy`` separati)."""
    path = Path(path)
    if not path.is_file():
        raise FileNotFoundError(f"Raster non trovato: {path}")
    hdr = {}
    with open(path, "r", errors="replace") as fh:
        pos = 0
        while True:
            line = fh.readline()
            parts = line.split()
            if len(parts) == 2 and parts[0].lower() in _ASC_KEYS:
                hdr[parts[0].lower()] = float(parts[1].replace(",", "."))
                pos = fh.tell()
            else:
                break
        fh.seek(pos)
        body = fh.read()
    try:
        nc, nr = int(hdr["ncols"]), int(hdr["nrows"])
    except KeyError:
        raise ValueError(f"{path.name}: intestazione ASC non valida (ncols/nrows mancanti)")
    dx = hdr.get("dx", hdr.get("cellsize"))
    dy = hdr.get("dy", hdr.get("cellsize"))
    if dx is None:
        raise ValueError(f"{path.name}: cellsize mancante")
    arr = np.array(body.split(), dtype=np.float64)
    if arr.size != nc * nr:
        raise ValueError(f"{path.name}: {arr.size} valori, attesi {nc * nr}")
    arr = arr.reshape(nr, nc)
    nd = hdr.get("nodata_value", -9999.0)
    arr[arr == nd] = np.nan
    if "xllcorner" in hdr:
        xmin = hdr["xllcorner"]
    else:
        xmin = hdr.get("xllcenter", 0.0) - dx / 2
    if "yllcorner" in hdr:
        ymin = hdr["yllcorner"]
    else:
        ymin = hdr.get("yllcenter", 0.0) - dy / 2
    return Raster(arr, xmin, ymin + nr * dy, dx, dy, crs or _read_prj(path), nd, path)


# --------------------------------------------------------------------------- generico
def read_raster(path: Path | str, band: int = 1, max_pixels: Optional[int] = None,
                crs: Optional[str] = None) -> Raster:
    """Legge un raster (GeoTIFF, ASC...). ``max_pixels`` sottocampiona (per la visualizzazione).

    Il CRS del file ha la precedenza; ``crs`` e' usato solo se il file non ne ha uno.
    """
    path = Path(path)
    if not path.is_file():
        raise FileNotFoundError(f"Raster non trovato: {path}")
    if path.suffix.lower() in (".asc", ".txt") or not HAVE_RASTERIO:
        r = read_asc(path, crs)
        if max_pixels and r.data.size > max_pixels:
            step = int(np.ceil(np.sqrt(r.data.size / max_pixels)))
            r.full_shape = r.data.shape
            r.data = r.data[::step, ::step].copy()
            r.dx *= step
            r.dy *= step
        return r
    with rasterio.open(path) as ds:
        h, w = ds.height, ds.width
        shape = (h, w)
        if max_pixels and h * w > max_pixels:
            f = np.sqrt(max_pixels / (h * w))
            shape = (max(1, int(h * f)), max(1, int(w * f)))
            arr = ds.read(band, out_shape=shape, resampling=Resampling.nearest).astype(np.float64)
        else:
            arr = ds.read(band).astype(np.float64)
        nd = ds.nodata
        if nd is not None:
            arr[arr == nd] = np.nan
        arr[~np.isfinite(arr)] = np.nan
        t = ds.transform
        c = None
        if ds.crs is not None:
            try:
                e = ds.crs.to_epsg()
                c = f"EPSG:{e}" if e else ds.crs.to_wkt()
            except Exception:
                c = None
        return Raster(arr, t.c, t.f, abs(t.a) * w / shape[1], abs(t.e) * h / shape[0], c or crs, nd, path,
                      (h, w) if shape != (h, w) else None)


def hillshade(z: np.ndarray, dx: float, dy: float, azimuth: float = 315.0, altitude: float = 45.0,
              z_factor: float = 1.0) -> np.ndarray:
    """Ombreggiatura (0..1, NaN fuori dal dato) con il metodo di Horn. Azimut in gradi da nord, orario."""
    z = np.asarray(z, dtype=np.float64) * z_factor
    valid = np.isfinite(z)
    if not valid.any():
        return np.full(z.shape, np.nan)
    zf = np.where(valid, z, np.nanmean(z))
    p = np.pad(zf, 1, mode="edge")
    a, b, c = p[:-2, :-2], p[:-2, 1:-1], p[:-2, 2:]
    d, f = p[1:-1, :-2], p[1:-1, 2:]
    g, h, i = p[2:, :-2], p[2:, 1:-1], p[2:, 2:]
    dzdx = ((c + 2 * f + i) - (a + 2 * d + g)) / (8 * dx)
    dzdy = ((g + 2 * h + i) - (a + 2 * b + c)) / (8 * dy)   # riga 0 = nord: dz/dy verso sud
    slope = np.arctan(np.hypot(dzdx, dzdy))
    aspect = np.arctan2(dzdy, -dzdx)
    az = np.deg2rad(360.0 - azimuth + 90.0)
    alt = np.deg2rad(altitude)
    hs = np.sin(alt) * np.cos(slope) + np.cos(alt) * np.sin(slope) * np.cos(az - aspect)
    hs = np.clip(hs, 0.0, 1.0)
    hs[~valid] = np.nan
    return hs


def sample(r: Raster, x, y) -> np.ndarray:
    """Valore del raster nei punti (x, y) (cella contenente il punto); NaN fuori dal raster."""
    x = np.atleast_1d(np.asarray(x, dtype=float))
    y = np.atleast_1d(np.asarray(y, dtype=float))
    col = np.floor((x - r.xmin) / r.dx).astype(np.int64)
    row = np.floor((r.ymax - y) / r.dy).astype(np.int64)
    h, w = r.data.shape
    ok = (row >= 0) & (row < h) & (col >= 0) & (col < w)
    out = np.full(x.shape, np.nan)
    out[ok] = r.data[row[ok], col[ok]]
    return out
