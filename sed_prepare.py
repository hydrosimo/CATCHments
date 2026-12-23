"""
sed_prepare.py - MUSLE factors per node and link for the DHM sediment module

Builds the files read by sf_sed:  sed_par_node.csv, sed_par_link.csv  (id,K,LS,C,P)

Inputs (run folder of the DHM, read only):
    gu.asc          raster of the geomorphic units: value > 0 = id_node, value < 0 = -id_link
    link_valori.csv id_link;...;length_m;...;area_curve_m2
    node_valori.csv id_node;...;area_curve_m2
    dtm.asc         DTM on the same grid (used for the slope)

Open data used (downloaded on the fly, only the needed window, then cached):
    SoilGrids 2.0 (ISRIC)  sand, silt, clay, soc, 0-5 and 5-15 cm  -> K (EPIC/Williams)
    ESA WorldCover 2021    land cover -> C (class table below)

K is in SWAT units (numerically equal to the US customary K, 0.1-0.5).
LS: RUSLE (McCool), per cell, with the hillslope length of the element.
P = 1 (no information on support practices).

Run with the QGIS python (GDAL + numpy), for example:
    python -I sed_prepare.py <run_dir> <out_dir>
"""

import csv
import os
import sys

import numpy as np
from osgeo import gdal, osr

gdal.UseExceptions()

# ---------------------------------------------------------------- parameters
EPSG = 25833
# C factor per ESA WorldCover class. Source / status of each value:
#   10 tree cover      0.0012  Panagos et al. 2015, mean of forests (0.00116)
#   20 shrubland       0.05    ASSUMPTION, around the mean of non-arable lands (0.054)
#   30 grassland       0.08    ASSUMPTION, inside the pasture range 0.05-0.15
#   40 cropland        0.23    Panagos et al. 2015, mean of arable lands (0.233)
#   50 built-up        0.001   ASSUMPTION (impervious, no hillslope production)
#   60 bare / sparse   0.265   Panagos et al. 2015, mean of sparsely vegetated areas
#   80 water           0.0     no production
#   90 wetland         0.01    ASSUMPTION
C_TABLE = {10: 0.0012, 20: 0.05, 30: 0.08, 40: 0.23, 50: 0.001,
           60: 0.265, 70: 0.0, 80: 0.0, 90: 0.01, 95: 0.01, 100: 0.05}
C_DEFAULT = 0.10
P_FACTOR = 1.0

SLOPE_CAP_PCT = 60.0         # cap of the slope used for LS
LAMBDA_MIN, LAMBDA_MAX = 25.0, 150.0   # RUSLE is not valid for slope lengths much above 100-150 m

# Multiplier applied to K. EPIC/Williams tends to underestimate K of fine textured soils;
# keep 1.0 for the raw value and change it only on the basis of a calibration or of
# a comparison with the ESDAC K map (Panagos et al. 2014).
K_SCALE = 1.0

WC_URL = ("/vsicurl/https://esa-worldcover.s3.eu-central-1.amazonaws.com/v200/2021/map/"
          "ESA_WorldCover_10m_2021_v200_{tile}_Map.tif")
SG_URL = "/vsicurl/https://files.isric.org/soilgrids/latest/data/{var}/{var}_{depth}_mean.vrt"
DEPTHS = {"0-5cm": 5.0, "5-15cm": 10.0}      # layer thickness, cm (weights)


# ---------------------------------------------------------------- helpers
def read_grid(gu_path):
    ds = gdal.Open(gu_path)
    gt = (ds.GetGeoTransform())
    nx, ny = ds.RasterXSize, ds.RasterYSize
    a = ds.GetRasterBand(1).ReadAsArray().astype(np.float64)
    nd = ds.GetRasterBand(1).GetNoDataValue()
    a[a == nd] = np.nan
    xmin, xmax = gt[0], gt[0] + nx * gt[1]
    ymax, ymin = gt[3], gt[3] + ny * gt[5]
    return a, (xmin, ymin, xmax, ymax), gt[1], nx, ny


def read_band(path):
    ds = gdal.Open(path)          # keep a reference to the dataset while reading
    arr = ds.GetRasterBand(1).ReadAsArray()
    ds = None
    return arr


def warp_to_grid(src, dst_path, bounds, res, nx, ny, resample, dtype, tag, src_srs=None):
    """Warp src on the model grid; cached as GeoTIFF."""
    if os.path.exists(dst_path):
        print(f"  [cache] {tag}")
        return read_band(dst_path)
    print(f"  [download/warp] {tag} ...", flush=True)
    kw = {}
    if src_srs:
        kw["srcSRS"] = src_srs
    opts = gdal.WarpOptions(format="GTiff", outputBounds=bounds, xRes=res, yRes=res,
                            dstSRS=f"EPSG:{EPSG}", resampleAlg=resample, outputType=dtype,
                            creationOptions=["COMPRESS=DEFLATE"],
                            warpOptions=["NUM_THREADS=ALL_CPUS"], **kw)
    out = gdal.Warp(dst_path, src, options=opts)
    out = None                    # flush and close the output
    return read_band(dst_path)


def slope_horn(z, dx):
    """Slope (tan) with the Horn method; NaN where the stencil is incomplete."""
    zp = np.pad(z, 1, mode="constant", constant_values=np.nan)
    z1, z2, z3 = zp[:-2, :-2], zp[:-2, 1:-1], zp[:-2, 2:]
    z4, z6 = zp[1:-1, :-2], zp[1:-1, 2:]
    z7, z8, z9 = zp[2:, :-2], zp[2:, 1:-1], zp[2:, 2:]
    dzdx = ((z3 + 2 * z6 + z9) - (z1 + 2 * z4 + z7)) / (8 * dx)
    dzdy = ((z7 + 2 * z8 + z9) - (z1 + 2 * z2 + z3)) / (8 * dx)
    return np.hypot(dzdx, dzdy)


def k_epic(sand, silt, clay, oc):
    """Williams (EPIC) erodibility, as in SWAT: US customary units. Inputs in %."""
    fcsand = 0.2 + 0.3 * np.exp(-0.256 * sand * (1.0 - silt / 100.0))
    fclsi = (silt / np.maximum(clay + silt, 1e-6)) ** 0.3
    forgc = 1.0 - 0.25 * oc / (oc + np.exp(3.72 - 2.95 * oc))
    s = 1.0 - sand / 100.0
    fhisand = 1.0 - 0.7 * s / (s + np.exp(-5.51 + 22.9 * s))
    return fcsand * fclsi * forgc * fhisand


def rusle_ls(slope_pct, lam):
    s = np.minimum(slope_pct, SLOPE_CAP_PCT) / 100.0
    st = np.sin(np.arctan(s))
    beta = (st / 0.0896) / (3.0 * st ** 0.8 + 0.56)
    m = beta / (1.0 + beta)
    L = (lam / 22.13) ** m
    S = np.where(s < 0.09, 10.8 * st + 0.03, 16.8 * st - 0.50)
    return L * np.maximum(S, 0.05)


def read_csv(path):
    with open(path, encoding="utf-8-sig") as f:
        return list(csv.DictReader(f, delimiter=";"))


def save_tif(path, arr, bounds, res, nodata=-9999.0):
    drv = gdal.GetDriverByName("GTiff")
    ny, nx = arr.shape
    ds = drv.Create(path, nx, ny, 1, gdal.GDT_Float32, ["COMPRESS=DEFLATE"])
    ds.SetGeoTransform((bounds[0], res, 0, bounds[3], 0, -res))
    srs = osr.SpatialReference()
    srs.ImportFromEPSG(EPSG)
    ds.SetProjection(srs.ExportToWkt())
    b = ds.GetRasterBand(1)
    b.SetNoDataValue(nodata)
    b.WriteArray(np.where(np.isnan(arr), nodata, arr).astype(np.float32))
    ds.FlushCache()


# ---------------------------------------------------------------- main
def main(run_dir, out_dir):
    os.makedirs(out_dir, exist_ok=True)
    cache = os.path.join(out_dir, "cache_v2")
    os.makedirs(cache, exist_ok=True)

    print("reading grid from gu.asc")
    gu, bounds, res, nx, ny = read_grid(os.path.join(run_dir, "gu.asc"))
    valid = ~np.isnan(gu)
    print(f"  {nx} x {ny} cells of {res} m, valid cells = {valid.sum()}")

    links = read_csv(os.path.join(run_dir, "link_valori.csv"))
    nodes = read_csv(os.path.join(run_dir, "node_valori.csv"))

    # ---- DTM and slope
    print("DTM and slope")
    dtm_path = os.path.join(run_dir, "dtm.asc")
    z = warp_to_grid(dtm_path, os.path.join(cache, "dtm_grid.tif"), bounds, res, nx, ny,
                     "bilinear", gdal.GDT_Float32, "dtm", src_srs=f"EPSG:{EPSG}").astype(np.float64)
    z[z < -1000] = np.nan
    slope_pct = slope_horn(z, res) * 100.0

    # ---- land cover -> C
    print("land cover (ESA WorldCover 2021)")
    lc = warp_to_grid(WC_URL.format(tile="N39E015"), os.path.join(cache, "worldcover_grid.tif"),
                      bounds, res, nx, ny, "mode", gdal.GDT_Byte, "worldcover")
    Cgrid = np.full(lc.shape, C_DEFAULT)
    for k, v in C_TABLE.items():
        Cgrid[lc == k] = v

    # ---- soil -> K
    print("soil (SoilGrids 2.0)")
    soil = {}
    for var in ("sand", "silt", "clay", "soc"):
        acc = np.zeros((ny, nx))
        wsum = 0.0
        for depth, w in DEPTHS.items():
            a = warp_to_grid(SG_URL.format(var=var, depth=depth),
                             os.path.join(cache, f"{var}_{depth}.tif"),
                             bounds, res, nx, ny, "bilinear", gdal.GDT_Float32,
                             f"{var} {depth}").astype(np.float64)
            a[a < -9000] = np.nan
            acc += w * a
            wsum += w
        soil[var] = acc / wsum
    sand = soil["sand"] / 10.0          # g/kg -> %
    silt = soil["silt"] / 10.0
    clay = soil["clay"] / 10.0
    oc = soil["soc"] / 100.0            # dg/kg -> %
    Kgrid = K_SCALE * k_epic(sand, silt, clay, oc)

    # ---- element ids, area, slope length
    idx = np.full(gu.shape, -1, dtype=np.int64)
    off = int(-np.nanmin(gu))                       # shift to have non-negative indices
    idx[valid] = (gu[valid] + off).astype(np.int64)
    nbin = int(np.nanmax(gu)) + off + 1

    cell = res * res
    count = np.bincount(idx[valid], minlength=nbin)
    L_by_link = {int(r["id_link"]): float(r["length_m"]) for r in links}
    sum_len = sum(L_by_link.values())
    tot_area = valid.sum() * cell
    Dd = sum_len / tot_area                          # drainage density, 1/m
    lam_node = float(np.clip(1.0 / (2.0 * Dd), LAMBDA_MIN, LAMBDA_MAX))
    print(f"  drainage density = {Dd * 1000:.2f} km/km2, node slope length = {lam_node:.0f} m")

    lam_el = np.full(nbin, lam_node)
    for i_link, L in L_by_link.items():
        i = -i_link + off
        if 0 <= i < nbin and count[i] > 0:
            lam_el[i] = np.clip(count[i] * cell / (2.0 * L), LAMBDA_MIN, LAMBDA_MAX)

    lam_cell = np.where(valid, lam_el[np.where(valid, idx, 0)], np.nan)
    LSgrid = rusle_ls(slope_pct, lam_cell)

    # ---- zonal means
    def zmean(field):
        m = valid & ~np.isnan(field)
        s = np.bincount(idx[m], weights=field[m], minlength=nbin)
        n = np.bincount(idx[m], minlength=nbin)
        with np.errstate(invalid="ignore", divide="ignore"):
            return s / n, n

    K_el, nK = zmean(Kgrid)
    C_el, _ = zmean(Cgrid)
    LS_el, _ = zmean(LSgrid)
    sl_el, _ = zmean(slope_pct)
    sa_el, _ = zmean(sand)
    si_el, _ = zmean(silt)
    cl_el, _ = zmean(clay)
    oc_el, _ = zmean(oc)
    fr = {}
    for k in (10, 20, 30, 40, 50, 60, 80):
        fr[k], _ = zmean((lc == k).astype(np.float64))

    K_all = float(np.nanmean(Kgrid[valid]))
    C_all = float(np.nanmean(Cgrid[valid]))
    LS_all = float(np.nanmean(LSgrid[valid]))
    print(f"  basin means: K = {K_all:.3f} (US units, SI = {K_all * 0.1317:.4f}), "
          f"C = {C_all:.3f}, LS = {LS_all:.2f}")

    # ---- output
    def write_par(path, rows, sign):
        n_ok = 0
        with open(path, "w", newline="") as f:
            f.write("id,K,LS,C,P\n")
            for r in rows:
                idv = int(r["id_link" if sign < 0 else "id_node"])
                i = sign * idv + off
                if not (0 <= i < nbin) or count[i] == 0 or np.isnan(K_el[i]):
                    continue
                f.write(f"{idv},{K_el[i]:.5f},{LS_el[i]:.5f},{C_el[i]:.6f},{P_FACTOR:.3f}\n")
                n_ok += 1
        print(f"  {path}: {n_ok} elements")

    write_par(os.path.join(out_dir, "sed_par_link.csv"), links, -1)
    write_par(os.path.join(out_dir, "sed_par_node.csv"), nodes, +1)

    diag = os.path.join(out_dir, "sed_zonal_diagnostics.csv")
    with open(diag, "w", newline="") as f:
        f.write("type,id,area_m2,slope_len_m,slope_pct,sand_pct,silt_pct,clay_pct,oc_pct,"
                "K_us,LS,C,frac_tree,frac_shrub,frac_grass,frac_crop,frac_built,frac_bare,frac_water\n")
        for typ, rows, sign, key in (("link", links, -1, "id_link"), ("node", nodes, 1, "id_node")):
            for r in rows:
                idv = int(r[key])
                i = sign * idv + off
                if not (0 <= i < nbin) or count[i] == 0:
                    continue
                vals = [count[i] * cell, lam_el[i], sl_el[i], sa_el[i], si_el[i], cl_el[i],
                        oc_el[i], K_el[i], LS_el[i], C_el[i]] + [fr[k][i] for k in (10, 20, 30, 40, 50, 60, 80)]
                f.write(f"{typ},{idv}," + ",".join(f"{v:.5g}" for v in vals) + "\n")
    print(f"  {diag}")

    for name, arr in (("K_factor.tif", Kgrid), ("C_factor.tif", Cgrid),
                      ("LS_factor.tif", LSgrid), ("slope_pct.tif", slope_pct)):
        a = np.where(valid, arr, np.nan)
        save_tif(os.path.join(out_dir, name), a, bounds, res)
    print("rasters K_factor.tif, C_factor.tif, LS_factor.tif, slope_pct.tif written")


if __name__ == "__main__":
    if len(sys.argv) != 3:
        print(__doc__)
        sys.exit(1)
    main(sys.argv[1], sys.argv[2])
