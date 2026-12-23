"""Basemap for dhm_video.m: satellite image of the basin + basin mask.

    python -I dhm_basemap.py <run_dir> <out_png> [hybrid|satellite|esri] [pixel_m]

Reads <run_dir>/gu.asc (value > 0 = id_node, value < 0 = -id_link, 0 or nodata = outside)
and writes, in the same coordinate system of gu.asc:
    <out_png>          RGBA image; the alpha channel is the basin mask (255 inside, 0 outside)
    <out_png>.txt      xmin xmax ymin ymax of the image (m)
The image is larger than the basin (30 % each side) so that the video can frame it freely.
Nothing is written in <run_dir>. To be run with the Python of QGIS (GDAL + numpy).
"""
import os
import sys

import numpy as np
from osgeo import gdal, osr

gdal.UseExceptions()

SOURCES = {
    "hybrid": "https://mt1.google.com/vt/lyrs=y&amp;x=${x}&amp;y=${y}&amp;z=${z}",
    "satellite": "https://mt1.google.com/vt/lyrs=s&amp;x=${x}&amp;y=${y}&amp;z=${z}",
    "esri": "https://server.arcgisonline.com/ArcGIS/rest/services/World_Imagery/MapServer/tile/${z}/${y}/${x}",
}

WMS = """<GDAL_WMS>
  <Service name="TMS"><ServerUrl>%s</ServerUrl></Service>
  <DataWindow>
    <UpperLeftX>-20037508.34</UpperLeftX><UpperLeftY>20037508.34</UpperLeftY>
    <LowerRightX>20037508.34</LowerRightX><LowerRightY>-20037508.34</LowerRightY>
    <TileLevel>18</TileLevel><TileCountX>1</TileCountX><TileCountY>1</TileCountY>
    <YOrigin>top</YOrigin>
  </DataWindow>
  <Projection>EPSG:3857</Projection>
  <BlockSizeX>256</BlockSizeX><BlockSizeY>256</BlockSizeY>
  <BandsCount>3</BandsCount>
  <UserAgent>Mozilla/5.0 QGIS</UserAgent>
  <ZeroBlockHttpCodes>204,404</ZeroBlockHttpCodes>
</GDAL_WMS>"""


def main():
    run_dir, out_png = sys.argv[1], sys.argv[2]
    source = sys.argv[3] if len(sys.argv) > 3 else "hybrid"
    pix = float(sys.argv[4]) if len(sys.argv) > 4 else 12.0

    gu = gdal.Open(os.path.join(run_dir, "gu.asc"))
    gt = gu.GetGeoTransform()
    band = gu.GetRasterBand(1)
    a = band.ReadAsArray()
    nod = band.GetNoDataValue()
    mask = a != 0
    if nod is not None:
        mask &= a != nod
    rows = np.where(mask.any(axis=1))[0]
    cols = np.where(mask.any(axis=0))[0]
    xmin = gt[0] + cols[0] * gt[1]
    xmax = gt[0] + (cols[-1] + 1) * gt[1]
    ymax = gt[3] + rows[0] * gt[5]
    ymin = gt[3] + (rows[-1] + 1) * gt[5]
    print(f"bacino: x {xmin:.0f}-{xmax:.0f}  y {ymin:.0f}-{ymax:.0f}  area {mask.sum() * gt[1] * -gt[5] / 1e6:.1f} km2")

    pad = 0.30 * max(xmax - xmin, ymax - ymin)
    ext = [xmin - pad, ymin - pad, xmax + pad, ymax + pad]
    nx = int(round((ext[2] - ext[0]) / pix))
    ny = int(round((ext[3] - ext[1]) / pix))

    srs = osr.SpatialReference()
    prj = os.path.join(run_dir, "gu.prj")
    if os.path.exists(prj):
        srs.ImportFromWkt(open(prj).read())
    else:
        srs.ImportFromEPSG(25833)
    wkt = srs.ExportToWkt()

    # satellite image, reprojected on the grid of the basemap
    img = gdal.Warp("", WMS % SOURCES[source], format="MEM", dstSRS=wkt, outputBounds=ext,
                    width=nx, height=ny, resampleAlg="bilinear")
    rgb = img.ReadAsArray()[:3]

    # basin mask on the same grid
    mem = gdal.GetDriverByName("MEM").Create("", gu.RasterXSize, gu.RasterYSize, 1, gdal.GDT_Byte)
    mem.SetGeoTransform(gt)
    mem.SetProjection(wkt)
    mem.GetRasterBand(1).WriteArray(mask.astype(np.uint8) * 255)
    m = gdal.Warp("", mem, format="MEM", dstSRS=wkt, outputBounds=ext, width=nx, height=ny,
                  resampleAlg="near").ReadAsArray()

    out = gdal.GetDriverByName("MEM").Create("", nx, ny, 4, gdal.GDT_Byte)
    for i in range(3):
        out.GetRasterBand(i + 1).WriteArray(rgb[i])
    out.GetRasterBand(4).WriteArray(m)
    os.makedirs(os.path.dirname(os.path.abspath(out_png)), exist_ok=True)
    gdal.GetDriverByName("PNG").CreateCopy(out_png, out)
    with open(out_png + ".txt", "w") as f:
        f.write(f"{ext[0]:.3f} {ext[2]:.3f} {ext[1]:.3f} {ext[3]:.3f}\n")
    print(f"scritto {out_png}  ({nx} x {ny} px, {pix:g} m/px, {source})")


if __name__ == "__main__":
    main()
