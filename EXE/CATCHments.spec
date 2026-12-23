# -*- mode: python ; coding: utf-8 -*-
# Specifica PyInstaller per CATCHments (Windows e Linux). Uso: pyinstaller CATCHments.spec --noconfirm
import sys
from pathlib import Path

root = Path(SPECPATH)
tag = "win64" if sys.platform.startswith("win") else "linux64"

from PyInstaller.utils.hooks import collect_data_files, collect_submodules

datas = collect_data_files("rasterio")
datas.append((str(root / "assets" / "logo"), "assets/logo"))
bindir = root / "bin" / tag
if bindir.is_dir():
    datas.append((str(bindir), f"bin/{tag}"))
ex = root / "build_assets" / "example"
if ex.is_dir():
    datas.append((str(ex), "example"))
for pdf in ("CATCHments_Manuale_IT.pdf", "CATCHments_Manual_EN.pdf"):
    p = root / "build_assets" / pdf
    if p.is_file():
        datas.append((str(p), "manual"))

a = Analysis(
    ["CATCHments.py"],
    pathex=[str(root)],
    datas=datas,
    hiddenimports=collect_submodules("rasterio") + ["shapefile"],
    excludes=["tkinter", "PyQt5", "PyQt6", "PySide2", "IPython", "pytest"],
)
pyz = PYZ(a.pure)
exe = EXE(
    pyz, a.scripts, [],
    exclude_binaries=True,
    name="CATCHments",
    console=bool(__import__("os").environ.get("CATCHMENTS_CONSOLE")),  # CATCHMENTS_CONSOLE=1 per il debug
    icon=str(root / "assets" / "catchments.ico"),
)
coll = COLLECT(exe, a.binaries, a.datas, name="CATCHments")
