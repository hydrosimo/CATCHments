<p align="center">
  <img src="logo/CATCHments_logo.png" alt="CATCHments" width="420">
</p>

# CATCHments

Distributed hydrological model (Muskingum–Cunge routing), geomorphic terrain analysis and
flood-event sediment transport at catchment scale.

## Computational chain

`LANDMARK` (terrain analysis) → `GU` (geomorphic units) → `meteo_gen` (forcing) →
`rk1_gen` / `geom_gen` / `theta_gen` (parameter estimation) → `par_gen` → `rg` (runoff generation) →
`sf` (routing) / `sf_sed` (routing with sediment transport).

## Repository layout

| Folder | Content |
|---|---|
| `sgwf-v3/` | Fortran sources: forcing, parameter estimation, runoff generation, routing, sediment transport |
| `gu-v9/` | Fortran sources: geomorphic units |
| `EXE/` | Desktop application (Python, PySide6/Qt) with integrated GIS; see `EXE/README.md` |
| `matlab/` | Post-processing scripts for the binary outputs |
| `manual/` | LaTeX sources of the reference manual (English) |
| `sed_prepare.py`, `dhm_basemap.py` | Input preparation helpers |

## Documentation

The reference manual (PDF) is published in the
[Releases](../../releases/latest) page. Appendix B describes how to compile every program
from source (Intel `ifx`) and how to use the graphical application.

## Binaries

Pre-built Windows executables (command-line programs and the graphical application) are attached
to each [release](../../releases/latest). Linux builds have not been tested.

## Quick start (application from source)

```
cd EXE
pip install -r requirements.txt
python CATCHments.py
```

## License

See `LICENSE`.
