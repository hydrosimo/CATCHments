# CATCHments demonstration project (synthetic data)

Fully synthetic example: no real catchment, place, coordinate system or measurement is involved.

- Synthetic DTM: 300 x 250 cells, 50 m resolution (15.0 x 12.5 km), dendritic drainage towards one outlet,
  local arbitrary Cartesian coordinates (metres, no real-world CRS).
- Synthetic storm: 72 hourly intervals, bell-shaped hyetograph (peak 20 mm/h, total about 149 mm); remaining
  meteorological variables are synthetic smooth series.
- Parameters: uniform default values (no soil, geometry or moisture estimation from external data).
- Results of the whole chain (LANDMARK, GU, meteo_gen, par_gen, rg, sf, sf_sed) are in `run/`;
  `input/` holds the DTM (ESRI ASCII) and the synthetic MUSLE factor tables.

The executables are not included: they are taken from the application `bin` folder.
