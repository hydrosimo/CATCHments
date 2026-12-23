# CATCHments GUI - specifica di sviluppo (documento interno)

Applicazione desktop (Windows + Linux) che comanda la catena Fortran di CATCHments, con GIS integrato.
Python 3.14, PySide6 (Qt), numpy, matplotlib, pyshp, rasterio, requests. Interfaccia in ITALIANO
(con struttura i18n semplice: tutte le stringhe visibili passano da `tr()` di `catchments_app/i18n.py`).

REGOLE GENERALI
- I programmi Fortran e i file di input dell'utente NON vengono mai modificati dal codice sorgente della GUI:
  la GUI li lancia in una cartella di run e scrive/legge i file di quella cartella.
- Nessuna sovrascrittura silenziosa di file dell'utente: prima di sovrascrivere un file di input esistente la GUI
  chiede conferma o ne salva una copia `.bak`.
- Tutti i percorsi con `pathlib.Path`; nessun separatore hard-coded; funziona sia da sorgente sia congelato (PyInstaller).
- Nessuna dipendenza da QGIS. Nessun codice che richieda permessi di amministratore.
- Ogni modulo ha un blocco `if __name__ == "__main__":` o test in `tests/` eseguibile senza GUI (offscreen).

STRUTTURA (cartella `EXE/`)
```
EXE/
  catchments_app/
    __init__.py  __main__.py  i18n.py  paths.py
    core/   dat_io.py  schemas.py  project.py  steps.py  runner.py  prepare.py
    data/   binio.py  network.py  results.py  geo.py
    gis/    mapview.py  layers.py
    ui/     mainwindow.py  pages_*.py  plots.py  widgets.py  style.py
  bin/win64/*.exe   bin/linux64/*   (eseguibili Fortran)
  tests/
  build_windows.bat  build_linux.sh  CATCHments.spec
  requirements.txt  README.md  GUIDA_UTENTE.md
  projects/        (area di lavoro predefinita)
```

## core
`paths.py`: `app_dir()`, `bin_dir()` (cerca `bin/<win64|linux64>` accanto al pacchetto o in `sys._MEIPASS`),
`exe_path(name)->Path|None` (aggiunge `.exe` su Windows), `default_projects_dir()` = `<app_dir>/projects`.

`dat_io.py` (parser dei file `chiave = valore` con commenti, righe di trattini, `!`):
```python
class DatFile:
    path: Path
    lines: list[str]                      # righe originali, preservate (anche commenti e ordine)
    def items(self) -> list[Item]         # Item(label:str, value:str, line:int, section:str)
    def get(self, label_prefix, default=None) -> str|None    # prima riga che inizia con il prefisso (ignora maiuscole/spazi)
    def get_float(self, prefix, default=None) / get_int(...)
    def set(self, label_prefix, value) -> bool               # cambia solo il valore, preserva etichetta, allineamento e commenti
    def save(self, path=None, backup=True)
def read_dat(path) -> DatFile
```
Il valore e' dopo l'ULTIMO `=` della riga (come fanno `get_txt` e `read_sed.m`).
Attenzione: `input_sed.dat` non ammette `=` nei commenti. Codifica: leggere con `errors="replace"`, riscrivere con la stessa codifica.

`schemas.py`: per ciascun file di input (`input_dhm.dat`, `constant_mph.dat`, `input_sed.dat`, `input_theta.dat`,
`input_rk1.dat`, `input_geom.dat`, `input_lm.dat`, `dam_siting.dat`, `hand.dat`) un elenco di `Param(key_prefix, label_it,
unit, kind, default, vmin, vmax, help_it, group, advanced)` usato per costruire i moduli di modifica.
Le descrizioni vengono dai commenti dei file di esempio e dal manuale `CATCHments/manual/ita`. I parametri non presenti
nello schema restano editabili in una tabella "avanzata" generica.

`project.py`:
```python
class Project:
    folder: Path; name: str
    input_dir, run_dir, results_dir: Path    # <folder>/input, <folder>/run, <folder>/results
    settings: dict                            # salvato in <folder>/project.catchments.json
    @classmethod create(cls, folder, name, template="empty"|"demo")
    @classmethod open(cls, folder)
    def save(self)
    def step_status(self, step_id) -> "missing"|"ready"|"stale"|"done"|"error"
```
`steps.py` — la catena (id, nome italiano, eseguibile, gruppo, file letti, file scritti, dipendenze, flag online):
gruppo `prep`: `landmark`, `gu`; gruppo `hydro`: `meteo_gen`, `rk1_gen`(online, opz.), `geom_gen`(online, opz.), `theta_gen`(online, opz.),
`par_gen`, `rg`, `sf`; gruppo `sed`: `sed_prepare` (fattori MUSLE, implementato in Python nativo in `core/sedprep.py`,
a partire da `CATCHments/sed_prepare.py`), `sf_sed`.
Regole di rilancio dalla tabella §6 di `CATCHments/SCHEMA_CODICE.txt`; "stale" = un input piu' recente dell'output.

`runner.py`: `PipelineRunner(QObject)` con segnali `log(str, level)`, `step_started(id)`, `step_finished(id, exit_code)`,
`progress(done, total)`, `finished(ok)`. `run(project, step_ids)`; usa `QProcess` con `cwd=project.run_dir`; annulla con `cancel()`;
controlla prima l'esistenza di input ed eseguibile e dice chiaramente cosa manca; salva il log in `run/catchments_run.log`.
Se un passo fallisce, la catena si ferma e il messaggio spiega che cosa guardare.

`prepare.py`: `import_dtm(project, src_path)` (GeoTIFF/ASC -> `dtm.dat` nel formato letto da LANDMARK `load_data.f90`,
header `input_lm.dat`, header di `input_dhm.dat`); `import_meteo_csv(project, csv_path, mapping)` (serie -> `meteo/<var>/input_dhm/<var>.dat`
nel formato letto da `meteo_gen`); `outlet_from_point(project, x, y)` (imposta sezione di chiusura `rs_x`, `rs_y` e l'id del canale principale).

## data
`binio.py`: lettori dei binari (little endian, `int64` e `double` come in `matlab/dhm_bin_v2.m` e `matlab/read_sed.m`):
`read_node_bin`, `read_link_bin` (topologia e geometria), `read_flow(run_dir, kind)`, `read_runoff`, `read_iuh`, `read_sed`.
Valori letti per etichetta da `input_dhm.dat` (non per posizione).
`network.py`: `Network` con `nodes`, `links` (id, coordinate polilinea da `thalweg_pnt_gu.bin`/`link.shp`, id_start, id_end, lunghezza, pendenza),
`link_geometry_wkt/arrays` pronti per la mappa, `outlet_node`.
`results.py`: `RunResults(run_dir)` con `time_axis`, `outlet_discharge()`, `link_peak_Q()`, `link_series(id, var)`, `node_series`,
`sediment_summary_tables()`, `net_bed_change_per_link()`, `export_csv(path, ...)`, `has_sediment`.
`geo.py`: lettura raster (rasterio, fallback ASC puro), ombreggiatura (hillshade), CRS, estensione, campionamento.

## gis
`mapview.py`: `MapView(QWidget)`: canvas con pan (trascinamento), zoom (rotella, riquadro), coordinate sotto il cursore,
scala grafica, freccia nord, rosa dei layer; layer raster (DTM con ombreggiatura + rampa colori, ASC/TIFF), layer vettoriali (shapefile
linee/punti/poligoni, reticolo dei link con colore/spessore da un attributo), selezione per click di link/nodo con segnale
`element_clicked(kind, id)`, strumento "imposta chiusura" con segnale `point_picked(x, y)`, esporta PNG, legenda e barra colori.
Nessuna dipendenza da QGIS o da servizi di mappa online; sfondo opzionale `dhm_basemap` (immagine georiferita) se presente.
`layers.py`: classi `RasterLayer`, `VectorLayer`, `NetworkLayer` con stile, visibilita', ordine; pannello elenco layer con checkbox.

## ui
Finestra principale in stile HEC-RAS: barra menu (File, Progetto, Idrologia, Sedimento, Risultati, Strumenti, Aiuto),
barra strumenti con i due pulsanti distinti **IDROLOGIA** e **SEDIMENTO** (il secondo include sempre il primo se mancano
risultati idrologici aggiornati, previa domanda), albero del progetto a sinistra, mappa GIS al centro, pannello proprieta'/parametri a destra,
console del run e barra di avanzamento in basso, schede dei risultati (idrogrammi, sedimentogrammi, profili, tabelle).
Procedura guidata "Nuovo progetto" (DTM -> chiusura -> meteo -> parametri -> run).

## Convenzioni di codice
Tipizzazione leggera, docstring brevi in italiano, nessun `print` (usare `logging`), eccezioni con messaggi comprensibili per l'utente.
