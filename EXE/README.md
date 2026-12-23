# CATCHments - applicazione con interfaccia grafica

Interfaccia (PySide6/Qt) con GIS integrato per la catena Fortran di CATCHments: idrologia e trasporto solido.
Guida per l'utente: `GUIDA_UTENTE.md`. Specifica interna: `SPEC.md`.

## Uso
- **Windows (pacchetto pronto):** `dist\CATCHments\CATCHments.exe` (la cartella `dist\CATCHments` e' autonoma e si puo' copiare).
  Verifica del pacchetto: `CATCHments.exe --selftest` (scrive l'esito in `%TEMP%\catchments_selftest.txt`).
- **Da sorgente:** `pip install -r requirements.txt` e `python CATCHments.py` (oppure `python -m catchments_app`).
- **Test:** `QT_QPA_PLATFORM=offscreen python -m pytest tests`.

## Ricostruire il pacchetto
- Windows: `build_windows.bat [percorso\python.exe]` (PyInstaller; `CATCHMENTS_CONSOLE=1` per un build con console di debug).
- Linux: `build_linux.sh` — **non provato** (sviluppo su Windows). Richiede di compilare i Fortran con gfortran in `bin/linux64`
  e di adattare i percorsi `meteo\...` (barra rovesciata) in `meteo_gen`/`load_met`.

## Struttura
`catchments_app/core` (progetto, passi, runner, input), `data` (lettori binari, risultati), `gis` (mappa), `ui` (finestre).
Gli eseguibili Fortran sono in `bin/win64` (copie di quelli compilati in `sgwf-v3`, `gu-v9`, `landmark/v3.5`):
vanno rigenerati e ricopiati se si ricompila il codice. L'applicazione non modifica mai i sorgenti Fortran.
