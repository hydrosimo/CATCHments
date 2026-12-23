@echo off
rem ============================================================================
rem  CATCHments - creazione dell'applicazione per Windows.
rem  Prerequisiti: Python 3.14 (o 3.11+) con "pip install -r requirements.txt".
rem  Uso:  build_windows.bat [percorso\python.exe]
rem  Risultato: dist\CATCHments\CATCHments.exe  (cartella autonoma, copiabile ovunque)
rem ============================================================================
setlocal
cd /d "%~dp0"
set "PY=%~1"
if "%PY%"=="" set "PY=python"

rem Progetto dimostrativo ridotto e manuali inclusi nel pacchetto
if exist build_assets rmdir /s /q build_assets
mkdir build_assets\example
robocopy "example\run" "build_assets\example\run" /E /XF *.exe *.log /NFL /NDL /NJH /NJS >nul
robocopy "example\input" "build_assets\example\input" *.csv /NFL /NDL /NJH /NJS >nul
if exist "..\manual\CATCHments_Manual_EN.pdf"  copy /y "..\manual\CATCHments_Manual_EN.pdf"  build_assets >nul

"%PY%" -m PyInstaller CATCHments.spec --noconfirm --clean
if errorlevel 1 (echo ERRORE nella creazione & exit /b 1)
copy /y GUIDA_UTENTE.md dist\CATCHments\ >nul
echo.
echo Creato: %~dp0dist\CATCHments\CATCHments.exe
endlocal
