@echo off
rem ============================================================================
rem  Compilazione dei manuali CATCHments (italiano e inglese) con MiKTeX.
rem  Uso:   compila.bat            compila entrambi
rem         compila.bat ita        solo l'edizione italiana
rem         compila.bat eng        solo l'edizione inglese
rem  Richiede pdflatex e bibtex nel PATH (MiKTeX o TeX Live). Non serve perl.
rem  I PDF risultanti sono in ita\build e eng\build.
rem ============================================================================
setlocal
set "MIKTEX=%LOCALAPPDATA%\Programs\MiKTeX\miktex\bin\x64"
if exist "%MIKTEX%\pdflatex.exe" set "PATH=%MIKTEX%;%PATH%"

if "%1"=="" goto both
if /i "%1"=="ita" goto ita
if /i "%1"=="eng" goto eng
goto both

:both
call :build ita CATCHments_manuale
call :build eng CATCHments_manual
goto end

:ita
call :build ita CATCHments_manuale
goto end

:eng
call :build eng CATCHments_manual
goto end

:build
pushd "%~dp0%1"
if not exist build mkdir build
pdflatex -interaction=nonstopmode --enable-installer -output-directory=build %2.tex
bibtex build\%2
pdflatex -interaction=nonstopmode -output-directory=build %2.tex
pdflatex -interaction=nonstopmode -output-directory=build %2.tex
echo.
echo Creato: %~dp0%1\build\%2.pdf
popd
exit /b 0

:end
endlocal
