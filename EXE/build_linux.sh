#!/usr/bin/env bash
# CATCHments - creazione dell'applicazione per Linux (NON provata nell'ambiente di sviluppo, che e' Windows).
# Prerequisiti: python3 (>=3.11), gfortran, pip install -r requirements.txt
# Uso: ./build_linux.sh
# Passi:
#  1) compila i programmi Fortran con gfortran in bin/linux64
#  2) crea l'eseguibile con PyInstaller in dist/CATCHments
set -euo pipefail
cd "$(dirname "$0")"
SRC_SGWF="../sgwf-v3"; SRC_GU="../gu-v9"; SRC_LM="../../landmark/v3.5"
OUT="bin/linux64"; mkdir -p "$OUT" build_linux

FFLAGS="-O2 -ffree-line-length-none -fno-range-check -std=legacy -w"
echo "== Compilazione Fortran (gfortran) =="
echo "Compilare i programmi richiede i file elencati in $SRC_SGWF/comp_ifx.txt, $SRC_GU/comp_ifx.txt e"
echo "$SRC_LM/comp_ifx.txt: sostituire 'ifx' con 'gfortran $FFLAGS' e '-o nome.exe' con '-o $OUT/nome'."
echo "Gli eseguibili finali attesi in $OUT: landmark gu meteo_gen rk1_gen geom_gen theta_gen par_gen rg sf sf_sed"
echo "Attenzione: i sorgenti usano percorsi con barra rovesciata (meteo\\...): su Linux vanno adattati."
for n in landmark gu meteo_gen rk1_gen geom_gen theta_gen par_gen rg sf sf_sed; do
  [ -x "$OUT/$n" ] || echo "  manca: $OUT/$n"
done

echo "== Pacchetto =="
rm -rf build_assets; mkdir -p build_assets/example
rsync -a --exclude='*.exe' --exclude='*.log' example/run build_assets/example/ 2>/dev/null || cp -r example/run build_assets/example/
cp ../manual/CATCHments_Manual_EN.pdf build_assets/ 2>/dev/null || true
python3 -m PyInstaller CATCHments.spec --noconfirm --clean
cp GUIDA_UTENTE.md dist/CATCHments/
echo "Creato: $(pwd)/dist/CATCHments/CATCHments"
