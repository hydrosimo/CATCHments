# CATCHments - Guida rapida

CATCHments e' un modello idrologico distribuito (propagazione Muskingum-Cunge) con modulo di trasporto
solido. Questa applicazione comanda la catena dei programmi Fortran e visualizza i risultati su mappa.
Il riferimento scientifico completo e' nel manuale (`manual/CATCHments_Manuale_IT.pdf`, menu Aiuto).

## 1. Primo avvio
1. Avviare `CATCHments.exe` (Windows) o `./CATCHments` (Linux).
2. **File > Progetto dimostrativo** crea una copia dell'esempio in `projects/`. L'originale non viene toccato.
   L'esempio contiene i risultati di una simulazione gia' eseguita: si possono guardare subito in **Risultati** e sulla mappa.

## 2. Nuovo progetto (procedura guidata)
**File > Nuovo progetto**: nome e cartella, DTM (GeoTIFF o ASC), sezione di chiusura (clic sulla mappa),
meteo (CSV o cartella con le serie), opzioni di stima automatica dei parametri, riepilogo.
Ogni progetto e' una cartella con `input/`, `run/` (file di lavoro e uscite dei programmi) e `results/` (scenari salvati).

## 3. Lanciare il modello
- **IDROLOGIA**: meteo_gen, [stima parametri facoltative], par_gen, rg, sf. Produce le portate lungo il reticolo.
- **SEDIMENTO**: come IDROLOGIA (solo se i risultati sono obsoleti, previa conferma) piu' i fattori MUSLE e sf_sed.
  Le portate sono identiche a quelle di IDROLOGIA.
- L'albero del progetto mostra lo stato di ogni passo (mancante, pronto, obsoleto, fatto, errore). I passi gia' aggiornati
  non vengono rilanciati inutilmente. **Annulla** ferma la catena. Il log e' in `run/catchments_run.log`.

## 4. Parametri
Il pannello a destra elenca i file di input con unita', limiti e descrizioni. I valori modificati sono evidenziati;
ogni salvataggio crea una copia `.bak` dell'originale e cambia solo le righe modificate.
Se cambi un parametro, l'albero indica quali passi vanno rilanciati.

## 5. Risultati
Idrogrammi e sedimentogrammi per classe (fini, sabbia, ghiaia) in qualsiasi link o nodo (clic sulla mappa),
profilo dell'asta principale, tabelle per link e nodo, mappe del reticolo (picco di portata, sedimento prodotto,
transitato, erosione, deposito, variazione netta del letto in t), animazione nel tempo, esportazione PNG e CSV,
confronto tra scenari (**Salva run come scenario**, poi **Confronta con run**).

## 6. Strumenti
DAM_SITING (sezioni di sbarramento e curve altezza-area-volume) e HAND/zone di accumulo di LANDMARK;
stime singole di rK_1, geometria dell'alveo e umidita' iniziale.

## 7. Dati scaricati da internet (solo con il tuo consenso)
- ERA5-Land tramite Open-Meteo (umidita' iniziale): uso **non commerciale** (licenza del servizio).
- SoilGrids 250 m (tessitura): CC-BY 4.0.
- Copertura del suolo ESA WorldCover / Esri-Impact Observatory 10 m (scabrezza, fattore C).
Verifica che la licenza sia compatibile con l'uso previsto, soprattutto per lavori commerciali.

## 8. Limiti da conoscere
- Il modello non e' tarato di default: i parametri di partenza vengono da dati aperti e letteratura.
- Nel sedimento, lo spessore iniziale del letto (`hb0` in `input_sed.dat`) domina la quantita' erosa: trattarla come
  ipotesi da tarare con dati misurati, non come misura.
- Su Linux, `meteo_gen` usa percorsi con barra rovesciata nel sorgente Fortran e richiede un adattamento (vedi README).
