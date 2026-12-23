############################################
#                                          #
#       LANDMARK version 3.5 (dev)         #
#                                          #
############################################

v3.5 = v3.4-2026 + moduli di estensione (solo aggiunte, nessuna modifica agli algoritmi esistenti):

  lm_ext.f90      modulo di servizio (configurazione, coordinate in doppia precisione, raster .asc)
  dam_siting.f90  A - individuazione delle sezioni di sbarramento e curve H-A-V
  hand_map.f90    H - HAND, depressioni, zone di accumulo / allagamento controllato

Modifiche ai file esistenti: solo ridge_point.f90 (2 righe, chiamate a dam_siting e hand_map
dopo av_dam/a_rs/vol_ar_hso, prima della scrittura degli shapefile).
I moduli si attivano SOLO se nella cartella di calcolo esistono dam_siting.dat e/o hand.dat:
senza questi file il programma si comporta esattamente come la v3.4.

Compiler suggested: Intel Fortran (ifx)

ATTENZIONE: dpl_ss.f90 (riga 147, allocated() su un elemento di array) causa un errore interno di
ifx con /O2: i file esistenti vanno compilati con /Od, come gia' indicato in comp_ifx.txt.
I nuovi moduli possono essere compilati con /O2.

Windows (ordine dei file: pnt_net e lm_ext prima degli altri):

ifx /c /Od pnt_net.f90 abnormal.f90 streamer.f90 dbase.f90 shape.f90 landmark.f90 load_data.f90 qsort_pt.f90 slopeline.f90 D8_LTD.f90 dpl.f90 mutual_dist.f90 endo_del.f90 saddle_spill.f90 ridge_point.f90 thal_net_ss_area.f90 thal_net_ss_length.f90 dpl_ss.f90 a_endo.f90 av_dam.f90 a_rs.f90 ridge_hier.f90 thal_net_hso_length.f90 vol_ar_hso.f90 shapeout.f90 datout.f90 datout_int.f90
ifx /c /O2 lm_ext.f90 dam_siting.f90 hand_map.f90
ifx -o landmark.exe *.obj

per il debug dei nuovi moduli:  ifx /c /check:bounds,pointers /traceback /Od lm_ext.f90 dam_siting.f90 hand_map.f90

Unix/Linux: stessi comandi con -c -O0 / -O2 / -check bounds,pointers -traceback

----------------------------------------------------------------------------------------------

INPUT:

input_lm.dat   (NB: dalla v3.4-2026 load_data legge input_lm.dat, non header.dat)
dtm.dat
dam_siting.dat (facoltativo; esempio: dam_siting.dat.esempio)
hand.dat       (facoltativo; esempio: hand.dat.esempio)

----------------------------------------------------------------------------------------------

RUN

Run landmark from the test folder

----------------------------------------------------------------------------------------------

OUTPUT

Shapefiles or binary files depending to the options selected in input_lm.dat (saving options)

DAM_SITING (dam_siting.dat):
  dam_sites.csv       una riga per sezione candidata e altezza H:
                      X, Y, Z0 (talweg), area sottesa, quota coronamento e livello massimo,
                      chiusura dell'asse, rotazione dell'asse scelta, lunghezza coronamento,
                      volume del rilevato, area e volume d'invaso, rapporto V_invaso/V_diga,
                      quota e flag di tracimazione laterale (leak) e di aggiramento della spalla (bypass)
  dam_best.csv        classifica delle sezioni per V_invaso/V_diga (senza tracimazione laterale,
                      V_invaso >= V_min), con l'asse della diga in WKT (colonna axis_wkt:
                      in QGIS "Aggiungi layer testo delimitato", geometria WKT)
  dam_axes.shp        assi diga della classifica (linee) con gli attributi di dam_best
  dam_points.shp      sezioni di imposta della classifica (punti), stessi attributi
  dam_reservoirs.shp  contorno (poligono) dell'invaso di ciascuna delle n_best sezioni migliori,
                      con gli attributi di dam_best; gli invasi possono sovrapporsi e sono
                      scritti dal piu' grande al piu' piccolo (i piccoli disegnati sopra)

  Metodo (vedi intestazione di dam_siting.f90):
  - direzione della valle mediata sull'asta principale (smooth_m), assi ruotati di axis_angles,
    per ogni H l'orientamento con il minimo volume del rilevato
  - spalle = primi punti dell'asse con quota >= coronamento; l'asse chiude se la lunghezza del
    coronamento (sinistra + destra) e' <= L_crest_max; rilevato a sezione trapezia
  - invaso = visita a ritroso del drenaggio (fldir_ss) da tutte le celle dell'asse, con la quota
    massima di percorso: una visita per sezione da' le curve area-volume per tutte le H
  - tracimazione: coppie cella invasata / cella esterna al bacino sotteso; distinte fra
    altro bacino (leak, escludente) e rientro entro D_dn a valle (bypass, segnalato)

HAND_MAP (hand.dat):
  hand.asc              altezza sul reticolo di drenaggio (m); < 0 nelle depressioni
  hand_dist.asc         distanza dal reticolo lungo il deflusso (m)
  depression_depth.asc  profondita' sotto la sella di sfioro dei bacini endoreici (m)
  slope.asc             pendenza locale (differenze centrate)
  storage_zones.asc     zone candidate ad accumulo / allagamento controllato (id)
  storage_zones.csv     per zona: area, volume invasabile con tirante h_storage sul recapito,
                        HAND e distanza medi, quota di celle in depressione, punto del reticolo
                        di derivazione (coordinate, quota, area drenata)
  storage_points.shp    punti di derivazione dal reticolo, con gli attributi della zona
  depressions.csv       per sella di sfioro: area, volume e profondita' massima della depressione

  I file .asc e .shp hanno coordinate in doppia precisione rilette da input_lm.dat; non viene
  scritto il .prj: in QGIS assegnare il sistema del DTM (es. EPSG:25833).

Verifica su un DTM da 25 m (980 x 820 celle): tempo totale di calcolo 17 s.

----------------------------------------------------------------------------------------------

APPROXIMATE RAM USAGE (v3.4):

286 000 000 cells =>  800 GB RAM needed; 30 minutes running with workstation 2x Intel Xeon Platinum 8260L @ 2.4 GHz CPU and 1 TB RAM
48 000 000 cells => 128 GB RAM needed; 10 minutes running with workstation Intel Xeon E5-2687W v3 @ 3.10 GHz CPU and 128 GB RAM.
12 000 000 cells => 32GB RAM needed; 3 minutes running with laptop 12th Gen Intel Core i9-12900HK @ 2.50 GHz CPU and 64 GB RAM.

Memoria aggiuntiva dei nuovi moduli: circa 13 byte per cella (dam_siting) e 25 byte per cella
(hand_map), trascurabile rispetto ai circa 2,7 KB per cella della v3.4.

