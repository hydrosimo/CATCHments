!-----------------------------------------------------------------------------
!
! DAM_SITING
!
! Individuazione e confronto delle sezioni di sbarramento lungo il reticolo.
! Si attiva solo se nella cartella di calcolo esiste il file dam_siting.dat.
!
! Per ogni sezione candidata (cella del reticolo con area drenata >= A_min,
! una ogni S metri lungo il deflusso) e per ogni altezza di sbarramento H:
!
!  1. ASSE DELLA DIGA: la direzione della valle e' stimata sull'asta
!     principale (smooth_m a monte, lungo la cella con area drenata massima,
!     e smooth_m a valle lungo fldir_ss). L'asse passa per la cella ed e'
!     ortogonale a tale direzione, ruotato degli angoli axis_angles; per ogni
!     altezza si sceglie l'orientamento con il minimo volume del rilevato.
!     Il profilo lungo l'asse e' campionato con passo dx/2 fino alle spalle,
!     cioe' ai primi punti con quota >= quota di coronamento Zc = Z0 + H.
!     Ogni spalla e' cercata fino a L_crest_max dal talweg; l'asse chiude se
!     entrambe le spalle esistono e la lunghezza del coronamento (somma dei
!     due lati) non supera L_crest_max.
!  2. RILEVATO: lunghezza del coronamento Lc e volume del corpo diga con
!     sezione trapezia (coronamento b, scarpe m_up e m_down):
!        A(h) = b h + 0.5 (m_up + m_down) h^2 ,  h = Zc - z(s)
!        V_dam = integrale di A(h) lungo l'asse
!  3. INVASO: visita a ritroso dell'albero di drenaggio (fldir_ss) a partire
!     da tutte le celle dell'asse della diga sotto il livello (cosi' sono
!     compresi i percorsi di fondovalle paralleli al corso d'acqua), come in
!     AV_DAM ma propagando la quota massima lungo il percorso (pmax). Una cella e' invasata al livello L se pmax < L: cosi'
!     le depressioni dietro una sella piu' alta di L non vengono contate.
!     Con un'unica visita al livello massimo si ottengono le curve
!     area-volume per tutte le altezze H.
!        livello massimo di regolazione L = Zc - franco
!  4. TRACIMAZIONE: per ogni cella invasata si esaminano le 8 celle adiacenti
!     esterne al bacino sotteso (verifica lungo fldir_ss). La coppia definisce
!     una quota di sfioro max(pmax, Z_vicina). Si distinguono:
!      - tracimazione laterale (leak): la cella esterna drena verso un altro
!        bacino o rientra nel corso d'acqua oltre D_dn a valle -> sezione esclusa;
!      - aggiramento della spalla (bypass): la cella esterna rientra nel corso
!        d'acqua entro D_dn a valle della diga -> segnalato (serve prolungare
!        la spalla o un'opera di chiusura secondaria), non escludente.
!     Sono ignorate le coppie entro l'impronta del corpo diga.
!
! Uscite (coordinate nel sistema del DTM):
!  dam_sites.csv     una riga per sezione e altezza
!  dam_best.csv      per ogni sezione l'altezza con il miglior rapporto
!                    V_invaso/V_diga (senza tracimazione, V_invaso >= V_min),
!                    ordinate per rapporto decrescente; asse diga in WKT
!  dam_axes.shp     assi diga della classifica (linee), attributi di dam_best
!  dam_points.shp   sezioni di imposta della classifica (punti), stessi attributi
!  dam_reservoirs.shp  (opzionale) contorno (poligono) degli invasi delle n_best
!                    sezioni migliori, valore = posizione in classifica
!
! Ipotesi e limiti:
!  - l'asse e' rettilineo e ortogonale al deflusso nella cella di imposta;
!  - il rilevato e' calcolato sul profilo del DTM, senza scavo di fondazione;
!  - la tracimazione e' verificata sulle celle del DTM (risoluzione dx);
!  - le quote sono quelle del DTM in uso (eventualmente condizionato).
!
!-----------------------------------------------------------------------------
subroutine dam_siting

use pnt_net
use lm_ext
use ShapeFile, only: PolyLine, IniziaScrittura, ScriviPolyline, ChiudiScrittura
use DBF, only: DBFfile, InitDbf, Add_Record, Set_Field, Scrivi_Record, CloseDBf
use GestoreCampi, only: ResetCampi, SetCampo, CreaFileDb

implicit none

character(len=*), parameter :: cfg='dam_siting.dat'
type(PolyLine) :: shp_p
type(DBFfile) :: shp_db

! parametri
real(kind=REP) :: A_min, S_step, freeb, b_cr, m_up, m_dw, L_half_max, L_crest_max, V_min
real(kind=REP), dimension(:), allocatable :: H_list
integer :: nH, n_best, w_masks, max_chain, nA
real(kind=REP) :: smooth_m, D_dn
real(kind=REP), dimension(:), allocatable :: ang

! sezioni candidate
integer(kind=ISP), dimension(:), allocatable :: site
integer(kind=ISP) :: n_site

! profilo lungo l'asse
integer :: Kmax
real(kind=REP), dimension(:,:), allocatable :: zLa, zRa
real(kind=REP), dimension(:), allocatable :: avr, avc
real(kind=REP) :: ds

! invaso (visita a ritroso)
integer(kind=ISP), dimension(:), allocatable :: rid
real(kind=REP), dimension(:), allocatable :: rpm, rz
integer(kind=ISP) :: nres

! coppie di sfioro laterale
real(kind=REP), dimension(:), allocatable :: lk_lvl, lk_p, lk_q
integer(kind=1), dimension(:), allocatable :: lk_t
integer(kind=ISP) :: nlk

! marcatori per sezione (evitano di azzerare vettori lunghi n_drpt)
integer(kind=ISP), dimension(:), allocatable :: stamp_tree, stamp_chk, stamp_dn
integer(kind=1), dimension(:), allocatable :: chk_in

! risultati per altezza
real(kind=REP), dimension(:), allocatable :: Lc, Vdam, Ares, Vres, Zrim, Zbyp, xL1, yL1, xL2, yL2, angH
integer, dimension(:), allocatable :: closed, leak, byp, iaH, kLH, kRH
integer(kind=ISP), dimension(:), allocatable :: stamp_ax

! migliore per sezione
real(kind=REP), dimension(:), allocatable :: b_eff, b_H, b_Vr, b_Vd, b_Ar, b_Lc, b_lvl
real(kind=REP), dimension(:), allocatable :: b_x1, b_y1, b_x2, b_y2, b_ang
integer, dimension(:), allocatable :: b_byp, b_kl, b_kr
real(kind=REP), dimension(:), allocatable :: b_lv0, b_angm
integer(kind=ISP), dimension(:), allocatable :: b_rank, ord

integer(kind=ISP) :: cs, id0, idd, i0, j0, k, kk, ih, cnt_el
integer(kind=ISP) :: ir, ic, idn, idc, kL, kR
integer :: u1, u2, nclosed_best
real(kind=REP) :: z0, dpl0, ur, uc, vr, vc, nrm, zc, lvl, lvl_max, h, sec, cellA
real(kind=REP) :: r0, c0, rr, cc, p, q, vrsum, arsum, eff, area_km2
real(kind=REP) :: zmin_rim, zmin_byp, vdt, ca, sa
integer :: ia, ihm
real(kind=RSP), dimension(:,:), allocatable :: mask
integer(kind=ISP), dimension(:), allocatable :: rci, rcj
integer :: nrc, nw, kw, kt, kp
integer, dimension(:), allocatable :: wo
logical :: ok

if (.not. cfg_exists(cfg)) return

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mDam siting (dam_siting.dat)...'//achar(27)//'[0m'

call read_corner_dp()

!------------------------------------------------------------ parametri
A_min      = cfg_real(cfg,'A_min_km2',   10.0_REP)*1.0e6_REP
S_step     = cfg_real(cfg,'step_m',      250.0_REP)
freeb      = cfg_real(cfg,'freeboard',   3.0_REP)
b_cr       = cfg_real(cfg,'crest_width', 8.0_REP)
m_up       = cfg_real(cfg,'slope_up',    3.0_REP)
m_dw       = cfg_real(cfg,'slope_down',  2.5_REP)
L_crest_max= cfg_real(cfg,'L_crest_max', -1.0_REP)
L_half_max = cfg_real(cfg,'L_half_max',  -1.0_REP)
if (L_crest_max <= 0.0_REP) then
   if (L_half_max > 0.0_REP) then      ! compatibilita' con i vecchi dam_siting.dat
      L_crest_max=2.0_REP*L_half_max
      write(6,'(a,f0.0,a)') '  L_half_max (obsoleto) -> L_crest_max = ',L_crest_max,' m'
   else
      L_crest_max=3000.0_REP
   end if
end if
V_min      = cfg_real(cfg,'V_min_Mm3',   0.5_REP)*1.0e6_REP
n_best     = nint(cfg_real(cfg,'n_best', 50.0_REP))
w_masks    = nint(cfg_real(cfg,'write_masks', 1.0_REP))
max_chain  = nint(cfg_real(cfg,'max_chain', 20000.0_REP))
smooth_m   = cfg_real(cfg,'smooth_m',    150.0_REP)
D_dn       = cfg_real(cfg,'D_dn',        1000.0_REP)
call cfg_list(cfg,'axis_angles',ang,nA)
if (nA == 0) then
   deallocate(ang)
   allocate(ang(5))
   ang=(/-30.0_REP,-15.0_REP,0.0_REP,15.0_REP,30.0_REP/)
   nA=5
end if
call cfg_list(cfg,'H_list',H_list,nH)
if (nH == 0) then
   deallocate(H_list)
   allocate(H_list(6))
   H_list=(/10.0_REP,20.0_REP,30.0_REP,40.0_REP,50.0_REP,60.0_REP/)
   nH=6
end if
lvl_max=maxval(H_list)

cellA=real(delta_x,REP)*real(delta_y,REP)
ds=0.5_REP*min(real(delta_x,REP),real(delta_y,REP))
Kmax=max(1,nint(L_crest_max/ds))

write(6,'(a,f10.2,a,f8.1,a,i0,a)') '  A_min = ',A_min/1.0e6_REP,' km2,  passo = ',S_step,' m,  ',nH,' altezze'

!------------------------------------------------------------ sezioni candidate
! una cella per ogni intervallo di S metri lungo il deflusso: la cella e'
! candidata se floor(dpl/S) cambia passando alla cella a valle
allocate(site(1024))
n_site=0
do cnt_el=1,n_drpt
   if (real(dr_pt(cnt_el)%A_in+1,REP)*cellA < A_min) cycle
   idd=down_id(cnt_el)
   if (idd == 0) cycle
   if (floor(real(dr_pt(cnt_el)%dpl,REP)/S_step) /= floor(real(dr_pt(idd)%dpl,REP)/S_step)) then
      call push_int(site,n_site,cnt_el)
   end if
end do
write(6,'(a,i0)') '  sezioni candidate: ',n_site
if (n_site == 0) then
   write(6,*) '  nessuna sezione candidata: ridurre A_min_km2'
   return
end if

!------------------------------------------------------------ allocazioni
allocate(zLa(Kmax,nA), zRa(Kmax,nA), avr(nA), avc(nA))
allocate(rid(4096), rpm(4096), rz(4096))
allocate(lk_lvl(4096), lk_p(4096), lk_q(4096), lk_t(4096))
allocate(stamp_tree(n_drpt), stamp_chk(n_drpt), stamp_dn(n_drpt), stamp_ax(n_drpt), chk_in(n_drpt))
stamp_tree=0; stamp_chk=0; stamp_dn=0; stamp_ax=0; chk_in=0
allocate(Lc(nH),Vdam(nH),Ares(nH),Vres(nH),Zrim(nH),Zbyp(nH),xL1(nH),yL1(nH),xL2(nH),yL2(nH),angH(nH),closed(nH),leak(nH),byp(nH))
allocate(iaH(nH),kLH(nH),kRH(nH))
allocate(b_eff(n_site),b_H(n_site),b_Vr(n_site),b_Vd(n_site),b_Ar(n_site),b_Lc(n_site),b_lvl(n_site))
allocate(b_x1(n_site),b_y1(n_site),b_x2(n_site),b_y2(n_site),b_ang(n_site),b_byp(n_site))
allocate(b_kl(n_site),b_kr(n_site),b_lv0(n_site),b_angm(n_site))
b_kl=0; b_kr=0; b_lv0=0.0_REP; b_angm=0.0_REP
b_ang=0.0_REP; b_byp=0
b_eff=-1.0_REP

open(newunit=u1, file='dam_sites.csv', status='replace', action='write')
write(u1,'(a)') 'site;X;Y;Z0;A_km2;H;Z_crest;L_max;closed;axis_rot_deg;L_crest;V_dam_Mm3;A_res_km2;V_res_Mm3;V_res_V_dam;Z_leak;leak;Z_bypass;bypass'

cnt_perc=10
!------------------------------------------------------------ ciclo sulle sezioni
do cs=1,n_site
   id0=site(cs)
   idd=down_id(id0)
   i0=dr_pt(id0)%i; j0=dr_pt(id0)%j
   z0=real(dr_pt(id0)%Z,REP)
   dpl0=real(dr_pt(id0)%dpl,REP)

   ! direzione della valle u (metri; r verso sud, c verso est), mediata sull'asta principale
   call valley_dir(id0, ur, uc)
   vr=-uc; vc=ur
   r0=real(i0,REP)*real(delta_y,REP)
   c0=real(j0,REP)*real(delta_x,REP)

   ! profili lungo gli assi ruotati (huge = nodata / fuori griglia)
   do ia=1,nA
      ca=cos(ang(ia)*acos(-1.0_REP)/180.0_REP); sa=sin(ang(ia)*acos(-1.0_REP)/180.0_REP)
      avr(ia)=ca*vr+sa*ur; avc(ia)=ca*vc+sa*uc
      do k=1,Kmax
         zLa(k,ia)=z_at(r0-real(k,REP)*ds*avr(ia), c0-real(k,REP)*ds*avc(ia))
         zRa(k,ia)=z_at(r0+real(k,REP)*ds*avr(ia), c0+real(k,REP)*ds*avc(ia))
      end do
   end do

   ! chiusura per ogni altezza: orientamento con il minimo volume del rilevato
   do ih=1,nH
      zc=z0+H_list(ih)
      closed(ih)=0
      Lc(ih)=0.0_REP; Vdam(ih)=0.0_REP; angH(ih)=0.0_REP
      do ia=1,nA
         kL=first_ge(zLa(:,ia),zc); kR=first_ge(zRa(:,ia),zc)
         if (kL == 0 .or. kR == 0) cycle
         if (zLa(kL,ia) > 1.0e20_REP .or. zRa(kR,ia) > 1.0e20_REP) cycle
         if (real(kL+kR,REP)*ds > L_crest_max) cycle      ! coronamento troppo lungo
         ! volume del rilevato: centro + due semiassi
         vdt=sec_area(zc-z0)*ds
         do k=1,kL-1
            h=max(0.0_REP,zc-zLa(k,ia)); vdt=vdt+sec_area(h)*ds
         end do
         do k=1,kR-1
            h=max(0.0_REP,zc-zRa(k,ia)); vdt=vdt+sec_area(h)*ds
         end do
         if (closed(ih) == 0 .or. vdt < Vdam(ih)) then
            closed(ih)=1
            Vdam(ih)=vdt
            Lc(ih)=real(kL+kR,REP)*ds
            angH(ih)=ang(ia); iaH(ih)=ia; kLH(ih)=kL; kRH(ih)=kR
            xL1(ih)=xy_x(c0-real(kL,REP)*ds*avc(ia)); yL1(ih)=xy_y(r0-real(kL,REP)*ds*avr(ia))
            xL2(ih)=xy_x(c0+real(kR,REP)*ds*avc(ia)); yL2(ih)=xy_y(r0+real(kR,REP)*ds*avr(ia))
         end if
      end do
   end do

   ! livello massimo fra le altezze che chiudono
   lvl=-huge(1.0_REP)
   do ih=1,nH
      if (closed(ih) == 1) lvl=max(lvl,z0+H_list(ih)-freeb)
   end do

   Ares=0.0_REP; Vres=0.0_REP; leak=0; byp=0; Zrim=huge(1.0_REP); Zbyp=huge(1.0_REP)
   if (lvl > z0) then
      ihm=0
      do ih=1,nH
         if (closed(ih) == 1) then
            if (ihm == 0) then
               ihm=ih
            else if (H_list(ih) > H_list(ihm)) then
               ihm=ih
            end if
         end if
      end do
      call reservoir(id0, lvl, r0, c0, ur, uc, avr(iaH(ihm)), avc(iaH(ihm)), kLH(ihm), kRH(ihm))
      do ih=1,nH
         if (closed(ih) == 0) cycle
         lvl=z0+H_list(ih)-freeb
         arsum=0.0_REP; vrsum=0.0_REP
         do k=1,nres
            if (rpm(k) < lvl) then
               arsum=arsum+1.0_REP
               vrsum=vrsum+(lvl-rz(k))
            end if
         end do
         Ares(ih)=arsum*cellA
         Vres(ih)=vrsum*cellA
         ! sfioro: escluse le coppie entro l'impronta del corpo diga
         zmin_rim=huge(1.0_REP); zmin_byp=huge(1.0_REP)
         do k=1,nlk
            p=lk_p(k); q=lk_q(k)
            if (p > -real(delta_x,REP) .and. abs(q) <= 0.5_REP*Lc(ih)+2.0_REP*real(delta_x,REP)) cycle
            if (lk_t(k) == 0) then
               zmin_rim=min(zmin_rim,lk_lvl(k))
            else
               zmin_byp=min(zmin_byp,lk_lvl(k))
            end if
         end do
         Zrim(ih)=zmin_rim; Zbyp(ih)=zmin_byp
         if (zmin_rim < lvl) leak(ih)=1
         if (zmin_byp < lvl) byp(ih)=1
      end do
   end if

   ! scrittura e scelta della migliore altezza
   area_km2=real(dr_pt(id0)%A_in+1,REP)*cellA/1.0e6_REP
   do ih=1,nH
      eff=0.0_REP
      if (closed(ih) == 1 .and. Vdam(ih) > 0.0_REP) eff=Vres(ih)/Vdam(ih)
      write(u1,'(i0,";",f0.2,";",f0.2,";",f0.2,";",f0.3,";",f0.1,";",f0.2,";",f0.2,";",i0,";",f0.0,";",f0.1,";",f0.4,";",f0.4,";",f0.4,";",f0.3,";",a,";",i0,";",a,";",i0)') &
           cs, cell_x(j0), cell_y(i0), z0, area_km2, H_list(ih), z0+H_list(ih), z0+H_list(ih)-freeb, closed(ih), angH(ih), Lc(ih), &
           Vdam(ih)/1.0e6_REP, Ares(ih)/1.0e6_REP, Vres(ih)/1.0e6_REP, eff, trim(rim_str(Zrim(ih))), leak(ih), &
           trim(rim_str(Zbyp(ih))), byp(ih)
      if (closed(ih) == 1 .and. leak(ih) == 0 .and. Vres(ih) >= V_min .and. eff > b_eff(cs)) then
         b_eff(cs)=eff; b_H(cs)=H_list(ih); b_Vr(cs)=Vres(ih); b_Vd(cs)=Vdam(ih); b_Ar(cs)=Ares(ih); b_Lc(cs)=Lc(ih)
         b_lvl(cs)=z0+H_list(ih)-freeb
         b_x1(cs)=xL1(ih); b_y1(cs)=yL1(ih); b_x2(cs)=xL2(ih); b_y2(cs)=yL2(ih)
         b_ang(cs)=angH(ih); b_byp(cs)=byp(ih)
         ! visita dell'invaso usata per le aree (asse dell'altezza massima che chiude, livello massimo)
         b_lv0(cs)=lvl; b_angm(cs)=ang(iaH(ihm)); b_kl(cs)=kLH(ihm); b_kr(cs)=kRH(ihm)
      end if
   end do

   perc=real(cs)/real(n_site)
   if (floor(perc*100) >= cnt_perc) then
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step
   end if
end do
close(u1)

!------------------------------------------------------------ classifica
allocate(ord(n_site), b_rank(n_site))
do cs=1,n_site
   ord(cs)=cs
end do
call sort_desc(b_eff, ord, n_site)
b_rank=0
open(newunit=u2, file='dam_best.csv', status='replace', action='write')
write(u2,'(a)') 'rank;site;X;Y;Z0;A_km2;H_best;L_max;axis_rot_deg;L_crest;V_dam_Mm3;A_res_km2;V_res_Mm3;V_res_V_dam;bypass;axis_wkt'
nclosed_best=0
do k=1,n_site
   cs=ord(k)
   if (b_eff(cs) <= 0.0_REP) exit
   nclosed_best=nclosed_best+1
   b_rank(cs)=nclosed_best
   id0=site(cs)
   write(u2,'(i0,";",i0,";",f0.2,";",f0.2,";",f0.2,";",f0.3,";",f0.1,";",f0.2,";",f0.0,";",f0.1,";",f0.4,";",f0.4,";",f0.4,";",f0.3,";",i0,";",a)') &
        nclosed_best, cs, cell_x(dr_pt(id0)%j), cell_y(dr_pt(id0)%i), real(dr_pt(id0)%Z,REP), &
        real(dr_pt(id0)%A_in+1,REP)*cellA/1.0e6_REP, b_H(cs), b_lvl(cs), b_ang(cs), b_Lc(cs), b_Vd(cs)/1.0e6_REP, &
        b_Ar(cs)/1.0e6_REP, b_Vr(cs)/1.0e6_REP, b_eff(cs), b_byp(cs), &
        'LINESTRING('//trim(f2s(b_x1(cs)))//' '//trim(f2s(b_y1(cs)))//', '//trim(f2s(b_x2(cs)))//' '//trim(f2s(b_y2(cs)))//')'
end do
close(u2)
write(6,'(a,i0)') '  sezioni valide in classifica: ',nclosed_best

!------------------------------------------------------------ shapefile della classifica
! dam_axes.shp (assi diga, linee) e dam_points.shp (sezioni di imposta, punti), stessi attributi
do kk=1,2
   if (kk == 1) then
      call IniziaScrittura('dam_axes',3)
   else
      call IniziaScrittura('dam_points',1)
   end if
   call ResetCampi()
   call SetCampo('rank','N',6,0)
   call SetCampo('site','N',8,0)
   call SetCampo('Z0','F',10,2)
   call SetCampo('A_km2','F',10,3)
   call SetCampo('H_best','F',8,1)
   call SetCampo('L_max','F',10,2)
   call SetCampo('rot_deg','N',6,0)
   call SetCampo('L_crest','F',10,1)
   call SetCampo('V_dam_Mm3','F',12,4)
   call SetCampo('A_res_km2','F',12,4)
   call SetCampo('V_res_Mm3','F',12,4)
   call SetCampo('V_ratio','F',10,3)
   call SetCampo('bypass','N',4,0)
   if (kk == 1) then
      if (.not. CreaFileDb('dam_axes.DBF')) stop 'dam_siting: creazione dam_axes.DBF fallita'
      call InitDbf('dam_axes.DBF', shp_db, ConsentiScrittura=.true.)
   else
      if (.not. CreaFileDb('dam_points.DBF')) stop 'dam_siting: creazione dam_points.DBF fallita'
      call InitDbf('dam_points.DBF', shp_db, ConsentiScrittura=.true.)
   end if
   do k=1,nclosed_best
      cs=ord(k)
      id0=site(cs)
      if (kk == 1) then
         allocate(shp_p%Points(2))
         shp_p%ShapeType=3; shp_p%numPoints=2; shp_p%numParts=1
         shp_p%Points(1)%x=b_x1(cs); shp_p%Points(1)%y=b_y1(cs)
         shp_p%Points(2)%x=b_x2(cs); shp_p%Points(2)%y=b_y2(cs)
      else
         allocate(shp_p%Points(1))
         shp_p%ShapeType=1; shp_p%numPoints=1; shp_p%numParts=1
         shp_p%Points(1)%x=cell_x(dr_pt(id0)%j); shp_p%Points(1)%y=cell_y(dr_pt(id0)%i)
      end if
      call ScriviPolyline(shp_p)
      deallocate(shp_p%Points)
      call Add_Record(shp_db)
      call Set_Field(shp_db,'rank',int(k))
      call Set_Field(shp_db,'site',int(cs))
      call Set_Field(shp_db,'Z0',real(dr_pt(id0)%Z))
      call Set_Field(shp_db,'A_km2',real(real(dr_pt(id0)%A_in+1,REP)*cellA/1.0e6_REP))
      call Set_Field(shp_db,'H_best',real(b_H(cs)))
      call Set_Field(shp_db,'L_max',real(b_lvl(cs)))
      call Set_Field(shp_db,'rot_deg',nint(b_ang(cs)))
      call Set_Field(shp_db,'L_crest',real(b_Lc(cs)))
      call Set_Field(shp_db,'V_dam_Mm3',real(b_Vd(cs)/1.0e6_REP))
      call Set_Field(shp_db,'A_res_km2',real(b_Ar(cs)/1.0e6_REP))
      call Set_Field(shp_db,'V_res_Mm3',real(b_Vr(cs)/1.0e6_REP))
      call Set_Field(shp_db,'V_ratio',real(b_eff(cs)))
      call Set_Field(shp_db,'bypass',int(b_byp(cs)))
      call Scrivi_Record(shp_db)
   end do
   call ChiudiScrittura()
   call CloseDBf(shp_db)
end do

!------------------------------------------------------------ contorni degli invasi migliori
! dam_reservoirs.shp: un poligono per sezione (prime n_best della classifica), anche sovrapposti;
! scritti per area d'invaso decrescente, cosi' in QGIS i piu' piccoli sono disegnati sopra
if (w_masks == 1 .and. nclosed_best > 0) then
   call IniziaScrittura('dam_reservoirs',5)
   call ResetCampi()
   call SetCampo('rank','N',6,0)
   call SetCampo('site','N',8,0)
   call SetCampo('Z0','F',10,2)
   call SetCampo('H_best','F',8,1)
   call SetCampo('L_max','F',10,2)
   call SetCampo('L_crest','F',10,1)
   call SetCampo('V_dam_Mm3','F',12,4)
   call SetCampo('A_res_km2','F',12,4)
   call SetCampo('V_res_Mm3','F',12,4)
   call SetCampo('V_ratio','F',10,3)
   call SetCampo('bypass','N',4,0)
   if (.not. CreaFileDb('dam_reservoirs.DBF')) stop 'dam_siting: creazione dam_reservoirs.DBF fallita'
   call InitDbf('dam_reservoirs.DBF', shp_db, ConsentiScrittura=.true.)
   nw=min(n_best,nclosed_best)
   allocate(wo(nw))
   do kw=1,nw                              ! posizioni in classifica ordinate per area decrescente
      kt=kw
      do kp=kw-1,1,-1
         if (b_Ar(ord(wo(kp))) >= b_Ar(ord(kt))) exit
         wo(kp+1)=wo(kp)
      end do
      wo(kp+1)=kt
   end do
   do kw=1,nw
      k=wo(kw)
      cs=ord(k)
      id0=site(cs)
      idd=down_id(id0)
      i0=dr_pt(id0)%i; j0=dr_pt(id0)%j
      call valley_dir(id0, ur, uc)
      vr=-uc; vc=ur
      ca=cos(b_angm(cs)*acos(-1.0_REP)/180.0_REP); sa=sin(b_angm(cs)*acos(-1.0_REP)/180.0_REP)
      r0=real(i0,REP)*real(delta_y,REP); c0=real(j0,REP)*real(delta_x,REP)
      call reservoir(id0, b_lv0(cs), r0, c0, ur, uc, ca*vr+sa*ur, ca*vc+sa*uc, b_kl(cs), b_kr(cs))
      allocate(rci(nres), rcj(nres))
      nrc=0
      do kk=1,nres
         if (rpm(kk) < b_lvl(cs)) then
            nrc=nrc+1
            rci(nrc)=dr_pt(rid(kk))%i; rcj(nrc)=dr_pt(rid(kk))%j
         end if
      end do
      if (nrc > 0) then
         call cells_polygon(nrc, rci, rcj, shp_p)
         call ScriviPolyline(shp_p)
         deallocate(shp_p%Points, shp_p%PartIndex)
         call Add_Record(shp_db)
         call Set_Field(shp_db,'rank',int(k))
         call Set_Field(shp_db,'site',int(cs))
         call Set_Field(shp_db,'Z0',real(dr_pt(id0)%Z))
         call Set_Field(shp_db,'H_best',real(b_H(cs)))
         call Set_Field(shp_db,'L_max',real(b_lvl(cs)))
         call Set_Field(shp_db,'L_crest',real(b_Lc(cs)))
         call Set_Field(shp_db,'V_dam_Mm3',real(b_Vd(cs)/1.0e6_REP))
         call Set_Field(shp_db,'A_res_km2',real(b_Ar(cs)/1.0e6_REP))
         call Set_Field(shp_db,'V_res_Mm3',real(b_Vr(cs)/1.0e6_REP))
         call Set_Field(shp_db,'V_ratio',real(b_eff(cs)))
         call Set_Field(shp_db,'bypass',int(b_byp(cs)))
         call Scrivi_Record(shp_db)
      end if
      deallocate(rci, rcj)
   end do
   deallocate(wo)
   call ChiudiScrittura()
   call CloseDBf(shp_db)
end if

deallocate(site, zLa, zRa, avr, avc, rid, rpm, rz, lk_lvl, lk_p, lk_q, lk_t, stamp_tree, stamp_chk, stamp_dn, chk_in)
deallocate(Lc,Vdam,Ares,Vres,Zrim,Zbyp,xL1,yL1,xL2,yL2,angH,closed,leak,byp,ang,iaH,kLH,kRH,stamp_ax)
deallocate(b_eff,b_H,b_Vr,b_Vd,b_Ar,b_Lc,b_lvl,b_x1,b_y1,b_x2,b_y2,b_ang,b_byp,ord,b_rank,H_list)
deallocate(b_kl,b_kr,b_lv0,b_angm)

write(6,*) ''//achar(27)//'[38;2;123;160;93m...dam siting completed: dam_sites.csv, dam_best.csv, dam_axes.shp, dam_points.shp, dam_reservoirs.shp'//achar(27)//'[0m'

contains

   !--------------------------------------------------------------------------
   ! quota del DTM nel punto (r,c) in metri (cella piu' vicina); huge se nodata
   !--------------------------------------------------------------------------
   real(kind=REP) function z_at(r,c)
   real(kind=REP), intent(in) :: r, c
   integer(kind=ISP) :: ii, jj, idx
   ii=nint(r/real(delta_y,REP),ISP)
   jj=nint(c/real(delta_x,REP),ISP)
   idx=cell_id(ii,jj)
   if (idx == 0) then
      z_at=huge(1.0_REP)
   else
      z_at=real(dr_pt(idx)%Z,REP)
   end if
   end function z_at

   real(kind=REP) function xy_x(c)
   real(kind=REP), intent(in) :: c
   xy_x=xll_d+c-0.5_REP*real(delta_x,REP)
   end function xy_x

   real(kind=REP) function xy_y(r)
   real(kind=REP), intent(in) :: r
   xy_y=yll_d+(real(N,REP)+0.5_REP)*real(delta_y,REP)-r
   end function xy_y

   ! primo campione con quota >= zc (0 se assente); nodata conta come chiusura non valida
   integer function first_ge(z,zc)
   real(kind=REP), dimension(:), intent(in) :: z
   real(kind=REP), intent(in) :: zc
   integer :: t
   first_ge=0
   do t=1,size(z)
      if (z(t) >= zc) then
         first_ge=t
         return
      end if
   end do
   end function first_ge

   real(kind=REP) function sec_area(hh)
   real(kind=REP), intent(in) :: hh
   sec_area=b_cr*hh+0.5_REP*(m_up+m_dw)*hh*hh
   end function sec_area

   function rim_str(x) result(s)
   real(kind=REP), intent(in) :: x
   character(len=24) :: s
   if (x > 1.0e20_REP) then
      s=''
   else
      write(s,'(f0.2)') x
   end if
   end function rim_str

   function f2s(x) result(s)
   real(kind=REP), intent(in) :: x
   character(len=24) :: s
   write(s,'(f0.2)') x
   end function f2s

   !--------------------------------------------------------------------------
   ! visita a ritroso dell'albero di drenaggio fino al livello lev:
   ! rid/rpm/rz (celle, quota massima lungo il percorso, quota) e coppie di sfioro
   !--------------------------------------------------------------------------
   subroutine reservoir(idsite, lev, rs0, cs0, uur, uuc, vvr, vvc, kl_, kr_)
   integer(kind=ISP), intent(in) :: idsite
   real(kind=REP), intent(in) :: lev, rs0, cs0, uur, uuc, vvr, vvc
   integer, intent(in) :: kl_, kr_
   integer :: ks
   integer(kind=ISP) :: ida
   integer(kind=ISP) :: pos, idp, ii, jj, di, dj, idq, tag
   integer :: ty
   real(kind=REP) :: pm, zq, dr_, dc_
   integer(kind=ISP), save :: tag_count=0
   tag_count=tag_count+1
   tag=tag_count
   ! tratto del corso d'acqua entro D_dn a valle della sezione (per riconoscere l'aggiramento)
   idq=idsite
   do while (idq /= 0)
      stamp_dn(idq)=tag
      if (real(dr_pt(idq)%dpl,REP) < real(dr_pt(idsite)%dpl,REP)-D_dn) exit
      idq=down_id(idq)
   end do
   nres=0; nlk=0
   ! celle dell'asse della diga: semi della visita (quelle sotto il livello) e limite del bacino
   do ks=-kl_,kr_
      ida=cell_id(nint((rs0+real(ks,REP)*ds*vvr)/real(delta_y,REP),ISP), nint((cs0+real(ks,REP)*ds*vvc)/real(delta_x,REP),ISP))
      if (ida == 0) cycle
      stamp_ax(ida)=tag
      if (stamp_tree(ida) == tag) cycle
      if (real(dr_pt(ida)%Z,REP) >= lev .and. ida /= idsite) cycle
      stamp_tree(ida)=tag
      call grow_res(nres+1)
      nres=nres+1
      rid(nres)=ida; rpm(nres)=real(dr_pt(ida)%Z,REP); rz(nres)=rpm(nres)
   end do
   if (stamp_tree(idsite) /= tag) then
      stamp_tree(idsite)=tag
      call grow_res(nres+1)
      nres=nres+1
      rid(nres)=idsite; rpm(nres)=real(dr_pt(idsite)%Z,REP); rz(nres)=rpm(nres)
   end if
   pos=1
   do while (pos <= nres)
      idp=rid(pos); pm=rpm(pos)
      ii=dr_pt(idp)%i; jj=dr_pt(idp)%j
      do di=-1,1
         do dj=-1,1
            if (di == 0 .and. dj == 0) cycle
            idq=cell_id(ii+di,jj+dj)
            if (idq == 0) cycle
            zq=real(dr_pt(idq)%Z,REP)
            if (down_id(idq) == idp .and. stamp_tree(idq) /= tag) then
               ! cella a monte nell'albero: invasata se la quota massima di percorso < lev
               if (max(pm,zq) < lev) then
                  stamp_tree(idq)=tag
                  call grow_res(nres+1)
                  nres=nres+1
                  rid(nres)=idq; rpm(nres)=max(pm,zq); rz(nres)=zq
               end if
            else if (stamp_tree(idq) /= tag .and. zq < lev) then
               ! cella adiacente non nell'albero visitato: e' fuori dal bacino sotteso?
               ty=catch_type(idq, idsite, tag)
               if (ty /= 1) then
                  call grow_lk(nlk+1)
                  nlk=nlk+1
                  lk_t(nlk)=int(ty,1)          ! 0 = altro bacino, 2 = rientro a valle (aggiramento)
                  lk_lvl(nlk)=max(pm,zq)
                  dr_=real(dr_pt(idq)%i,REP)*real(delta_y,REP)-rs0
                  dc_=real(dr_pt(idq)%j,REP)*real(delta_x,REP)-cs0
                  lk_p(nlk)=dr_*uur+dc_*uuc        ! >0: a valle dell'asse
                  lk_q(nlk)=dr_*vvr+dc_*vvc        ! distanza lungo l'asse
               end if
            end if
         end do
      end do
      pos=pos+1
   end do
   end subroutine reservoir

   !--------------------------------------------------------------------------
   ! destinazione della cella idq lungo fldir_ss (esito memorizzato per sezione):
   !  1 = drena alla sezione (bacino sotteso)
   !  2 = rientra nel corso d'acqua entro D_dn a valle della sezione
   !  0 = altro bacino / rientro oltre D_dn
   !--------------------------------------------------------------------------
   integer function catch_type(idq, idsite, tag)
   integer(kind=ISP), intent(in) :: idq, idsite, tag
   integer(kind=ISP) :: idw, nstep
   integer(kind=1) :: res
   real(kind=REP) :: dlim
   if (stamp_chk(idq) == tag) then
      catch_type=chk_in(idq)
      return
   end if
   dlim=real(dr_pt(idsite)%dpl,REP)-D_dn
   idw=idq; nstep=0; res=0
   do
      if (idw == idsite .or. stamp_ax(idw) == tag) then
         res=1; exit
      end if
      if (stamp_chk(idw) == tag) then
         res=chk_in(idw); exit
      end if
      if (stamp_dn(idw) == tag) then
         res=2; exit
      end if
      if (real(dr_pt(idw)%dpl,REP) < dlim) exit       ! oltre il tratto di controllo
      idw=down_id(idw)
      nstep=nstep+1
      if (idw == 0 .or. nstep > max_chain) exit
   end do
   ! memorizza l'esito lungo il percorso fino al punto di arrivo
   idw=idq; nstep=0
   do while (idw /= 0 .and. nstep <= max_chain)
      if (stamp_chk(idw) == tag) exit
      if (idw == idsite .or. stamp_dn(idw) == tag .or. stamp_ax(idw) == tag) exit
      stamp_chk(idw)=tag; chk_in(idw)=res
      idw=down_id(idw); nstep=nstep+1
   end do
   catch_type=res
   end function catch_type

   !--------------------------------------------------------------------------
   ! direzione della valle nella sezione: dal punto smooth_m a monte (lungo la
   ! cella con area drenata massima) al punto smooth_m a valle (fldir_ss)
   !--------------------------------------------------------------------------
   subroutine valley_dir(idsite, dur, duc)
   integer(kind=ISP), intent(in) :: idsite
   real(kind=REP), intent(out) :: dur, duc
   integer(kind=ISP) :: iu, idn_, ii, jj, di, dj, idq, best, nst
   real(kind=REP) :: nn
   iu=idsite
   do nst=1,max(1,nint(smooth_m/real(delta_x,REP)))
      ii=dr_pt(iu)%i; jj=dr_pt(iu)%j; best=0
      do di=-1,1
         do dj=-1,1
            if (di == 0 .and. dj == 0) cycle
            idq=cell_id(ii+di,jj+dj)
            if (idq == 0) cycle
            if (down_id(idq) /= iu) cycle
            if (best == 0) then
               best=idq
            else if (dr_pt(idq)%A_in > dr_pt(best)%A_in) then
               best=idq
            end if
         end do
      end do
      if (best == 0) exit
      iu=best
   end do
   idn_=idsite
   do nst=1,max(1,nint(smooth_m/real(delta_x,REP)))
      if (down_id(idn_) == 0) exit
      idn_=down_id(idn_)
   end do
   dur=real(dr_pt(idn_)%i-dr_pt(iu)%i,REP)*real(delta_y,REP)
   duc=real(dr_pt(idn_)%j-dr_pt(iu)%j,REP)*real(delta_x,REP)
   nn=sqrt(dur*dur+duc*duc)
   if (nn < 1.0e-9_REP) then
      dur=real(dr_pt(down_id(idsite))%i-dr_pt(idsite)%i,REP)*real(delta_y,REP)
      duc=real(dr_pt(down_id(idsite))%j-dr_pt(idsite)%j,REP)*real(delta_x,REP)
      nn=sqrt(dur*dur+duc*duc)
   end if
   dur=dur/nn; duc=duc/nn
   end subroutine valley_dir

   subroutine grow_res(nn)
   integer(kind=ISP), intent(in) :: nn
   integer(kind=ISP), dimension(:), allocatable :: ti
   real(kind=REP), dimension(:), allocatable :: tr
   integer(kind=ISP) :: nold
   if (nn <= size(rid)) return
   nold=size(rid)
   allocate(ti(2*nold)); ti(1:nold)=rid; call move_alloc(ti,rid)
   allocate(tr(2*nold)); tr(1:nold)=rpm; call move_alloc(tr,rpm)
   allocate(tr(2*nold)); tr(1:nold)=rz;  call move_alloc(tr,rz)
   end subroutine grow_res

   subroutine grow_lk(nn)
   integer(kind=ISP), intent(in) :: nn
   real(kind=REP), dimension(:), allocatable :: tr
   integer(kind=1), dimension(:), allocatable :: ti1
   integer(kind=ISP) :: nold
   if (nn <= size(lk_lvl)) return
   nold=size(lk_lvl)
   allocate(tr(2*nold)); tr(1:nold)=lk_lvl; call move_alloc(tr,lk_lvl)
   allocate(tr(2*nold)); tr(1:nold)=lk_p;   call move_alloc(tr,lk_p)
   allocate(tr(2*nold)); tr(1:nold)=lk_q;   call move_alloc(tr,lk_q)
   allocate(ti1(2*nold)); ti1(1:nold)=lk_t; call move_alloc(ti1,lk_t)
   end subroutine grow_lk

   !--------------------------------------------------------------------------
   ! ordinamento decrescente di key tramite indici (insertion sort a gap,
   ! sufficiente per qualche migliaio di sezioni)
   !--------------------------------------------------------------------------
   subroutine sort_desc(key, idx, nn)
   real(kind=REP), dimension(:), intent(in) :: key
   integer(kind=ISP), dimension(:), intent(inout) :: idx
   integer(kind=ISP), intent(in) :: nn
   integer(kind=ISP) :: gap, a, t, w
   gap=nn/2
   do while (gap > 0)
      do a=gap+1,nn
         t=idx(a)
         w=a
         do while (w > gap)
            if (key(idx(w-gap)) >= key(t)) exit
            idx(w)=idx(w-gap)
            w=w-gap
         end do
         idx(w)=t
      end do
      gap=gap/2
   end do
   end subroutine sort_desc


end subroutine dam_siting
