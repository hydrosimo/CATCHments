!-----------------------------------------------------------------------------
!
! HAND_MAP
!
! Altezza sul reticolo di drenaggio (HAND, Height Above Nearest Drainage),
! depressioni naturali e individuazione delle zone candidate ad accumulo
! o allagamento controllato. Si attiva solo se esiste il file hand.dat.
!
!  1. RETICOLO: celle con area drenata >= A_ch.
!  2. HAND e DISTANZA: per ogni cella si segue il percorso di deflusso
!     (fldir_ss, comprensivo dei collegamenti di sfioro dalle selle) fino
!     alla prima cella del reticolo (riferimento). Con memorizzazione dei
!     riferimenti il calcolo e' O(n):
!        HAND = Z - Z_rif ,  dist = dpl - dpl_rif
!     HAND < 0 indica celle piu' basse del punto di recapito (depressioni).
!  3. DEPRESSIONI: per ogni sella di sfioro di un bacino endoreico (sdl_pt
!     con id_cis_endo) si visitano a ritroso le celle con quota <= quota
!     della sella (come A_ENDO):  profondita' = Z_sella - Z.
!  4. ZONE DI ACCUMULO: celle non del reticolo con
!        HAND <= h_storage , dist <= d_max , pendenza <= slope_max
!     raggruppate per contiguita' (8 celle). Per ogni zona di area >= A_zone_min:
!        volume invasabile con tirante h_storage sul recapito:
!        V = somma max(0, h_storage - HAND) * dx * dy
!     e la cella del reticolo piu' vicina (punto di derivazione).
!
! Uscite:
!  hand.asc, hand_dist.asc, depression_depth.asc, slope.asc
!  storage_zones.asc (id zona), storage_zones.csv, depressions.csv,
!  storage_points.shp (punti di derivazione dal reticolo, con gli attributi delle zone)
!
!-----------------------------------------------------------------------------
subroutine hand_map

use pnt_net
use lm_ext
use ShapeFile, only: PolyLine, IniziaScrittura, ScriviPolyline, ChiudiScrittura
use DBF, only: DBFfile, InitDbf, Add_Record, Set_Field, Scrivi_Record, CloseDBf
use GestoreCampi, only: ResetCampi, SetCampo, CreaFileDb

implicit none

character(len=*), parameter :: cfg='hand.dat'
type(PolyLine) :: shp_p
type(DBFfile) :: shp_db

real(kind=REP) :: A_ch, h_st, d_max, s_max, A_zmin, cellA
integer :: w_slope

integer(kind=ISP), dimension(:), allocatable :: ref_id, path, que
integer(kind=ISP) :: npath, nque
real(kind=RSP), dimension(:,:), allocatable :: g_hand, g_dist, g_dep, g_slope
integer(kind=ISP), dimension(:,:), allocatable :: g_zone
logical, dimension(:), allocatable :: is_ch

integer(kind=ISP) :: cnt_el, w, r, d, k, ii, jj, di, dj, idq, cnt_sdl, idp, pos
integer(kind=ISP) :: nz, nz_ok, zid, i0, j0, iref_best
integer :: u
real(kind=REP) :: zs, area, vol, zl, zr_, zu, zd, gx, gy, dmin
real(kind=REP) :: z_area, z_vol, z_hsum, z_dsum, z_xs, z_ys, z_dep
integer(kind=ISP) :: z_n, z_ndep

if (.not. cfg_exists(cfg)) return

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mHAND and storage areas (hand.dat)...'//achar(27)//'[0m'

call read_corner_dp()

A_ch    = cfg_real(cfg,'A_ch_km2',     1.0_REP)*1.0e6_REP
h_st    = cfg_real(cfg,'h_storage',    1.0_REP)
d_max   = cfg_real(cfg,'d_max',        2000.0_REP)
s_max   = cfg_real(cfg,'slope_max',    0.02_REP)
A_zmin  = cfg_real(cfg,'A_zone_min_ha',5.0_REP)*1.0e4_REP
w_slope = nint(cfg_real(cfg,'write_slope',1.0_REP))
cellA=real(delta_x,REP)*real(delta_y,REP)

!------------------------------------------------------------ 1. reticolo
allocate(is_ch(n_drpt))
do cnt_el=1,n_drpt
   is_ch(cnt_el)=(real(dr_pt(cnt_el)%A_in+1,REP)*cellA >= A_ch)
end do
write(6,'(a,i0)') '  celle del reticolo: ',count(is_ch)

!------------------------------------------------------------ 2. riferimento sul reticolo
allocate(ref_id(n_drpt), path(4096))
ref_id=0
do cnt_el=1,n_drpt
   if (ref_id(cnt_el) /= 0) cycle
   npath=0
   w=cnt_el
   do
      if (is_ch(w)) then
         r=w; ref_id(w)=w; exit
      end if
      if (ref_id(w) /= 0) then
         r=ref_id(w); exit
      end if
      d=down_id(w)
      if (d == 0) then          ! sbocco senza reticolo: la cella e' riferimento di se stessa
         r=w; ref_id(w)=w; exit
      end if
      call push_int(path,npath,w)
      if (npath > n_drpt) then
         write(6,*) 'HAND_MAP: ciclo nel percorso di deflusso alla cella ',cnt_el,': interrotto'
         r=w; exit
      end if
      w=d
   end do
   do k=1,npath
      ref_id(path(k))=r
   end do
end do

allocate(g_hand(N,M), g_dist(N,M), g_dep(N,M))
g_hand=nodata; g_dist=nodata; g_dep=nodata
do cnt_el=1,n_drpt
   ii=dr_pt(cnt_el)%i; jj=dr_pt(cnt_el)%j
   r=ref_id(cnt_el)
   g_hand(ii,jj)=dr_pt(cnt_el)%Z-dr_pt(r)%Z
   g_dist(ii,jj)=max(0.0_RSP,dr_pt(cnt_el)%dpl-dr_pt(r)%dpl)
   g_dep(ii,jj)=0.0_RSP
end do

!------------------------------------------------------------ 3. depressioni (selle di sfioro)
allocate(que(4096))
open(newunit=u, file='depressions.csv', status='replace', action='write')
write(u,'(a)') 'saddle;X_saddle;Y_saddle;Z_saddle;n_cells;area_km2;volume_Mm3;max_depth_m'
do cnt_sdl=1,n_sdlpt
   if (.not. associated(sdl_pt(cnt_sdl)%id_cis_endo)) cycle
   zs=real(rd_pt(sdl_pt(cnt_sdl)%id_rdpt)%Z,REP)
   nque=0
   call push_int(que,nque,sdl_pt(cnt_sdl)%id_cis_endo)
   pos=1
   vol=0.0_REP; dmin=0.0_REP
   do while (pos <= nque)
      idp=que(pos)
      ii=dr_pt(idp)%i; jj=dr_pt(idp)%j
      vol=vol+max(0.0_REP,zs-real(dr_pt(idp)%Z,REP))
      dmin=max(dmin,zs-real(dr_pt(idp)%Z,REP))
      g_dep(ii,jj)=max(g_dep(ii,jj),real(max(0.0_REP,zs-real(dr_pt(idp)%Z,REP)),RSP))
      do di=-1,1
         do dj=-1,1
            if (di == 0 .and. dj == 0) cycle
            idq=cell_id(ii+di,jj+dj)
            if (idq == 0) cycle
            if (down_id(idq) == idp .and. real(dr_pt(idq)%Z,REP) <= zs) call push_int(que,nque,idq)
         end do
      end do
      pos=pos+1
   end do
   area=real(nque,REP)*cellA
   write(u,'(i0,";",f0.2,";",f0.2,";",f0.2,";",i0,";",f0.4,";",f0.4,";",f0.2)') cnt_sdl, &
        xll_d+real(rd_pt(sdl_pt(cnt_sdl)%id_rdpt)%j,REP)*0.5_REP*real(delta_x,REP), &
        yll_d+(real(N,REP)-real(rd_pt(sdl_pt(cnt_sdl)%id_rdpt)%i,REP)*0.5_REP)*real(delta_y,REP), &
        zs, nque, area/1.0e6_REP, vol*cellA/1.0e6_REP, dmin
end do
close(u)

!------------------------------------------------------------ pendenza locale (differenze centrate)
allocate(g_slope(N,M))
g_slope=nodata
do cnt_el=1,n_drpt
   ii=dr_pt(cnt_el)%i; jj=dr_pt(cnt_el)%j
   zl=zz(ii,jj-1); zr_=zz(ii,jj+1); zu=zz(ii-1,jj); zd=zz(ii+1,jj)
   gx=grad1(zl,real(dr_pt(cnt_el)%Z,REP),zr_,real(delta_x,REP))
   gy=grad1(zu,real(dr_pt(cnt_el)%Z,REP),zd,real(delta_y,REP))
   g_slope(ii,jj)=real(sqrt(gx*gx+gy*gy),RSP)
end do

!------------------------------------------------------------ 4. zone di accumulo
allocate(g_zone(N,M))
g_zone=0
nz=0
do cnt_el=1,n_drpt
   ii=dr_pt(cnt_el)%i; jj=dr_pt(cnt_el)%j
   if (g_zone(ii,jj) /= 0) cycle
   if (.not. candidate(cnt_el)) cycle
   nz=nz+1
   g_zone(ii,jj)=nz
   nque=0
   call push_int(que,nque,cnt_el)
   pos=1
   do while (pos <= nque)
      idp=que(pos)
      i0=dr_pt(idp)%i; j0=dr_pt(idp)%j
      do di=-1,1
         do dj=-1,1
            if (di == 0 .and. dj == 0) cycle
            idq=cell_id(i0+di,j0+dj)
            if (idq == 0) cycle
            if (g_zone(i0+di,j0+dj) /= 0) cycle
            if (.not. candidate(idq)) cycle
            g_zone(i0+di,j0+dj)=nz
            call push_int(que,nque,idq)
         end do
      end do
      pos=pos+1
   end do
end do
write(6,'(a,i0)') '  zone contigue candidate: ',nz

! statistiche per zona (un passaggio sulle celle), poi filtro sull'area minima
call zone_stats()

call write_asc('hand.asc', g_hand, nodata)
call write_asc('hand_dist.asc', g_dist, nodata)
call write_asc('depression_depth.asc', g_dep, nodata)
if (w_slope == 1) call write_asc('slope.asc', g_slope, nodata)
call write_asc_int('storage_zones.asc', g_zone, 0_ISP)

deallocate(is_ch, ref_id, path, que, g_hand, g_dist, g_dep, g_slope, g_zone)

write(6,*) ''//achar(27)//'[38;2;123;160;93m...HAND completed: hand.asc, storage_zones.csv, depressions.csv'//achar(27)//'[0m'

contains

   real(kind=REP) function zz(i,j)
   integer(kind=ISP), intent(in) :: i, j
   integer(kind=ISP) :: idx
   idx=cell_id(i,j)
   if (idx == 0) then
      zz=huge(1.0_REP)
   else
      zz=real(dr_pt(idx)%Z,REP)
   end if
   end function zz

   ! derivata centrata, o unilaterale se manca un vicino
   real(kind=REP) function grad1(za,z0,zb,h)
   real(kind=REP), intent(in) :: za, z0, zb, h
   if (za < 1.0e20_REP .and. zb < 1.0e20_REP) then
      grad1=(zb-za)/(2.0_REP*h)
   else if (zb < 1.0e20_REP) then
      grad1=(zb-z0)/h
   else if (za < 1.0e20_REP) then
      grad1=(z0-za)/h
   else
      grad1=0.0_REP
   end if
   end function grad1

   logical function candidate(id)
   integer(kind=ISP), intent(in) :: id
   integer(kind=ISP) :: a, b
   a=dr_pt(id)%i; b=dr_pt(id)%j
   candidate=.false.
   if (is_ch(id)) return
   if (real(g_hand(a,b),REP) > h_st) return
   if (real(g_dist(a,b),REP) > d_max) return
   if (real(g_slope(a,b),REP) > s_max) return
   candidate=.true.
   end function candidate

   subroutine zone_stats()
   real(kind=REP), dimension(:), allocatable :: s_area, s_vol, s_h, s_d, s_x, s_y, s_dmin
   integer(kind=ISP), dimension(:), allocatable :: s_n, s_ndep, s_ref, newid
   integer(kind=ISP) :: c, zi, rr
   integer :: uu
   real(kind=REP) :: hh
   if (nz == 0) then
      open(newunit=uu, file='storage_zones.csv', status='replace', action='write')
      write(uu,'(a)') 'zone;X;Y;n_cells;area_ha;volume_Mm3;mean_HAND;mean_dist_m;frac_depression;X_derivation;Y_derivation;Z_derivation;A_derivation_km2'
      close(uu)
      return
   end if
   allocate(s_area(nz),s_vol(nz),s_h(nz),s_d(nz),s_x(nz),s_y(nz),s_dmin(nz),s_n(nz),s_ndep(nz),s_ref(nz),newid(nz))
   s_area=0; s_vol=0; s_h=0; s_d=0; s_x=0; s_y=0; s_n=0; s_ndep=0; s_ref=0; s_dmin=huge(1.0_REP)
   do c=1,n_drpt
      zi=g_zone(dr_pt(c)%i,dr_pt(c)%j)
      if (zi == 0) cycle
      hh=real(g_hand(dr_pt(c)%i,dr_pt(c)%j),REP)
      s_n(zi)=s_n(zi)+1
      s_vol(zi)=s_vol(zi)+max(0.0_REP,h_st-hh)*cellA
      s_h(zi)=s_h(zi)+hh
      s_d(zi)=s_d(zi)+real(g_dist(dr_pt(c)%i,dr_pt(c)%j),REP)
      s_x(zi)=s_x(zi)+cell_x(dr_pt(c)%j)
      s_y(zi)=s_y(zi)+cell_y(dr_pt(c)%i)
      if (g_dep(dr_pt(c)%i,dr_pt(c)%j) > 0.0_RSP) s_ndep(zi)=s_ndep(zi)+1
      if (real(g_dist(dr_pt(c)%i,dr_pt(c)%j),REP) < s_dmin(zi)) then
         s_dmin(zi)=real(g_dist(dr_pt(c)%i,dr_pt(c)%j),REP)
         s_ref(zi)=ref_id(c)
      end if
   end do
   ! rinumerazione delle sole zone sopra l'area minima
   newid=0; nz_ok=0
   do zi=1,nz
      if (real(s_n(zi),REP)*cellA >= A_zmin) then
         nz_ok=nz_ok+1
         newid(zi)=nz_ok
      end if
   end do
   do c=1,n_drpt
      zi=g_zone(dr_pt(c)%i,dr_pt(c)%j)
      if (zi > 0) g_zone(dr_pt(c)%i,dr_pt(c)%j)=newid(zi)
   end do
   open(newunit=uu, file='storage_zones.csv', status='replace', action='write')
   write(uu,'(a)') 'zone;X;Y;n_cells;area_ha;volume_Mm3;mean_HAND;mean_dist_m;frac_depression;X_derivation;Y_derivation;Z_derivation;A_derivation_km2'
   do zi=1,nz
      if (newid(zi) == 0) cycle
      rr=s_ref(zi)
      write(uu,'(i0,";",f0.2,";",f0.2,";",i0,";",f0.2,";",f0.4,";",f0.3,";",f0.1,";",f0.3,";",f0.2,";",f0.2,";",f0.2,";",f0.3)') &
           newid(zi), s_x(zi)/s_n(zi), s_y(zi)/s_n(zi), s_n(zi), real(s_n(zi),REP)*cellA/1.0e4_REP, s_vol(zi)/1.0e6_REP, &
           s_h(zi)/s_n(zi), s_d(zi)/s_n(zi), real(s_ndep(zi),REP)/real(s_n(zi),REP), &
           cell_x(dr_pt(rr)%j), cell_y(dr_pt(rr)%i), real(dr_pt(rr)%Z,REP), real(dr_pt(rr)%A_in+1,REP)*cellA/1.0e6_REP
   end do
   close(uu)
   ! storage_points.shp: punto di derivazione dal reticolo per ogni zona, con gli attributi della zona
   call IniziaScrittura('storage_points',1)
   call ResetCampi()
   call SetCampo('zone','N',8,0)
   call SetCampo('Xc_zone','F',12,2)
   call SetCampo('Yc_zone','F',12,2)
   call SetCampo('area_ha','F',10,2)
   call SetCampo('vol_Mm3','F',12,4)
   call SetCampo('mean_HAND','F',8,3)
   call SetCampo('mean_dist','F',10,1)
   call SetCampo('frac_dep','F',6,3)
   call SetCampo('Z_deriv','F',10,2)
   call SetCampo('A_der_km2','F',10,3)
   if (.not. CreaFileDb('storage_points.DBF')) stop 'hand_map: creazione storage_points.DBF fallita'
   call InitDbf('storage_points.DBF', shp_db, ConsentiScrittura=.true.)
   do zi=1,nz
      if (newid(zi) == 0) cycle
      rr=s_ref(zi)
      allocate(shp_p%Points(1))
      shp_p%ShapeType=1; shp_p%numPoints=1; shp_p%numParts=1
      shp_p%Points(1)%x=cell_x(dr_pt(rr)%j); shp_p%Points(1)%y=cell_y(dr_pt(rr)%i)
      call ScriviPolyline(shp_p)
      deallocate(shp_p%Points)
      call Add_Record(shp_db)
      call Set_Field(shp_db,'zone',int(newid(zi)))
      call Set_Field(shp_db,'Xc_zone',real(s_x(zi)/s_n(zi)))
      call Set_Field(shp_db,'Yc_zone',real(s_y(zi)/s_n(zi)))
      call Set_Field(shp_db,'area_ha',real(real(s_n(zi),REP)*cellA/1.0e4_REP))
      call Set_Field(shp_db,'vol_Mm3',real(s_vol(zi)/1.0e6_REP))
      call Set_Field(shp_db,'mean_HAND',real(s_h(zi)/s_n(zi)))
      call Set_Field(shp_db,'mean_dist',real(s_d(zi)/s_n(zi)))
      call Set_Field(shp_db,'frac_dep',real(real(s_ndep(zi),REP)/real(s_n(zi),REP)))
      call Set_Field(shp_db,'Z_deriv',real(dr_pt(rr)%Z))
      call Set_Field(shp_db,'A_der_km2',real(real(dr_pt(rr)%A_in+1,REP)*cellA/1.0e6_REP))
      call Scrivi_Record(shp_db)
   end do
   call ChiudiScrittura()
   call CloseDBf(shp_db)
   write(6,'(a,i0)') '  zone di accumulo con area >= A_zone_min: ',nz_ok
   deallocate(s_area,s_vol,s_h,s_d,s_x,s_y,s_dmin,s_n,s_ndep,s_ref,newid)
   end subroutine zone_stats

end subroutine hand_map
