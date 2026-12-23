!-----------------------------------------------------------------------------
! GEOM_GEN
!
! Channel geometry parameters W_R0_sn_c and P_R0_sn_c from cross sections
! extracted automatically from a high resolution DTM (e.g. LiDAR 1 m).
!
! The program is run in the run folder, before PAR_GEN. It reads
!    input_geom.dat      name of the DTM and a few options (new file)
!    input_dhm.dat       grid of the model (only read)
!    thalweg_pnt.bin, node.bin, link.bin   channel network (only read)
!    constant_mph.dat    b1_sn_c, d1_sn_c, b2_sn_c, d2_sn_c, rkS_sf_c
! and writes
!    geom_sections.csv   one row for each cross section
!    geom_ini.dat        the result and the details
!    constant_mph.dat    only the values of W_R0_sn_c and P_R0_sn_c are replaced
!                        (if "Aggiorna constant_mph" = 1, default); the previous
!                        file is saved in constant_mph_prev.dat
!
! Method. In SF the width and the wetted perimeter of a link are
!    W = W_R0_sn_c * RA**(b2_sn_c-b1_sn_c) * Q**b1_sn_c
!    P = P_R0_sn_c * RA**(d2_sn_c-d1_sn_c) * Q**d1_sn_c
! with RA computed as in sf.f90 (see ra_code below). Here, along every link
! with a drained area larger than a threshold, cross sections are cut in the
! DTM at a constant spacing. For each section the water level is raised step
! by step: wetted area, top width and wetted perimeter are measured on the DTM
! and the discharge is computed with the Strickler formula, with the same
! rkS_sf_c and the same slope of the link used by SF. The two laws above are
! then fitted (exponents as in constant_mph.dat) on the range of discharges
! between 5% and 100% of the reference discharge of the section, which is the
! reference discharge at the outlet scaled with the drained area. Each section
! gives a value of W_R0_sn_c and P_R0_sn_c: the result is the median.
!
! The DTM must be a GeoTIFF without compression (strips or tiles, 1 band), in
! the same coordinate system of the model grid.
!
! Roughness (optional, "Scabrezza da copertura del suolo" = 1). The land cover
! at 10 m (Sentinel-2 10m Land Use/Land Cover, produced with a deep learning
! model by Impact Observatory, Microsoft and Esri, CC BY 4.0) is downloaded with
! curl for the area of the channels. Each sample of a cross section takes the
! Manning coefficient of its class (table in input_geom.dat) and the roughness
! of the section is the composite value on the wetted perimeter (Horton-
! Einstein) at the reference discharge. rkS_sf_c is the mean of the sections
! taken on rkS**(-3/5), that keeps the travel time of the flood wave; the
! geometry is then computed with this value, and rkS_sf_c is replaced in
! constant_mph.dat together with W_R0_sn_c and P_R0_sn_c.
!-----------------------------------------------------------------------------

program geom_gen

use iso_fortran_env

implicit none

integer, parameter :: nq=10                    ! discharges used for the fit of a section
real(real64), parameter :: dh=0.05D0           ! step of the water level (m)
real(real64), parameter :: h_max=20.0D0        ! maximum water depth explored (m)
real(real64), parameter :: q_lo=0.05D0         ! lower limit of the fit, fraction of the reference discharge
real(real64), parameter :: q_min_frac=0.5D0    ! a section is used if it contains at least this fraction
real(real64), parameter :: dir_len=75.0D0      ! half length used for the direction of the channel (m)

character(len=512) :: cval, dtm_file
character(len=16) :: cw, cp
integer :: ios, i_upd, iu
logical :: found

! model grid and parameters
real(real64) :: dx, dy, xll, yll
integer :: nrows, ncols
real(real64) :: b1, d1, b2, d2, rks, w_old, p_old
real(real64) :: a_min, sec_step, hw, q_ref

! network
integer(int32), allocatable :: ib(:), pt_i(:), pt_j(:), pt_a(:)
integer(int64) :: n_pt, n_node, n_link, fsz, o, k, l, n, m, tmp, tot_pt, l_out
integer(int64), allocatable :: nd_tw(:), lk_npt(:), lk_first(:), lk_start(:), lk_end(:), lk_pt(:), i8(:)
real(real64), allocatable :: nd_z(:), lk_len(:), lk_slope(:)
real(real64) :: a_out, a_basin, a_start, ra_true, ra_code, slope_s, zlow

! DTM (GeoTIFF)
integer :: tu, t_bits, t_fmt, t_bps
logical :: t_big, t_tiled, t_has_nd
integer(int64) :: t_w, t_h, t_rps, t_tw, t_th, t_ntx
integer(int64), allocatable :: t_off(:)
real(real64) :: t_x0, t_y0, t_sx, t_sy, t_nd, ds
real(real32), allocatable :: win(:,:)
integer(int64) :: wc0, wc1, wr0, wr1

! sections
integer :: ns, ns_max, n_ok, n_open, n_out, m_dir, kk, ka, kb, flag, i, j
integer, allocatable :: s_link(:), s_flag(:), idx(:)
real(real64), allocatable :: s_x(:), s_y(:), s_area(:), s_slope(:), s_zmin(:), s_qref(:), s_qreach(:)
real(real64), allocatable :: s_wref(:), s_pref(:), s_href(:), s_w0(:), s_p0(:), cum(:), px(:), py(:), v(:)
real(real64) :: target, ux, uy, un, xt, yt, zmin, qreach, wref, pref, href, wfit, pfit
real(real64) :: w_new, p_new, w16, w84, p16, p84, ra_out
real(real64) :: sw(3,3), rw(3), rp(3), cfw(3), cfp(3)
logical :: fit_ok

! roughness from the land cover (optional)
real(real64), parameter :: lc_cs=10.0D0        ! cell of the land cover (m)
integer, parameter :: lc_chunk=3000            ! maximum size of one download (cells)
character(len=*), parameter :: lc_url='https://ic.imagery1.arcgis.com/arcgis/rest/services/'// &
   & 'Sentinel2_10m_LandCover/ImageServer/exportImage'
integer :: i_rough, zone, lc_nx, lc_ny
integer(int8), allocatable :: lc(:,:)
logical :: south, use_lc
real(real64) :: man(0:255), cl_len(0:255), lc_x0, lc_y1, rks_old, ks16, ks84, ksec
real(real64), allocatable :: s_ks(:)
character(len=16) :: ck

write(6,*) ' '
write(6,*) 'GEOM_GEN: channel geometry (W_R0_sn_c, P_R0_sn_c) from a high resolution DTM'
write(6,*) ' '

!-----------------------------------------------------------------------------
! input_geom.dat

call get_txt('input_geom.dat','File DTM',cval)
dtm_file=adjustl(cval)
if (len_trim(dtm_file)==0) then
   write(6,*) 'input_geom.dat: the name of the DTM is missing'
   stop
end if
call get_txt('input_geom.dat','Area drenata minima',cval)
read(cval,*,iostat=ios) a_min
if (ios/=0.or.a_min<0.0D0) a_min=10.0D0
call get_txt('input_geom.dat','Passo delle sezioni',cval)
read(cval,*,iostat=ios) sec_step
if (ios/=0.or.sec_step<=0.0D0) sec_step=200.0D0
call get_txt('input_geom.dat','Semi-larghezza delle sezioni',cval)
read(cval,*,iostat=ios) hw
if (ios/=0.or.hw<=0.0D0) hw=150.0D0
call get_txt('input_geom.dat','Portata di riferimento',cval)
read(cval,*,iostat=ios) q_ref
if (ios/=0.or.q_ref<=0.0D0) then
   write(6,*) 'input_geom.dat: the reference discharge at the outlet must be positive'
   stop
end if

! roughness from the land cover: optional lines, without them the program works as before
i_rough=0
call get_txt('input_geom.dat','Scabrezza da copertura del suolo',cval,found)
if (found) then
   read(cval,*,iostat=ios) i_rough
   if (ios/=0) i_rough=0
end if
if (i_rough==1) then
   call get_txt('input_geom.dat','Fuso UTM',cval)
   read(cval,*,iostat=ios) zone
   if (ios/=0.or.zone<1.or.zone>60) then
      write(6,*) 'input_geom.dat: wrong UTM zone'
      stop
   end if
   call get_txt('input_geom.dat','Emisfero',cval)
   cval=adjustl(cval)
   south=(cval(1:1)=='S'.or.cval(1:1)=='s')
   ! Manning coefficient of the classes of the land cover (class number of the map)
   man=0.050D0
   call get_man('Manning acqua',1,0.035D0)
   call get_man('Manning alberi',2,0.100D0)
   call get_man('Manning vegetazione allagata',4,0.070D0)
   call get_man('Manning colture',5,0.040D0)
   call get_man('Manning edificato',7,0.080D0)
   call get_man('Manning suolo nudo',8,0.035D0)
   call get_man('Manning prati e arbusti',11,0.050D0)
end if

!-----------------------------------------------------------------------------
! input_dhm.dat and constant_mph.dat (only read)

call get_txt('input_dhm.dat','Grid spacing along the x-direction',cval)
read(cval,*) dx
call get_txt('input_dhm.dat','Grid spacing along the y-direction',cval)
read(cval,*) dy
call get_txt('input_dhm.dat','Number of row, DEM size along the y-direction',cval)
read(cval,*) nrows
call get_txt('input_dhm.dat','Number of column, DEM size along the x-direction',cval)
read(cval,*) ncols
call get_txt('input_dhm.dat','X low left corner coordinate',cval)
read(cval,*) xll
call get_txt('input_dhm.dat','Y low left corner coordinate',cval)
read(cval,*) yll

call get_txt('constant_mph.dat','W_R0_sn_c',cval)
read(cval,*) w_old
call get_txt('constant_mph.dat','P_R0_sn_c',cval)
read(cval,*) p_old
call get_txt('constant_mph.dat','b1_sn_c',cval)
read(cval,*) b1
call get_txt('constant_mph.dat','d1_sn_c',cval)
read(cval,*) d1
call get_txt('constant_mph.dat','b2_sn_c',cval)
read(cval,*) b2
call get_txt('constant_mph.dat','d2_sn_c',cval)
read(cval,*) d2
call get_txt('constant_mph.dat','rkS_sf_c',cval)
read(cval,*) rks

!-----------------------------------------------------------------------------
! thalweg_pnt.bin: row, column and drained area (cells) of the thalweg points

inquire(file='thalweg_pnt.bin',size=fsz,exist=found)
if (.not.found) then
   write(6,*) 'File thalweg_pnt.bin not found in the run folder'
   stop
end if
allocate(ib(fsz/4))
open(newunit=iu,file='thalweg_pnt.bin',access='stream',form='unformatted',status='old',action='read')
read(iu,iostat=ios) ib
close(iu)
if (ios/=0) then
   write(6,*) 'Error reading thalweg_pnt.bin'
   stop
end if
n_pt=ib(1)
allocate(pt_i(n_pt),pt_j(n_pt),pt_a(n_pt))
o=2
do k=1,n_pt
   pt_i(k)=ib(o+2)
   pt_j(k)=ib(o+3)
   pt_a(k)=ib(o+7)
   o=o+11+max(ib(o+11),0)
end do
deallocate(ib)

!-----------------------------------------------------------------------------
! node.bin: thalweg point and elevation of the nodes

open(newunit=iu,file='node.bin',access='stream',form='unformatted',status='old',action='read',iostat=ios)
if (ios/=0) then
   write(6,*) 'File node.bin not found in the run folder'
   stop
end if
read(iu) n_node
allocate(nd_tw(n_node),nd_z(n_node))
do k=1,n_node
   read(iu) tmp               ! id_node
   read(iu) nd_tw(k)
   read(iu) n                 ! n_lkin
   if (n>0) then
      allocate(i8(n))
      read(iu) i8
      deallocate(i8)
   end if
   read(iu) tmp               ! id_lkout
   read(iu) nd_z(k)
   read(iu) n                 ! dim_dac
   if (n>0) then
      allocate(i8(2*n))
      read(iu) i8
      deallocate(i8)
   end if
end do
close(iu)

!-----------------------------------------------------------------------------
! link.bin: points, end nodes, length and slope of the links (two passes)

open(newunit=iu,file='link.bin',access='stream',form='unformatted',status='old',action='read',iostat=ios)
if (ios/=0) then
   write(6,*) 'File link.bin not found in the run folder'
   stop
end if
read(iu) n_link
allocate(lk_npt(n_link),lk_first(n_link),lk_start(n_link),lk_end(n_link),lk_len(n_link),lk_slope(n_link))
do m=1,2
   if (m==2) then
      allocate(lk_pt(tot_pt))
      rewind(iu)
      read(iu) n_link
   end if
   tot_pt=0
   do l=1,n_link
      read(iu) tmp            ! id_link
      read(iu) lk_npt(l)
      lk_first(l)=tot_pt+1
      if (lk_npt(l)>0) then
         allocate(i8(lk_npt(l)))
         read(iu) i8
         if (m==2) lk_pt(tot_pt+1:tot_pt+lk_npt(l))=i8
         deallocate(i8)
      end if
      tot_pt=tot_pt+lk_npt(l)
      read(iu) lk_start(l)
      read(iu) lk_end(l)
      read(iu) lk_len(l)
      read(iu) lk_slope(l)
      read(iu) n              ! dim_dac
      if (n>0) then
         allocate(i8(2*n))
         read(iu) i8
         deallocate(i8)
      end if
   end do
end do
close(iu)

! outlet link as in sf.f90: the link with the lowest start node
l_out=1
zlow=nd_z(lk_start(1))
do l=2,n_link
   if (nd_z(lk_start(l))<zlow) then
      zlow=nd_z(lk_start(l))
      l_out=l
   end if
end do
a_out=real(pt_a(nd_tw(lk_end(l_out))),real64)
a_basin=(a_out+1.0D0)*dx*dy
write(6,'(A,I6,A,I6)') ' links: ',n_link,'    nodes: ',n_node
write(6,'(A,F10.2)') ' basin area at the outlet (km2): ',a_basin/1.0D6

!-----------------------------------------------------------------------------
! land cover (only if the roughness is requested), then DTM

if (i_rough==1) call load_landcover

call tif_open(trim(dtm_file))
ds=t_sx
write(6,'(A,A)') ' DTM: ',trim(dtm_file)
write(6,'(A,I7,A,I7,A,F6.2,A)') ' DTM size: ',t_w,' x',t_h,'   cell ',t_sx,' m'
write(6,*) ' '

!-----------------------------------------------------------------------------
! cross sections

ns_max=0
do l=1,n_link
   ns_max=ns_max+int(lk_len(l)/sec_step)+2
end do
allocate(s_link(ns_max),s_flag(ns_max),s_x(ns_max),s_y(ns_max),s_area(ns_max),s_slope(ns_max))
allocate(s_zmin(ns_max),s_qref(ns_max),s_qreach(ns_max),s_wref(ns_max),s_pref(ns_max),s_href(ns_max))
allocate(s_w0(ns_max),s_p0(ns_max),s_ks(ns_max))
s_ks=0.0D0
m_dir=max(1,nint(dir_len/dx))
rks_old=rks
use_lc=.false.

if (i_rough==1) then
   ! first pass: discharges with the roughness of the land cover, section by section
   use_lc=.true.
   cl_len=0.0D0
   call all_sections
   use_lc=.false.
   n_ok=count(s_flag(1:ns)==0)
   if (n_ok<5) then
      write(6,*) 'Too few valid sections: constant_mph.dat NOT modified.'
      write(6,*) 'Check the DTM (extent, coordinate system) and the options in input_geom.dat.'
      call write_csv
      stop
   end if
   allocate(v(n_ok))
   j=0
   do i=1,ns
      if (s_flag(i)==0) then
         j=j+1
         v(j)=s_ks(i)
      end if
   end do
   call sort(v,n_ok)
   ! uniform value that keeps the travel time of the flood wave: in MC_SF the
   ! celerity is proportional to rkS**(3/5), so the mean is taken on rkS**(-3/5)
   rks=(sum(v**(-0.6D0))/n_ok)**(-1.0D0/0.6D0)
   ks16=pctl(v,n_ok,0.16D0)
   ks84=pctl(v,n_ok,0.84D0)
   deallocate(v)
   ! the value is rounded as it is written in constant_mph.dat
   write(ck,'(F12.1)') rks
   ck=adjustl(ck)
   read(ck,*) rks
   write(6,'(A,A,A,F6.1,A,F6.1,A)') ' rkS_sf_c from the land cover = ',trim(ck),'     (16th-84th perc. ',ks16,' -',ks84,')'
   write(6,*) ' '
end if

! geometry with a uniform roughness, as in SF
call all_sections
close(tu)

n_ok=count(s_flag(1:ns)==0)
n_open=count(s_flag(1:ns)==1)
n_out=count(s_flag(1:ns)==2)
write(6,'(A,I6)') ' cross sections                       : ',ns
write(6,'(A,I6)') ' used                                 : ',n_ok
write(6,'(A,I6)') ' not used, wider than the section     : ',n_open
write(6,'(A,I6)') ' not used, outside the DTM or no data : ',n_out
if (n_ok<5) then
   write(6,*) ' '
   write(6,*) 'Too few valid sections: constant_mph.dat NOT modified.'
   write(6,*) 'Check the DTM (extent, coordinate system) and the options in input_geom.dat.'
   call write_csv
   stop
end if

!-----------------------------------------------------------------------------
! result: median of the sections (16th and 84th percentiles as spread)

allocate(v(n_ok),idx(n_ok))
j=0
do i=1,ns
   if (s_flag(i)==0) then
      j=j+1
      v(j)=s_w0(i)
   end if
end do
call sort(v,n_ok)
w_new=pctl(v,n_ok,0.50D0)
w16=pctl(v,n_ok,0.16D0)
w84=pctl(v,n_ok,0.84D0)
j=0
do i=1,ns
   if (s_flag(i)==0) then
      j=j+1
      v(j)=s_p0(i)
   end if
end do
call sort(v,n_ok)
p_new=pctl(v,n_ok,0.50D0)
p16=pctl(v,n_ok,0.16D0)
p84=pctl(v,n_ok,0.84D0)

! free fit of coefficient and exponents (only as information)
call solve3(sw,rw,cfw,fit_ok)
if (fit_ok) call solve3(sw,rp,cfp,fit_ok)

ra_out=a_out*dx*dy/a_basin
write(cw,'(F12.2)') w_new
write(cp,'(F12.2)') p_new
cw=adjustl(cw)
cp=adjustl(cp)

call write_csv

open(newunit=iu,file='geom_ini.dat',status='replace',action='write')
write(iu,'(A)') '--------------------------------------------------------------------------------'
write(iu,'(A)') '! GEOM_GEN: channel geometry from the cross sections of the DTM'
write(iu,'(A)') '--------------------------------------------------------------------------------'
write(iu,'(A,A)') 'W_R0_sn_c =                ',trim(cw)
write(iu,'(A,A)') 'P_R0_sn_c =                ',trim(cp)
if (i_rough==1) write(iu,'(A,A)') 'rkS_sf_c =                 ',trim(ck)
write(iu,'(A)') '--------------------------------------------------------------------------------'
write(iu,'(A,A)') '! DTM                                   : ',trim(dtm_file)
write(iu,'(A,F8.2)') '! DTM cell (m)                          : ',t_sx
write(iu,'(A,F8.2)') '! minimum drained area (km2)            : ',a_min
write(iu,'(A,F8.1)') '! spacing of the sections (m)           : ',sec_step
write(iu,'(A,F8.1)') '! half width of the sections (m)        : ',hw
write(iu,'(A,F8.1)') '! reference discharge at the outlet     : ',q_ref
if (i_rough==1) then
   write(iu,'(A,F8.1)') '! rkS_sf_c used (from the land cover)   : ',rks
else
   write(iu,'(A,F8.2)') '! rkS_sf_c used (constant_mph)          : ',rks
end if
write(iu,'(A,4F6.2)') '! b1, b2, d1, d2 used (constant_mph)    : ',b1,b2,d1,d2
write(iu,'(A,I6,A,I6)') '! sections used / total                 : ',n_ok,' /',ns
write(iu,'(A,I6)') '! not used, wider than the section      : ',n_open
write(iu,'(A,I6)') '! not used, outside the DTM or no data  : ',n_out
write(iu,'(A,F9.2,A,F9.2,A,F9.2,A)') '! W_R0_sn_c median (16th - 84th perc.)  : ',w_new,'  (',w16,' -',w84,')'
write(iu,'(A,F9.2,A,F9.2,A,F9.2,A)') '! P_R0_sn_c median (16th - 84th perc.)  : ',p_new,'  (',p16,' -',p84,')'
write(iu,'(A,F9.2,A,F9.2)') '! previous values in constant_mph       : ',w_old,' ,',p_old
write(iu,'(A)') '!'
write(iu,'(A,F8.1,A)') '! width at the outlet for the reference discharge (',q_ref,' m3/s), as computed by SF:'
write(iu,'(A,F9.1,A,F9.1)') '!    new values (m)  W = ',w_new*ra_out**(b2-b1)*q_ref**b1, &
   & '    P = ',p_new*ra_out**(d2-d1)*q_ref**d1
write(iu,'(A,F9.1,A,F9.1)') '!    old values (m)  W = ',w_old*ra_out**(b2-b1)*q_ref**b1, &
   & '    P = ',p_old*ra_out**(d2-d1)*q_ref**d1
write(iu,'(A)') '!'
write(iu,'(A)') '! In sf.f90 RA is the number of cells drained by the start node of the link'
write(iu,'(A)') '! divided by the area of the basin in m2: the same expression is used here, so'
write(iu,'(A)') '! that the values above give in SF the widths measured on the DTM.'
if (fit_ok) then
   write(iu,'(A)') '!'
   write(iu,'(A)') '! Only as information, exponents that fit the sections best (NOT written anywhere):'
   write(iu,'(A,F6.2,A,F6.2)') '!    b1_sn_c = ',cfw(2),'    b2_sn_c = ',cfw(2)+cfw(3)
   write(iu,'(A,F6.2,A,F6.2)') '!    d1_sn_c = ',cfp(2),'    d2_sn_c = ',cfp(2)+cfp(3)
end if
if (i_rough==1) then
   write(iu,'(A)') '!'
   write(iu,'(A)') '! Roughness from the land cover at 10 m (Sentinel-2 10m Land Use/Land Cover,'
   write(iu,'(A)') '! Impact Observatory, Microsoft, Esri, CC BY 4.0), composite on the wetted perimeter'
   write(iu,'(A)') '! rkS_sf_c = mean of the sections on rkS**(-3/5), that keeps the travel time of the wave'
   write(iu,'(A,F7.1,A,F7.1,A,F7.1,A)') '! rkS_sf_c (16th - 84th perc. sections) : ',rks,'  (',ks16,' -',ks84,')'
   write(iu,'(A,F7.3)') '! equivalent Manning coefficient        : ',1.0D0/rks
   write(iu,'(A,F7.1)') '! previous value in constant_mph        : ',rks_old
   write(iu,'(A)') '! class                    Manning   share of the wetted width (%)'
   call write_class(iu,'water                 ',1)
   call write_class(iu,'trees                 ',2)
   call write_class(iu,'flooded vegetation    ',4)
   call write_class(iu,'crops                 ',5)
   call write_class(iu,'built area            ',7)
   call write_class(iu,'bare ground           ',8)
   call write_class(iu,'rangeland             ',11)
end if
write(iu,'(A)') '! Details of every section in geom_sections.csv'
write(iu,'(A)') '--------------------------------------------------------------------------------'
close(iu)

write(6,*) ' '
write(6,'(A,A,A,F8.2,A,F8.2,A)') ' W_R0_sn_c =                ',trim(cw),'     (16th-84th perc. ',w16,' -',w84,')'
write(6,'(A,A,A,F8.2,A,F8.2,A)') ' P_R0_sn_c =                ',trim(cp),'     (16th-84th perc. ',p16,' -',p84,')'
write(6,'(A,F8.2,A,F8.2)') ' previous values:           ',w_old,' ,',p_old
if (i_rough==1) then
   write(6,'(A,A)') ' rkS_sf_c =                 ',trim(ck)
   write(6,'(A,F8.1)') ' previous value:            ',rks_old
end if
write(6,*) ' '

!-----------------------------------------------------------------------------
! update of constant_mph.dat (only the values computed here, the rest of the
! file is kept byte by byte; the previous file is saved in constant_mph_prev.dat)

call get_txt('input_geom.dat','Aggiorna constant_mph.dat',cval,found)
if (.not. found) call get_txt('input_geom.dat','Aggiorna constant_mph',cval,found)
i_upd=1
if (found) then
   read(cval,*,iostat=ios) i_upd
   if (ios/=0) i_upd=1
end if
if (i_upd==1) then
   call update_constant(trim(cw),trim(cp))
   write(6,*) 'constant_mph.dat updated (previous file saved in constant_mph_prev.dat).'
   write(6,*) 'Now run PAR_GEN, SF.'
else
   write(6,*) 'Result written in geom_ini.dat: copy the values in constant_mph.dat,'
   write(6,*) 'then run PAR_GEN, SF.'
end if

contains

!-----------------------------------------------------------------------------
! all the cross sections of the links with a drained area above the threshold

subroutine all_sections

ns=0
sw=0.0D0
rw=0.0D0
rp=0.0D0

do l=1,n_link
   n=lk_npt(l)
   if (n<3) cycle
   a_start=real(pt_a(nd_tw(lk_start(l))),real64)
   ra_true=a_start/(a_out+1.0D0)
   if (ra_true*a_basin<a_min*1.0D6) cycle
   if (lk_slope(l)<=0.0D0) cycle
   ra_code=a_start*dx*dy/a_basin        ! as in sf.f90 (corrected): RA = ratio of the areas in m2
   slope_s=sin(atan(lk_slope(l)))       ! as in mc_sf.f90

   allocate(px(n),py(n),cum(n))
   do k=1,n
      px(k)=xll+(pt_j(lk_pt(lk_first(l)+k-1))-0.5D0)*dx
      py(k)=yll+(nrows-pt_i(lk_pt(lk_first(l)+k-1))+0.5D0)*dy
   end do
   cum(1)=0.0D0
   do k=2,n
      cum(k)=cum(k-1)+sqrt((px(k)-px(k-1))**2+(py(k)-py(k-1))**2)
   end do

   target=min(sec_step,cum(n))/2.0D0
   kk=1
   do while (target<cum(n))
      do while (kk<n.and.cum(kk)<target)
         kk=kk+1
      end do
      ka=max(1,kk-m_dir)
      kb=min(int(n),kk+m_dir)
      ux=px(kb)-px(ka)
      uy=py(kb)-py(ka)
      un=sqrt(ux**2+uy**2)
      if (un>0.0D0) then
         ! unit vector across the channel
         call section(px(kk),py(kk),-uy/un,ux/un,q_ref*ra_true,slope_s,log(ra_true), &
            &         flag,xt,yt,zmin,qreach,wref,pref,href,wfit,pfit)
         ns=ns+1
         s_link(ns)=int(l)
         s_flag(ns)=flag
         s_x(ns)=xt
         s_y(ns)=yt
         s_area(ns)=ra_true*a_basin/1.0D6
         s_slope(ns)=lk_slope(l)
         s_zmin(ns)=zmin
         s_qref(ns)=q_ref*ra_true
         s_qreach(ns)=qreach
         s_wref(ns)=wref
         s_pref(ns)=pref
         s_href(ns)=href
         s_w0(ns)=0.0D0
         s_p0(ns)=0.0D0
         if (flag==0) then
            s_w0(ns)=wfit/ra_code**(b2-b1)
            s_p0(ns)=pfit/ra_code**(d2-d1)
            if (use_lc) s_ks(ns)=ksec
         end if
      end if
      target=target+sec_step
   end do
   deallocate(px,py,cum)
end do
end subroutine all_sections

!-----------------------------------------------------------------------------
! Manning coefficient of a class, from input_geom.dat if the line is present

subroutine get_man(label,icl,def)
character(len=*), intent(IN) :: label
integer, intent(IN) :: icl
real(real64), intent(IN) :: def
character(len=64) :: cv
logical :: fnd
integer :: io
real(real64) :: val
man(icl)=def
call get_txt('input_geom.dat',label,cv,fnd)
if (.not.fnd) return
read(cv,*,iostat=io) val
if (io==0.and.val>0.0D0) man(icl)=val
end subroutine get_man

subroutine write_class(iuw,cname,icl)
integer, intent(IN) :: iuw, icl
character(len=*), intent(IN) :: cname
real(real64) :: tot
tot=max(sum(cl_len),1.0D-9)
write(iuw,'(A,A,F9.3,F12.1)') '!    ',cname,man(icl),100.0D0*cl_len(icl)/tot
end subroutine write_class

!-----------------------------------------------------------------------------
! download of the land cover for the area of the channels, in pieces of at
! most lc_chunk cells, and loading in lc (row 1 = north)

subroutine load_landcover
character(len=2048) :: cmd
character(len=64) :: fn
real(real64) :: xmin, xmax, ymin, ymax, pad, x, y, xa, xb, ya, yb
integer :: epsg, ix, iy, cx, cy, np, istat, ic
integer(int64) :: ll, kp, r
real(real32), allocatable :: buf(:)

xmin=huge(1.0D0)
ymin=huge(1.0D0)
xmax=-huge(1.0D0)
ymax=-huge(1.0D0)
do ll=1,n_link
   if (lk_npt(ll)<3.or.lk_slope(ll)<=0.0D0) cycle
   if (real(pt_a(nd_tw(lk_start(ll))),real64)*dx*dy<a_min*1.0D6) cycle
   do kp=lk_first(ll),lk_first(ll)+lk_npt(ll)-1
      x=xll+(pt_j(lk_pt(kp))-0.5D0)*dx
      y=yll+(nrows-pt_i(lk_pt(kp))+0.5D0)*dy
      xmin=min(xmin,x)
      xmax=max(xmax,x)
      ymin=min(ymin,y)
      ymax=max(ymax,y)
   end do
end do
if (xmax<xmin) then
   write(6,*) 'No link with a drained area above the threshold'
   stop
end if
pad=1.5D0*hw+10.0D0*lc_cs
lc_x0=floor((xmin-pad)/lc_cs)*lc_cs
lc_y1=ceiling((ymax+pad)/lc_cs)*lc_cs
lc_nx=ceiling((xmax+pad-lc_x0)/lc_cs)
lc_ny=ceiling((lc_y1-(ymin-pad))/lc_cs)
allocate(lc(lc_nx,lc_ny))
lc=0_int8
epsg=32600+zone
if (south) epsg=32700+zone

write(6,*) 'download of the land cover (Sentinel-2 10 m) ...'
call execute_command_line('if not exist geom_gen_download mkdir geom_gen_download',exitstat=istat,cmdstat=ic)
np=0
do iy=0,lc_ny-1,lc_chunk
   do ix=0,lc_nx-1,lc_chunk
      cx=min(lc_chunk,lc_nx-ix)
      cy=min(lc_chunk,lc_ny-iy)
      xa=lc_x0+ix*lc_cs
      xb=xa+cx*lc_cs
      yb=lc_y1-iy*lc_cs
      ya=yb-cy*lc_cs
      np=np+1
      write(fn,'(A,I0,A)') 'geom_gen_download\landcover_',np,'.tif'
      write(cmd,'(A,A,A,A,A,F0.1,",",F0.1,",",F0.1,",",F0.1,A,I0,A,I0,A,I0,",",I0,A)') &
         & 'curl -s -f -o ',trim(fn),' "',lc_url,'?bbox=',xa,ya,xb,yb,'&bboxSR=',epsg,'&imageSR=',epsg, &
         & '&size=',cx,cy,'&format=tiff&pixelType=U8&interpolation=RSP_NearestNeighbor&f=image"'
      call execute_command_line(trim(cmd),exitstat=istat,cmdstat=ic)
      if (ic/=0.or.istat/=0) then
         write(6,*) 'Download of the land cover failed (curl exit code ',istat,').'
         write(6,*) 'Check the internet connection. constant_mph.dat NOT modified.'
         stop
      end if
      call tif_open(trim(fn))
      if (t_w/=cx.or.t_h/=cy) then
         write(6,*) 'Land cover: the downloaded image has not the requested size. constant_mph.dat NOT modified.'
         stop
      end if
      allocate(buf(0:cx-1))
      do r=0,cy-1
         call read_seg(r,0_int64,int(cx-1,int64),buf)
         lc(ix+1:ix+cx,iy+r+1)=int(merge(nint(buf),0,buf<127.5),int8)
      end do
      deallocate(buf)
      close(tu)
   end do
end do
write(6,'(A,I6,A,I6,A)') ' land cover: ',lc_nx,' x',lc_ny,' cells of 10 m'
end subroutine load_landcover

! class of the land cover at (x,y); 0 outside
function lc_class(x,y)
real(real64), intent(IN) :: x, y
integer :: lc_class, c, r
lc_class=0
c=int((x-lc_x0)/lc_cs)+1
r=int((lc_y1-y)/lc_cs)+1
if (c<1.or.c>lc_nx.or.r<1.or.r>lc_ny) return
lc_class=iand(int(lc(c,r)),255)
end function lc_class

!-----------------------------------------------------------------------------
! one cross section: centre (xc,yc) on the thalweg of the model grid, unit
! vector (vx,vy) across the channel, reference discharge qr.
! flag: 0 used, 1 the water leaves the section before q_min_frac*qr,
!       2 outside the DTM or no data

subroutine section(xc,yc,vx,vy,qr,slope,lra,flag,xt,yt,zmin,qreach,wref,pref,href,wfit,pfit)
real(real64), intent(IN) :: xc, yc, vx, vy, qr, slope, lra
integer, intent(OUT) :: flag
real(real64), intent(OUT) :: xt, yt, zmin, qreach, wref, pref, href, wfit, pfit
integer :: nh, nsr, ne, i, i0, il, ir, ilm, irm, ih, nst, kq, jj, nhmax
real(real64), allocatable :: z(:), lq(:), lw(:), lp(:), rn15(:)
integer, allocatable :: icl(:)
logical, allocatable :: bad(:)
real(real64) :: zw, fl, fr, area, wid, per, q, qa, qb, lqk, lwk, lpk, t, x(3)
real(real64) :: pl, pr, seg, s15, kse
logical :: open_sec

flag=2
xt=xc
yt=yc
zmin=0.0D0
qreach=0.0D0
wref=0.0D0
pref=0.0D0
href=0.0D0
wfit=0.0D0
pfit=0.0D0

nh=max(2,nint(hw/ds))          ! half section, in samples
nsr=max(1,nh/2)                ! the thalweg is searched within half of it
ne=nh+nsr
allocate(z(-ne:ne),bad(-ne:ne))
call load_window(xc-ne*ds*vx,yc-ne*ds*vy,xc+ne*ds*vx,yc+ne*ds*vy)
do i=-ne,ne
   call zval(xc+i*ds*vx,yc+i*ds*vy,z(i),bad(i))
end do
ksec=0.0D0
kse=rks
if (use_lc) then
   ! Manning coefficient of the class of every sample, to the power 1.5
   allocate(icl(-ne:ne),rn15(-ne:ne))
   do i=-ne,ne
      icl(i)=lc_class(xc+i*ds*vx,yc+i*ds*vy)
      rn15(i)=man(icl(i))**1.5D0
   end do
end if

! thalweg of the DTM
i0=-ne-1
do i=-nsr,nsr
   if (bad(i)) cycle
   if (i0<-ne) then
      i0=i
   else if (z(i)<z(i0)) then
      i0=i
   end if
end do
if (i0<-ne) return
xt=xc+i0*ds*vx
yt=yc+i0*ds*vy
zmin=z(i0)
ilm=i0-nh
irm=i0+nh

nhmax=nint(h_max/dh)
allocate(lq(nhmax),lw(nhmax),lp(nhmax))
il=i0
ir=i0
nst=0
open_sec=.false.
do ih=1,nhmax
   zw=zmin+ih*dh
   do while (il>ilm)
      if (bad(il-1)) then
         open_sec=.true.
         exit
      end if
      if (z(il-1)>=zw) exit
      il=il-1
   end do
   do while (ir<irm)
      if (bad(ir+1)) then
         open_sec=.true.
         exit
      end if
      if (z(ir+1)>=zw) exit
      ir=ir+1
   end do
   if (il==ilm.or.ir==irm) open_sec=.true.
   if (open_sec) exit
   ! banks: fraction of the cell between the last wet sample and the first dry one
   fl=(zw-z(il))/(z(il-1)-z(il))
   fr=(zw-z(ir))/(z(ir+1)-z(ir))
   wid=(ir-il+fl+fr)*ds
   area=0.5D0*fl*ds*(zw-z(il))+0.5D0*fr*ds*(zw-z(ir))
   pl=sqrt((fl*ds)**2+(zw-z(il))**2)
   pr=sqrt((fr*ds)**2+(zw-z(ir))**2)
   per=pl+pr
   s15=0.0D0
   if (use_lc) s15=pl*rn15(il)+pr*rn15(ir)
   do i=il,ir-1
      area=area+0.5D0*ds*((zw-z(i))+(zw-z(i+1)))
      seg=sqrt(ds**2+(z(i+1)-z(i))**2)
      per=per+seg
      if (use_lc) s15=s15+seg*0.5D0*(rn15(i)+rn15(i+1))
   end do
   ! composite roughness on the wetted perimeter (Horton-Einstein)
   if (use_lc) kse=(per/s15)**(2.0D0/3.0D0)
   q=kse*area*(area/per)**(2.0D0/3.0D0)*sqrt(slope)
   nst=nst+1
   lq(nst)=log(q)
   lw(nst)=log(wid)
   lp(nst)=log(per)
   qreach=max(qreach,q)
   if (q>=qr) exit
end do

flag=1
if (nst<2) return
if (qreach<q_min_frac*qr) return
qa=max(q_lo*qr,exp(lq(1)))
qb=min(qr,qreach)
if (qb<=1.01D0*qa) return

wfit=0.0D0
pfit=0.0D0
do kq=1,nq
   lqk=log(qa)+(kq-1)*(log(qb)-log(qa))/(nq-1)
   jj=1
   do while (jj<nst.and.lq(jj)<lqk)
      jj=jj+1
   end do
   if (jj==1) then
      lwk=lw(1)
      lpk=lp(1)
      href=dh
   else
      t=1.0D0
      if (lq(jj)>lq(jj-1)) t=min(1.0D0,max(0.0D0,(lqk-lq(jj-1))/(lq(jj)-lq(jj-1))))
      lwk=lw(jj-1)+t*(lw(jj)-lw(jj-1))
      lpk=lp(jj-1)+t*(lp(jj)-lp(jj-1))
      href=(jj-1+t)*dh
   end if
   wfit=wfit+(lwk-b1*lqk)/nq
   pfit=pfit+(lpk-d1*lqk)/nq
   ! sums of the free fit  ln(y) = c1 + c2*ln(Q) + c3*ln(RA)
   x(1)=1.0D0
   x(2)=lqk
   x(3)=lra
   do i=1,3
      sw(i,:)=sw(i,:)+x(i)*x
      rw(i)=rw(i)+x(i)*lwk
      rp(i)=rp(i)+x(i)*lpk
   end do
end do
wfit=exp(wfit)
pfit=exp(pfit)
wref=exp(lwk)
pref=exp(lpk)
flag=0
if (use_lc) then
   ! roughness at the highest level reached (reference discharge) and classes of the wetted width
   ksec=kse
   do i=il,ir
      cl_len(icl(i))=cl_len(icl(i))+ds
   end do
end if
end subroutine section

!-----------------------------------------------------------------------------
! table of the sections

subroutine write_csv
integer :: ic, is
open(newunit=ic,file='geom_sections.csv',status='replace',action='write')
write(ic,'(A)') 'id_link;x;y;area_km2;slope;z_thalweg;Q_ref;Q_max_in_section;W_at_Q;P_at_Q;'// &
   & 'depth_at_Q;W_R0_sn_c;P_R0_sn_c;flag;ks_landcover'
do is=1,ns
   write(ic,'(I0,";",F0.2,";",F0.2,";",F0.2,";",F0.5,";",F0.2,";",F0.2,";",F0.2,";",F0.2,";",F0.2,";",'// &
      & 'F0.2,";",F0.3,";",F0.3,";",I0,";",F0.2)') s_link(is),s_x(is),s_y(is),s_area(is),s_slope(is),s_zmin(is), &
      & s_qref(is),s_qreach(is),s_wref(is),s_pref(is),s_href(is),s_w0(is),s_p0(is),s_flag(is),s_ks(is)
end do
close(ic)
end subroutine write_csv

!-----------------------------------------------------------------------------
! ascending sort (Shell) and percentile of a sorted vector

subroutine sort(a,na)
integer, intent(IN) :: na
real(real64), intent(INOUT) :: a(na)
integer :: gap, ii, jj
real(real64) :: tt
gap=na/2
do while (gap>0)
   do ii=gap+1,na
      tt=a(ii)
      jj=ii
      do while (jj>gap)
         if (a(jj-gap)<=tt) exit
         a(jj)=a(jj-gap)
         jj=jj-gap
      end do
      a(jj)=tt
   end do
   gap=gap/2
end do
end subroutine sort

function pctl(a,na,p)
integer, intent(IN) :: na
real(real64), intent(IN) :: a(na), p
real(real64) :: pctl, r
integer :: i1
r=1.0D0+p*(na-1)
i1=min(na-1,max(1,int(r)))
if (na==1) then
   pctl=a(1)
else
   pctl=a(i1)+(r-i1)*(a(i1+1)-a(i1))
end if
end function pctl

!-----------------------------------------------------------------------------
! solution of a 3x3 linear system (Gauss with pivoting)

subroutine solve3(a_in,b_in,xs,ok)
real(real64), intent(IN) :: a_in(3,3), b_in(3)
real(real64), intent(OUT) :: xs(3)
logical, intent(OUT) :: ok
real(real64) :: a(3,4), row(4), f
integer :: ii, jj, ip
a(:,1:3)=a_in
a(:,4)=b_in
ok=.false.
xs=0.0D0
do ii=1,3
   ip=ii
   do jj=ii+1,3
      if (abs(a(jj,ii))>abs(a(ip,ii))) ip=jj
   end do
   if (abs(a(ip,ii))<1.0D-12) return
   row=a(ii,:)
   a(ii,:)=a(ip,:)
   a(ip,:)=row
   do jj=ii+1,3
      f=a(jj,ii)/a(ii,ii)
      a(jj,:)=a(jj,:)-f*a(ii,:)
   end do
end do
do ii=3,1,-1
   xs(ii)=(a(ii,4)-sum(a(ii,ii+1:3)*xs(ii+1:3)))/a(ii,ii)
end do
ok=.true.
end subroutine solve3

!-----------------------------------------------------------------------------
! GeoTIFF: header, offsets of strips or tiles, georeferencing

subroutine tif_open(fname)
character(len=*), intent(IN) :: fname
character(len=2) :: bo
character(len=8) :: vb
integer(int16) :: s16
integer(int32) :: s32
integer(int64) :: s64, ifd, nent, e, epos, cnt
integer(int64), allocatable :: iv(:), off_s(:), off_t(:)
real(real64), allocatable :: scale(:), tie(:)
integer :: io, tag, typ, esz, compr, spp
character(len=:), allocatable :: txt

if (allocated(t_off)) deallocate(t_off)
open(newunit=tu,file=fname,access='stream',form='unformatted',status='old',action='read',iostat=io)
if (io/=0) then
   write(6,*) 'File not found: ',fname
   stop
end if
read(tu,pos=1,iostat=io) bo, s16
if (io/=0.or.bo/='II'.or.(s16/=42.and.s16/=43)) then
   write(6,*) 'The file is not a GeoTIFF that this program can read: ',fname
   stop
end if
t_big=(s16==43)
if (t_big) then
   read(tu) s16, s16, s64
   ifd=s64
   read(tu,pos=ifd+1) s64
   nent=s64
   epos=ifd+8
   esz=20
else
   read(tu) s32
   ifd=u32(s32)
   read(tu,pos=ifd+1) s16
   nent=u16(s16)
   epos=ifd+2
   esz=12
end if

t_w=0
t_h=0
t_bits=0
t_fmt=1
compr=1
spp=1
t_rps=0
t_tw=0
t_th=0
t_has_nd=.false.
t_nd=-9999.0D0
do e=1,nent
   vb=' '
   if (t_big) then
      read(tu,pos=epos+1) s16
      tag=u16(s16)
      read(tu) s16
      typ=u16(s16)
      read(tu) s64
      cnt=s64
      read(tu) vb(1:8)
   else
      read(tu,pos=epos+1) s16
      tag=u16(s16)
      read(tu) s16
      typ=u16(s16)
      read(tu) s32
      cnt=u32(s32)
      read(tu) vb(1:4)
   end if
   epos=epos+esz
   select case(tag)
      case(256)
         call tag_int(typ,cnt,vb,iv)
         t_w=iv(1)
      case(257)
         call tag_int(typ,cnt,vb,iv)
         t_h=iv(1)
      case(258)
         call tag_int(typ,cnt,vb,iv)
         t_bits=int(iv(1))
      case(259)
         call tag_int(typ,cnt,vb,iv)
         compr=int(iv(1))
      case(273)
         call tag_int(typ,cnt,vb,off_s)
      case(277)
         call tag_int(typ,cnt,vb,iv)
         spp=int(iv(1))
      case(278)
         call tag_int(typ,cnt,vb,iv)
         t_rps=iv(1)
      case(322)
         call tag_int(typ,cnt,vb,iv)
         t_tw=iv(1)
      case(323)
         call tag_int(typ,cnt,vb,iv)
         t_th=iv(1)
      case(324)
         call tag_int(typ,cnt,vb,off_t)
      case(339)
         call tag_int(typ,cnt,vb,iv)
         t_fmt=int(iv(1))
      case(33550)
         call tag_dbl(typ,cnt,vb,scale)
      case(33922)
         call tag_dbl(typ,cnt,vb,tie)
      case(42113)
         call tag_txt(cnt,vb,txt)
         read(txt,*,iostat=io) t_nd
         if (io==0) t_has_nd=.true.
   end select
end do

if (compr/=1) then
   write(6,*) 'The DTM is a compressed GeoTIFF: it must be saved without compression.'
   write(6,*) 'In QGIS: right click on the layer, Export, Save as, GeoTIFF, compression "None".'
   stop
end if
if (spp/=1) then
   write(6,*) 'The DTM must have one band only'
   stop
end if
if (.not.((t_fmt==3.and.(t_bits==32.or.t_bits==64)).or. &
   &      (t_fmt==2.and.(t_bits==16.or.t_bits==32)).or.(t_fmt==1.and.(t_bits==16.or.t_bits==8)))) then
   write(6,*) 'GeoTIFF: data type not supported (float 32/64 or integer 8/16/32 bit are read)'
   stop
end if
t_bps=t_bits/8
if (allocated(off_t)) then
   t_tiled=.true.
   t_ntx=(t_w+t_tw-1)/t_tw
   allocate(t_off(size(off_t)))
   t_off=off_t
else if (allocated(off_s)) then
   t_tiled=.false.
   if (t_rps<=0.or.t_rps>t_h) t_rps=t_h
   allocate(t_off(size(off_s)))
   t_off=off_s
else
   write(6,*) 'DTM: strips or tiles not found in the GeoTIFF'
   stop
end if
if (.not.allocated(scale).or..not.allocated(tie)) then
   write(6,*) 'DTM: georeferencing not found inside the GeoTIFF (world files are not read)'
   stop
end if
t_sx=scale(1)
t_sy=scale(2)
t_x0=tie(4)-tie(1)*t_sx
t_y0=tie(5)+tie(2)*t_sy
end subroutine tif_open

function u16(s)
integer(int16), intent(IN) :: s
integer :: u16
u16=iand(int(s,int32),65535)
end function u16

function u32(s)
integer(int32), intent(IN) :: s
integer(int64) :: u32
u32=iand(int(s,int64),4294967295_int64)
end function u32

! bytes of the values of a tag: inside the entry if they fit, otherwise at the offset
subroutine tag_raw(typ,cnt,vb,raw,tsz)
integer, intent(IN) :: typ
integer(int64), intent(IN) :: cnt
character(len=8), intent(IN) :: vb
character(len=:), allocatable, intent(OUT) :: raw
integer, intent(OUT) :: tsz
integer(int64) :: nb, off
integer :: vsz
select case(typ)
   case(1,2,6,7)
      tsz=1
   case(3,8)
      tsz=2
   case(4,9,11)
      tsz=4
   case default
      tsz=8
end select
vsz=4
if (t_big) vsz=8
nb=cnt*tsz
allocate(character(len=nb) :: raw)
if (nb<=vsz) then
   raw=vb(1:nb)
else
   if (t_big) then
      off=transfer(vb(1:8),off)
   else
      off=u32(transfer(vb(1:4),1_int32))
   end if
   read(tu,pos=off+1) raw
end if
end subroutine tag_raw

subroutine tag_int(typ,cnt,vb,arr)
integer, intent(IN) :: typ
integer(int64), intent(IN) :: cnt
character(len=8), intent(IN) :: vb
integer(int64), allocatable, intent(OUT) :: arr(:)
character(len=:), allocatable :: raw
integer :: tsz
integer(int64) :: ii, p
call tag_raw(typ,cnt,vb,raw,tsz)
allocate(arr(cnt))
do ii=1,cnt
   p=(ii-1)*tsz+1
   select case(tsz)
      case(1)
         arr(ii)=ichar(raw(p:p))
      case(2)
         arr(ii)=u16(transfer(raw(p:p+1),1_int16))
      case(4)
         arr(ii)=u32(transfer(raw(p:p+3),1_int32))
      case default
         arr(ii)=transfer(raw(p:p+7),1_int64)
   end select
end do
end subroutine tag_int

subroutine tag_dbl(typ,cnt,vb,arr)
integer, intent(IN) :: typ
integer(int64), intent(IN) :: cnt
character(len=8), intent(IN) :: vb
real(real64), allocatable, intent(OUT) :: arr(:)
character(len=:), allocatable :: raw
integer :: tsz
integer(int64) :: ii, p
call tag_raw(typ,cnt,vb,raw,tsz)
allocate(arr(cnt))
arr=0.0D0
if (typ/=12) return
do ii=1,cnt
   p=(ii-1)*8+1
   arr(ii)=transfer(raw(p:p+7),1.0_real64)
end do
end subroutine tag_dbl

subroutine tag_txt(cnt,vb,txt)
integer(int64), intent(IN) :: cnt
character(len=8), intent(IN) :: vb
character(len=:), allocatable, intent(OUT) :: txt
character(len=:), allocatable :: raw
integer :: tsz, ii
call tag_raw(2,cnt,vb,raw,tsz)
txt=raw
do ii=1,len(txt)
   if (txt(ii:ii)==achar(0)) txt(ii:ii)=' '
end do
end subroutine tag_txt

!-----------------------------------------------------------------------------
! values of the row r (0 based), columns c0..c1, of the DTM

subroutine read_seg(r,c0,c1,vals)
integer(int64), intent(IN) :: r, c0, c1
real(real32), intent(OUT) :: vals(c0:c1)
integer(int64) :: st, tr, tc, ca, cb, p
if (.not.t_tiled) then
   st=r/t_rps
   p=t_off(st+1)+((r-st*t_rps)*t_w+c0)*t_bps+1
   call read_raw(p,c1-c0+1,vals(c0:c1))
else
   tr=r/t_th
   do tc=c0/t_tw,c1/t_tw
      ca=max(c0,tc*t_tw)
      cb=min(c1,tc*t_tw+t_tw-1)
      p=t_off(tr*t_ntx+tc+1)+((r-tr*t_th)*t_tw+(ca-tc*t_tw))*t_bps+1
      call read_raw(p,cb-ca+1,vals(ca:cb))
   end do
end if
end subroutine read_seg

subroutine read_raw(p,nv,vals)
integer(int64), intent(IN) :: p, nv
real(real32), intent(OUT) :: vals(nv)
real(real64) :: a8(nv)
integer(int16) :: a2(nv)
integer(int32) :: a4(nv)
integer(int8) :: a1(nv)
integer :: io
if (t_bits==8) then
   read(tu,pos=p,iostat=io) a1
   vals=real(iand(int(a1,int32),255),real32)
else if (t_fmt==3.and.t_bits==32) then
   read(tu,pos=p,iostat=io) vals
else if (t_fmt==3) then
   read(tu,pos=p,iostat=io) a8
   vals=real(a8,real32)
else if (t_bits==32) then
   read(tu,pos=p,iostat=io) a4
   vals=real(a4,real32)
else
   read(tu,pos=p,iostat=io) a2
   if (t_fmt==1) then
      vals=real(iand(int(a2,int32),65535),real32)
   else
      vals=real(a2,real32)
   end if
end if
if (io/=0) vals=real(t_nd,real32)
end subroutine read_raw

!-----------------------------------------------------------------------------
! window of the DTM that contains the segment (xa,ya)-(xb,yb)

subroutine load_window(xa,ya,xb,yb)
real(real64), intent(IN) :: xa, ya, xb, yb
integer(int64) :: r, ca, cb
wc0=floor((min(xa,xb)-t_x0)/t_sx-0.5D0,int64)-1
wc1=floor((max(xa,xb)-t_x0)/t_sx-0.5D0,int64)+2
wr0=floor((t_y0-max(ya,yb))/t_sy-0.5D0,int64)-1
wr1=floor((t_y0-min(ya,yb))/t_sy-0.5D0,int64)+2
if (allocated(win)) deallocate(win)
allocate(win(wc0:wc1,wr0:wr1))
win=real(t_nd,real32)
ca=max(wc0,0_int64)
cb=min(wc1,t_w-1)
if (ca>cb) return
do r=max(wr0,0_int64),min(wr1,t_h-1)
   call read_seg(r,ca,cb,win(ca:cb,r))
end do
end subroutine load_window

! elevation at (x,y), bilinear; isbad if outside the window or no data
subroutine zval(x,y,z,isbad)
real(real64), intent(IN) :: x, y
real(real64), intent(OUT) :: z
logical, intent(OUT) :: isbad
real(real64) :: fc, fr, tx, ty
real(real32) :: q(4)
integer(int64) :: c, r
isbad=.true.
z=0.0D0
fc=(x-t_x0)/t_sx-0.5D0
fr=(t_y0-y)/t_sy-0.5D0
c=floor(fc,int64)
r=floor(fr,int64)
if (c<wc0.or.c+1>wc1.or.r<wr0.or.r+1>wr1) return
q(1)=win(c,r)
q(2)=win(c+1,r)
q(3)=win(c,r+1)
q(4)=win(c+1,r+1)
if (any(q/=q)) return                               ! NaN
if (any(q==real(t_nd,real32))) return
if (any(q<-1000.0).or.any(q>9000.0)) return
tx=fc-c
ty=fr-r
z=(1.0D0-ty)*((1.0D0-tx)*q(1)+tx*q(2))+ty*((1.0D0-tx)*q(3)+tx*q(4))
isbad=.false.
end subroutine zval

!-----------------------------------------------------------------------------
! the values of W_R0_sn_c and P_R0_sn_c are replaced in constant_mph.dat

subroutine update_constant(cv_w,cv_p)
character(len=*), intent(IN) :: cv_w, cv_p
character(len=:), allocatable :: buf, new
integer :: iuc, io
integer(int64) :: fsize
inquire(file='constant_mph.dat',size=fsize)
allocate(character(len=fsize) :: buf)
open(newunit=iuc,file='constant_mph.dat',access='stream',form='unformatted',status='old',action='read')
read(iuc,iostat=io) buf
close(iuc)
if (io/=0) then
   write(6,*) 'constant_mph.dat not readable: file NOT modified'
   stop
end if
new=buf
call put_val(new,'W_R0_sn_c',cv_w)
call put_val(new,'P_R0_sn_c',cv_p)
if (i_rough==1) call put_val(new,'rkS_sf_c',trim(ck))
open(newunit=iuc,file='constant_mph_prev.dat',access='stream',form='unformatted',status='replace',action='write')
write(iuc) buf
close(iuc)
open(newunit=iuc,file='constant_mph.dat',access='stream',form='unformatted',status='replace',action='write')
write(iuc) new
close(iuc)
end subroutine update_constant

!-----------------------------------------------------------------------------
! in the text txt, the value after "=" of the line that begins with label is
! replaced by cv

subroutine put_val(txt,label,cv)
character(len=:), allocatable, intent(INOUT) :: txt
character(len=*), intent(IN) :: label, cv
integer :: p, q, ie, a, b, nn
nn=len(txt)
p=1
do
   q=index(txt(p:),label)
   if (q==0) then
      write(6,*) 'Label "',label,'" not found in constant_mph.dat: file NOT modified'
      stop
   end if
   p=p+q-1
   ! the label must be at the beginning of a line and followed by a blank or "("
   if (p>1) then
      if (txt(p-1:p-1)/=achar(10).and.txt(p-1:p-1)/=achar(13)) then
         p=p+1
         cycle
      end if
   end if
   if (verify(txt(p+len(label):p+len(label)),' (=')/=0) then
      p=p+1
      cycle
   end if
   exit
end do
ie=p+index(txt(p:),'=')-1
a=ie+1
do while (a<=nn.and.txt(a:a)==' ')
   a=a+1
end do
b=a
do while (b<=nn)
   if (txt(b:b)==' '.or.txt(b:b)==achar(9).or.txt(b:b)==achar(10).or.txt(b:b)==achar(13)) exit
   b=b+1
end do
txt=txt(1:a-1)//cv//txt(b:nn)
end subroutine put_val

!-----------------------------------------------------------------------------
! value (text after "=") of the first line of the file that begins with label

subroutine get_txt(fname,label,val,present_flag)
character(len=*), intent(IN) :: fname, label
character(len=*), intent(OUT) :: val
logical, intent(OUT), optional :: present_flag
character(len=1024) :: row
integer :: iug, ie, io, kc
val=' '
if (present(present_flag)) present_flag=.false.
open(newunit=iug,file=fname,status='old',action='read',iostat=io)
if (io/=0) then
   write(6,*) 'File ',fname,' not found in the run folder'
   stop
end if
do
   read(iug,'(A)',iostat=io) row
   if (io/=0) exit
   row=adjustl(row)
   ie=index(row,'=')
   if (ie==0) cycle
   if (index(row,label)/=1) cycle
   ! after the label only blanks or a note in brackets, e.g. "rn =", "Z_up =", "rk_theta_up (gi) ="
   kc=len(label)+1
   if (kc<ie) then
      if (verify(row(kc:kc),' (')/=0) cycle
   end if
   val=adjustl(row(ie+1:))
   if (present(present_flag)) present_flag=.true.
   close(iug)
   return
end do
close(iug)
if (present(present_flag)) return
write(6,*) 'Label "',label,'" not found in ',fname
stop
end subroutine get_txt

end program geom_gen
