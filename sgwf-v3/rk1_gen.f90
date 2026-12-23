!-----------------------------------------------------------------------------
! RK1_GEN
!
! Saturated hydraulic conductivity rK_1 of the basin from the soil texture of
! SoilGrids 2.0 (ISRIC, 250 m), downloaded automatically.
!
! The program is run in the run folder, before PAR_GEN (and once for a basin:
! the result does not depend on the event). It reads
!    input_rk1.dat       UTM zone and options (new file)
!    gu.asc              to locate the basin (cells different from 0 and NoData)
!    constant_mph.dat    Z_up, Z_low
! and writes
!    rk1_gen_download\   the maps as downloaded (GeoTIFF: sand, clay, organic
!                        carbon of the 6 SoilGrids layers)
!    rk1_ini.dat         the result: rK_1 and the details
!    constant_mph.dat    only the value of rK_1 is replaced (if "Aggiorna
!                        constant_mph" = 1, default); the previous file is saved
!                        in constant_mph_prev.dat
!
! If a download fails the program stops with a message and constant_mph.dat is
! left as it is. Then PAR_GEN, RG, SF as usual.
!
! Method.
! 1. For every SoilGrids cell inside the basin and for every layer (0-5, 5-15,
!    15-30, 30-60, 60-100, 100-200 cm) the saturated conductivity is computed
!    from sand, clay and organic matter with the pedotransfer function of
!    Saxton and Rawls (2006), Soil Sci. Soc. Am. J. 70:1569-1578, eqs. 1-5, 15, 16.
! 2. Along the vertical the layers are in series: harmonic mean on the depth of
!    the soil of the model [0, Z_up+Z_low], weights = thickness of the layers.
! 3. In space: geometric mean on the cells of the basin (the conductivity is
!    log-normally distributed).
!
! The download is done with curl (included in Windows 10/11) from the WCS
! service of ISRIC, without registration (SoilGrids licence: CC-BY 4.0).
!-----------------------------------------------------------------------------

program rk1_gen

use iso_fortran_env

implicit none

integer, parameter :: nl=6, nv=3
real(real64), parameter :: zl(0:nl)=(/0.0D0,0.05D0,0.15D0,0.30D0,0.60D0,1.00D0,2.00D0/)
character(len=9), parameter :: lab(nl)=(/'0-5cm    ','5-15cm   ','15-30cm  ','30-60cm  ','60-100cm ','100-200cm'/)
character(len=4), parameter :: var(nv)=(/'sand','clay','soc '/)
character(len=*), parameter :: crs='http://www.opengis.net/def/crs/EPSG/0/4326'
real(real64), parameter :: dres=0.0025D0          ! resolution of the request (degrees), about 250 m

character(len=64) :: cval, c1, c2, c3, c4
character(len=1024) :: url, cmd, fname

integer :: zone, ios, istat, i, j, l, v, ii, jj, i_upd, nx, ny, nxx, nyy, n_ok
integer :: ncols, nrows
real(real64) :: xll, yll, cs, nodata
real(real64) :: Z_up, Z_low, zsoil
real(real64) :: x, y, lat, lon, lat_min, lat_max, lon_min, lon_max
real(real64) :: lon0, lat0, dlon, dlat
real(real64), allocatable :: gu(:,:), dat(:,:,:,:), img(:,:)
real(real64) :: w(nl), sand, clay, om, rks, th33, ths, rlam
real(real64) :: rk_l(nl), rk_cell, sum_w, sum_r
real(real64) :: s_ln, s_ar, rk_min, rk_max, rk_geo, rk_ar
real(real64) :: m_sand(nl), m_clay(nl), m_om(nl), m_rk(nl), m_ths, m_th33
integer :: n_l(nl)
logical :: south, found, inside, good

write(6,*) ' '
write(6,*) 'RK1_GEN: saturated hydraulic conductivity from SoilGrids'
write(6,*) ' '

!-----------------------------------------------------------------------------
! input_rk1.dat

call get_txt('input_rk1.dat','Fuso UTM',cval)
read(cval,*,iostat=ios) zone
if (ios/=0.or.zone<1.or.zone>60) then
   write(6,*) 'input_rk1.dat: wrong UTM zone'
   stop
end if
call get_txt('input_rk1.dat','Emisfero',cval)
cval=adjustl(cval)
south=(cval(1:1)=='S'.or.cval(1:1)=='s')
call get_txt('input_rk1.dat','Aggiorna constant_mph.dat',cval,found)
if (.not. found) call get_txt('input_rk1.dat','Aggiorna constant_mph',cval,found)
i_upd=1
if (found) then
   read(cval,*,iostat=ios) i_upd
   if (ios/=0) i_upd=1
end if

!-----------------------------------------------------------------------------
! constant_mph.dat

call get_txt('constant_mph.dat','Z_up',cval)
read(cval,*) Z_up
call get_txt('constant_mph.dat','Z_low',cval)
read(cval,*) Z_low
zsoil=Z_up+Z_low

!-----------------------------------------------------------------------------
! gu.asc: basin mask and its extent in latitude and longitude

open(20,file='gu.asc',status='old',action='read',iostat=ios)
if (ios/=0) then
   write(6,*) 'File gu.asc not found in the run folder'
   stop
end if
read(20,*) cval,ncols
read(20,*) cval,nrows
read(20,*) cval,xll
read(20,*) cval,yll
read(20,*) cval,cs
read(20,*) cval,nodata
allocate(gu(ncols,nrows))
read(20,*,iostat=ios) ((gu(j,i),j=1,ncols),i=1,nrows)
close(20)
if (ios/=0) then
   write(6,*) 'Error reading gu.asc'
   stop
end if

lat_min=huge(1.0D0)
lat_max=-huge(1.0D0)
lon_min=huge(1.0D0)
lon_max=-huge(1.0D0)
n_ok=0
do i=1,nrows
   do j=1,ncols
      if (gu(j,i)/=0.0D0.and.gu(j,i)/=nodata) then
         n_ok=n_ok+1
         x=xll+(j-0.5D0)*cs
         y=yll+(nrows-i+0.5D0)*cs
         call utm2geo(x,y,zone,south,lat,lon)
         lat_min=min(lat_min,lat)
         lat_max=max(lat_max,lat)
         lon_min=min(lon_min,lon)
         lon_max=max(lon_max,lon)
      end if
   end do
end do
if (n_ok==0) then
   write(6,*) 'gu.asc: no cell of the basin found'
   stop
end if
! extent of the request: multiples of the resolution, one cell of margin
lon_min=(floor(lon_min/dres)-1)*dres
lat_min=(floor(lat_min/dres)-1)*dres
nx=ceiling((lon_max-lon_min)/dres)+1
ny=ceiling((lat_max-lat_min)/dres)+1
lon_max=lon_min+nx*dres
lat_max=lat_min+ny*dres
write(6,'(A,F8.4,A,F8.4,A,F8.4,A,F8.4)') ' basin extent: lon ',lon_min,' - ',lon_max,'   lat ',lat_min,' - ',lat_max

!-----------------------------------------------------------------------------
! download of the maps (sand, clay, organic carbon; 6 layers)

call execute_command_line('if not exist rk1_gen_download mkdir rk1_gen_download',exitstat=istat,cmdstat=ios)
write(c1,'(F10.4)') lon_min
write(c2,'(F10.4)') lon_max
write(c3,'(F10.4)') lat_min
write(c4,'(F10.4)') lat_max
allocate(dat(nx,ny,nl,nv))
write(6,*) 'download of SoilGrids (18 maps) ...'
do v=1,nv
   do l=1,nl
      fname='rk1_gen_download\'//trim(var(v))//'_'//trim(lab(l))//'.tif'
      url='https://maps.isric.org/mapserv?map=/map/'//trim(var(v))//'.map&SERVICE=WCS&VERSION=2.0.1'// &
         & '&REQUEST=GetCoverage&COVERAGEID='//trim(var(v))//'_'//trim(lab(l))//'_mean&FORMAT=image/tiff'// &
         & '&SUBSETTINGCRS='//crs//'&OUTPUTCRS='//crs// &
         & '&SUBSET=long('//trim(adjustl(c1))//','//trim(adjustl(c2))//')'// &
         & '&SUBSET=lat('//trim(adjustl(c3))//','//trim(adjustl(c4))//')'
      write(cval,'(A,I0,A,I0,A)') '&SCALESIZE=long(',nx,'),lat(',ny,')'
      url=trim(url)//trim(cval)//'&GEOTIFF:COMPRESSION=None&GEOTIFF:TILING=false'
      cmd='curl -s -f -m 120 -o "'//trim(fname)//'" "'//trim(url)//'"'
      call execute_command_line(trim(cmd),exitstat=istat,cmdstat=ios)
      if (ios/=0.or.istat/=0) then
         write(6,*) 'Download failed for ',trim(var(v)),' ',trim(lab(l)),' (curl exit code ',istat,').'
         write(6,*) 'Check the internet connection, or try again later. constant_mph.dat NOT modified.'
         stop
      end if
      call read_tif(trim(fname),img,nxx,nyy,lon0,lat0,dlon,dlat)
      if (nxx/=nx.or.nyy/=ny) then
         write(6,*) 'Unexpected size of the map ',trim(fname),': ',nxx,nyy,' instead of ',nx,ny
         write(6,*) 'constant_mph.dat NOT modified.'
         stop
      end if
      dat(:,:,l,v)=img
      deallocate(img)
   end do
end do

!-----------------------------------------------------------------------------
! conductivity of the cells of the basin

do l=1,nl
   w(l)=max(0.0D0,min(zsoil,zl(l))-zl(l-1))
end do
if (zsoil>zl(nl)) w(nl)=w(nl)+zsoil-zl(nl)       ! the deepest layer is extended if needed

n_ok=0
s_ln=0.0D0
s_ar=0.0D0
rk_min=huge(1.0D0)
rk_max=0.0D0
m_sand=0.0D0
m_clay=0.0D0
m_om=0.0D0
m_rk=0.0D0
m_ths=0.0D0
m_th33=0.0D0
n_l=0
do jj=1,ny
   do ii=1,nx
      ! centre of the cell (the first row of the map is the northern one)
      lon=lon0+(ii-0.5D0)*dlon
      lat=lat0-(jj-0.5D0)*dlat
      call geo2utm(lat,lon,zone,south,x,y)
      j=int((x-xll)/cs)+1
      i=nrows-int((y-yll)/cs)
      inside=.false.
      if (i>=1.and.i<=nrows.and.j>=1.and.j<=ncols) then
         inside=(gu(j,i)/=0.0D0.and.gu(j,i)/=nodata)
      end if
      if (.not.inside) cycle
      sum_w=0.0D0
      sum_r=0.0D0
      good=.true.
      do l=1,nl
         if (w(l)<=0.0D0) cycle
         sand=dat(ii,jj,l,1)/1000.0D0             ! g/kg -> fraction
         clay=dat(ii,jj,l,2)/1000.0D0
         om=dat(ii,jj,l,3)/100.0D0*1.724D0        ! dg/kg -> % of organic carbon -> % of organic matter
         if (sand+clay<=0.0D0.or.sand+clay>1.0D0.or.om<0.0D0) then
            good=.false.                          ! no data (sea, town, water)
            exit
         end if
         call saxton_rawls(sand,clay,om,rks,ths,th33,rlam)
         rk_l(l)=rks
         sum_w=sum_w+w(l)
         sum_r=sum_r+w(l)/rks
      end do
      if (.not.good.or.sum_w<=0.0D0) cycle
      rk_cell=sum_w/sum_r
      n_ok=n_ok+1
      s_ln=s_ln+log(rk_cell)
      s_ar=s_ar+rk_cell
      rk_min=min(rk_min,rk_cell)
      rk_max=max(rk_max,rk_cell)
      do l=1,nl
         if (w(l)<=0.0D0) cycle
         n_l(l)=n_l(l)+1
         m_sand(l)=m_sand(l)+dat(ii,jj,l,1)/10.0D0
         m_clay(l)=m_clay(l)+dat(ii,jj,l,2)/10.0D0
         m_om(l)=m_om(l)+dat(ii,jj,l,3)/100.0D0*1.724D0
         m_rk(l)=m_rk(l)+log(rk_l(l))
      end do
   end do
end do
if (n_ok==0) then
   write(6,*) 'No SoilGrids cell with data inside the basin. constant_mph.dat NOT modified.'
   stop
end if
rk_geo=exp(s_ln/n_ok)
rk_ar=s_ar/n_ok

!-----------------------------------------------------------------------------
! output

open(22,file='rk1_ini.dat',status='replace',action='write')
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A)') '! RK1_GEN: saturated hydraulic conductivity from SoilGrids 2.0 (ISRIC, CC-BY 4.0)'
write(22,'(A)') '! pedotransfer function of Saxton and Rawls (2006)'
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A,A)') 'rK_1 =                      ',es82(rk_geo)
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A,I6)') '! SoilGrids cells in the basin      : ',n_ok
write(22,'(A,F6.3)') '! depth of the soil Z_up+Z_low (m)  : ',zsoil
write(22,'(A,ES9.2,A,F7.2,A)') '! rK_1 geometric mean (adopted)     : ',rk_geo,' m/s  (',rk_geo*3.6D6,' mm/h)'
write(22,'(A,ES9.2,A,F7.2,A)') '! rK_1 arithmetic mean              : ',rk_ar,' m/s  (',rk_ar*3.6D6,' mm/h)'
write(22,'(A,ES9.2,A,ES9.2,A)') '! rK_1 min - max of the cells       : ',rk_min,' - ',rk_max,' m/s'
write(22,'(A)') '! vertical: harmonic mean of the layers (weights = thickness in the soil depth)'
write(22,'(A)') '! space   : geometric mean of the cells of the basin'
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A)') '! layer       weight  sand(%)  clay(%)  silt(%)   OM(%)   Ks(m/s)   Ks(mm/h)'
do l=1,nl
   if (n_l(l)==0) cycle
   write(22,'(A,A9,F9.2,4F9.1,ES11.2,F9.2)') '! ',lab(l),w(l)/sum(w),m_sand(l)/n_l(l),m_clay(l)/n_l(l), &
      & 100.0D0-(m_sand(l)+m_clay(l))/n_l(l),m_om(l)/n_l(l),exp(m_rk(l)/n_l(l)),exp(m_rk(l)/n_l(l))*3.6D6
end do
close(22)

write(6,*) ' '
write(6,'(A,I6)') ' SoilGrids cells in the basin: ',n_ok
do l=1,nl
   if (n_l(l)==0) cycle
   write(6,'(1X,A9,A,F5.1,A,F5.1,A,F4.1,A,ES9.2,A)') lab(l),'  sand ',m_sand(l)/n_l(l),' %  clay ', &
      & m_clay(l)/n_l(l),' %  OM ',m_om(l)/n_l(l),' %  Ks ',exp(m_rk(l)/n_l(l)),' m/s'
end do
write(6,*) ' '
write(6,'(A,A,A,F6.2,A)') ' rK_1 =                      ',es82(rk_geo),'   (',rk_geo*3.6D6,' mm/h)'
write(6,*) ' '

if (i_upd==1) then
   call update_constant(rk_geo)
   write(6,*) 'constant_mph.dat updated (previous file saved in constant_mph_prev.dat).'
   write(6,*) 'Now run PAR_GEN, RG, SF.'
else
   write(6,*) 'Result written in rk1_ini.dat: copy the value in constant_mph.dat,'
   write(6,*) 'then run PAR_GEN, RG, SF.'
end if

contains

!-----------------------------------------------------------------------------
! positive number written as in constant_mph.dat, e.g. 7.36E-07 (8 characters)

function es82(v)
real(real64), intent(IN) :: v
character(len=8) :: es82
character(len=9) :: c9
write(c9,'(ES9.2)') v
es82=adjustl(c9)
end function es82

!-----------------------------------------------------------------------------
! Saxton and Rawls (2006): s, c = sand and clay (fraction by weight), om =
! organic matter (% by weight). rks = saturated conductivity (m/s),
! ths = saturation, th33 = field capacity (m3/m3), rlam = slope of the
! retention curve

subroutine saxton_rawls(s,c,om,rks,ths,th33,rlam)
real(real64), intent(IN) :: s, c, om
real(real64), intent(OUT) :: rks, ths, th33, rlam
real(real64) :: t, th1500, ths33, omx
omx=min(om,8.0D0)                                ! range of validity of the equations
t=-0.024D0*s+0.487D0*c+0.006D0*omx+0.005D0*s*omx-0.013D0*c*omx+0.068D0*s*c+0.031D0
th1500=t+(0.14D0*t-0.02D0)
t=-0.251D0*s+0.195D0*c+0.011D0*omx+0.006D0*s*omx-0.027D0*c*omx+0.452D0*s*c+0.299D0
th33=t+(1.283D0*t*t-0.374D0*t-0.015D0)
t=0.278D0*s+0.034D0*c+0.022D0*omx-0.018D0*s*omx-0.027D0*c*omx-0.584D0*s*c+0.078D0
ths33=max(t+(0.636D0*t-0.107D0),0.005D0)
ths=th33+ths33-0.097D0*s+0.043D0
rlam=(log(th33)-log(th1500))/(log(1500.0D0)-log(33.0D0))
rks=1930.0D0*(ths-th33)**(3.0D0-rlam)/3.6D6      ! mm/h -> m/s
end subroutine saxton_rawls

!-----------------------------------------------------------------------------
! minimal reader of a GeoTIFF: little endian, one band, 16 bit integers, not
! compressed, in strips. a(nx,ny), first row = north. x0,y0 = upper left
! corner, dx,dy = cell size.

subroutine read_tif(fn,a,nxt,nyt,x0,y0,dx,dy)
character(len=*), intent(IN) :: fn
real(real64), allocatable, intent(OUT) :: a(:,:)
integer, intent(OUT) :: nxt, nyt
real(real64), intent(OUT) :: x0, y0, dx, dy
integer :: iu, io, k, n_ent, tag, typ, cnt, val, ir, is, nstrip, rps, comp, bits, nrow_s
integer(int8) :: b2(2)
integer(int16) :: i16, e16(2)
integer(int32) :: ifd, i32, off_strip, off_scale, off_tie
integer(int32), allocatable :: soff(:)
integer(int16), allocatable :: row(:)
real(real64) :: sc(3), tp(6)
logical :: tiled
open(newunit=iu,file=fn,access='stream',form='unformatted',status='old',action='read',iostat=io)
if (io/=0) call tif_err(fn,'file not found')
read(iu,pos=1,iostat=io) b2,i16,ifd
if (io/=0) call tif_err(fn,'file too short')
if (b2(1)/=73.or.b2(2)/=73.or.i16/=42) call tif_err(fn,'not a little endian TIFF (the server returned an error?)')
read(iu,pos=ifd+1) i16
n_ent=iand(int(i16),65535)
nxt=0
nyt=0
comp=1
bits=16
rps=0
nstrip=0
off_strip=0
off_scale=0
off_tie=0
typ=0
tiled=.false.
do k=1,n_ent
   read(iu,pos=ifd+3+(k-1)*12) e16,i32
   tag=iand(int(e16(1)),65535)
   cnt=i32
   if (iand(int(e16(2)),65535)==3.and.cnt==1) then
      read(iu,pos=ifd+3+(k-1)*12+8) i16
      val=iand(int(i16),65535)
   else
      read(iu,pos=ifd+3+(k-1)*12+8) i32
      val=i32
   end if
   select case(tag)
   case(256)
      nxt=val
   case(257)
      nyt=val
   case(258)
      bits=val
   case(259)
      comp=val
   case(273)
      nstrip=cnt
      off_strip=val
      typ=iand(int(e16(2)),65535)
   case(278)
      rps=val
   case(322,323,324,325)
      tiled=.true.
   case(33550)
      off_scale=val
   case(33922)
      off_tie=val
   end select
end do
if (tiled) call tif_err(fn,'tiled TIFF not supported')
if (comp/=1) call tif_err(fn,'compressed TIFF not supported')
if (bits/=16) call tif_err(fn,'only 16 bit maps are supported')
if (nxt<=0.or.nyt<=0.or.nstrip<=0) call tif_err(fn,'size of the map not found')
if (off_scale==0.or.off_tie==0) call tif_err(fn,'georeferencing not found')
if (rps<=0) rps=nyt
allocate(soff(nstrip))
if (nstrip==1) then
   soff(1)=off_strip
else if (typ==4) then
   read(iu,pos=off_strip+1) soff
else
   call tif_err(fn,'strip offsets of unexpected type')
end if
read(iu,pos=off_scale+1) sc
read(iu,pos=off_tie+1) tp
dx=sc(1)
dy=sc(2)
x0=tp(4)-tp(1)*sc(1)
y0=tp(5)+tp(2)*sc(2)
allocate(a(nxt,nyt),row(nxt))
ir=0
do is=1,nstrip
   nrow_s=min(rps,nyt-ir)
   do k=1,nrow_s
      ir=ir+1
      read(iu,pos=soff(is)+1+(k-1)*nxt*2,iostat=io) row
      if (io/=0) call tif_err(fn,'unexpected end of the file')
      a(:,ir)=real(row,real64)
   end do
end do
close(iu)
end subroutine read_tif

subroutine tif_err(fn,msg)
character(len=*), intent(IN) :: fn, msg
write(6,*) 'Map ',fn,': ',msg
write(6,*) 'constant_mph.dat NOT modified.'
stop
end subroutine tif_err

!-----------------------------------------------------------------------------
! the value of rK_1 is replaced in constant_mph.dat, the rest of the file is
! kept byte by byte; the previous file is saved in constant_mph_prev.dat

subroutine update_constant(v)
real(real64), intent(IN) :: v
character(len=:), allocatable :: buf, new
character(len=8) :: cv
integer :: iu, io, fsize, p, q, ie, a, b, n
inquire(file='constant_mph.dat',size=fsize)
allocate(character(len=fsize) :: buf)
open(newunit=iu,file='constant_mph.dat',access='stream',form='unformatted',status='old',action='read')
read(iu,iostat=io) buf
close(iu)
if (io/=0) then
   write(6,*) 'constant_mph.dat not readable: file NOT modified'
   stop
end if
n=len(buf)
p=1
do
   q=index(buf(p:),'rK_1')
   if (q==0) then
      write(6,*) 'Label "rK_1" not found in constant_mph.dat: file NOT modified'
      stop
   end if
   p=p+q-1
   ! the label must be at the beginning of a line and followed by a blank or "="
   if (p>1) then
      if (buf(p-1:p-1)/=achar(10).and.buf(p-1:p-1)/=achar(13)) then
         p=p+1
         cycle
      end if
   end if
   if (verify(buf(p+4:p+4),' (=')/=0) then
      p=p+1
      cycle
   end if
   exit
end do
ie=p+index(buf(p:),'=')-1
a=ie+1
do while (a<=n.and.buf(a:a)==' ')
   a=a+1
end do
b=a
do while (b<=n)
   if (buf(b:b)==' '.or.buf(b:b)==achar(9).or.buf(b:b)==achar(10).or.buf(b:b)==achar(13)) exit
   b=b+1
end do
cv=es82(v)
new=buf(1:a-1)//cv//buf(b:n)
open(newunit=iu,file='constant_mph_prev.dat',access='stream',form='unformatted',status='replace',action='write')
write(iu) buf
close(iu)
open(newunit=iu,file='constant_mph.dat',access='stream',form='unformatted',status='replace',action='write')
write(iu) new
close(iu)
end subroutine update_constant

!-----------------------------------------------------------------------------
! value (text after "=") of the first line of the file that begins with label

subroutine get_txt(fname,label,val,present_flag)
character(len=*), intent(IN) :: fname, label
character(len=*), intent(OUT) :: val
logical, intent(OUT), optional :: present_flag
character(len=512) :: row
integer :: iu, ie, io, k
val=' '
if (present(present_flag)) present_flag=.false.
open(newunit=iu,file=fname,status='old',action='read',iostat=io)
if (io/=0) then
   write(6,*) 'File ',fname,' not found in the run folder'
   stop
end if
do
   read(iu,'(A)',iostat=io) row
   if (io/=0) exit
   row=adjustl(row)
   ie=index(row,'=')
   if (ie==0) cycle
   if (index(row,label)/=1) cycle
   k=len(label)+1
   if (k<ie) then
      if (verify(row(k:k),' (')/=0) cycle
   end if
   val=adjustl(row(ie+1:))
   if (present(present_flag)) present_flag=.true.
   close(iu)
   return
end do
close(iu)
if (present(present_flag)) return
write(6,*) 'Label "',label,'" not found in ',fname
stop
end subroutine get_txt

!-----------------------------------------------------------------------------
! UTM (GRS80/WGS84) -> latitude, longitude (degrees), Snyder (1987)

subroutine utm2geo(xe,yn,izone,is_south,rlat,rlon)
real(real64), intent(IN) :: xe, yn
integer, intent(IN) :: izone
logical, intent(IN) :: is_south
real(real64), intent(OUT) :: rlat, rlon
real(real64), parameter :: a=6378137.0D0, f=1.0D0/298.257222101D0, k0=0.9996D0
real(real64), parameter :: pig=3.14159265358979323846D0
real(real64) :: e2, ep2, e1, xm, ym, rmu, phi1, c1, t1, rn1, r1, dd
e2=f*(2.0D0-f)
ep2=e2/(1.0D0-e2)
e1=(1.0D0-sqrt(1.0D0-e2))/(1.0D0+sqrt(1.0D0-e2))
xm=xe-500000.0D0
ym=yn
if (is_south) ym=yn-10000000.0D0
rmu=ym/k0/(a*(1.0D0-e2/4.0D0-3.0D0*e2**2/64.0D0-5.0D0*e2**3/256.0D0))
phi1=rmu+(3.0D0*e1/2.0D0-27.0D0*e1**3/32.0D0)*sin(2.0D0*rmu) &
   & +(21.0D0*e1**2/16.0D0-55.0D0*e1**4/32.0D0)*sin(4.0D0*rmu) &
   & +(151.0D0*e1**3/96.0D0)*sin(6.0D0*rmu)+(1097.0D0*e1**4/512.0D0)*sin(8.0D0*rmu)
c1=ep2*cos(phi1)**2
t1=tan(phi1)**2
rn1=a/sqrt(1.0D0-e2*sin(phi1)**2)
r1=a*(1.0D0-e2)/(1.0D0-e2*sin(phi1)**2)**1.5D0
dd=xm/(rn1*k0)
rlat=phi1-(rn1*tan(phi1)/r1)*(dd**2/2.0D0 &
   & -(5.0D0+3.0D0*t1+10.0D0*c1-4.0D0*c1**2-9.0D0*ep2)*dd**4/24.0D0 &
   & +(61.0D0+90.0D0*t1+298.0D0*c1+45.0D0*t1**2-252.0D0*ep2-3.0D0*c1**2)*dd**6/720.0D0)
rlon=(dd-(1.0D0+2.0D0*t1+c1)*dd**3/6.0D0 &
   & +(5.0D0-2.0D0*c1+28.0D0*t1-3.0D0*c1**2+8.0D0*ep2+24.0D0*t1**2)*dd**5/120.0D0)/cos(phi1)
rlat=rlat*180.0D0/pig
rlon=(izone*6.0D0-183.0D0)+rlon*180.0D0/pig
end subroutine utm2geo

!-----------------------------------------------------------------------------
! latitude, longitude (degrees) -> UTM (GRS80/WGS84), Snyder (1987)

subroutine geo2utm(rlat,rlon,izone,is_south,xe,yn)
real(real64), intent(IN) :: rlat, rlon
integer, intent(IN) :: izone
logical, intent(IN) :: is_south
real(real64), intent(OUT) :: xe, yn
real(real64), parameter :: a=6378137.0D0, f=1.0D0/298.257222101D0, k0=0.9996D0
real(real64), parameter :: pig=3.14159265358979323846D0
real(real64) :: e2, ep2, phi, dl, rn1, t, c, aa, rm
e2=f*(2.0D0-f)
ep2=e2/(1.0D0-e2)
phi=rlat*pig/180.0D0
dl=(rlon-(izone*6.0D0-183.0D0))*pig/180.0D0
rn1=a/sqrt(1.0D0-e2*sin(phi)**2)
t=tan(phi)**2
c=ep2*cos(phi)**2
aa=dl*cos(phi)
rm=a*((1.0D0-e2/4.0D0-3.0D0*e2**2/64.0D0-5.0D0*e2**3/256.0D0)*phi &
   & -(3.0D0*e2/8.0D0+3.0D0*e2**2/32.0D0+45.0D0*e2**3/1024.0D0)*sin(2.0D0*phi) &
   & +(15.0D0*e2**2/256.0D0+45.0D0*e2**3/1024.0D0)*sin(4.0D0*phi) &
   & -(35.0D0*e2**3/3072.0D0)*sin(6.0D0*phi))
xe=500000.0D0+k0*rn1*(aa+(1.0D0-t+c)*aa**3/6.0D0 &
   & +(5.0D0-18.0D0*t+t**2+72.0D0*c-58.0D0*ep2)*aa**5/120.0D0)
yn=k0*(rm+rn1*tan(phi)*(aa**2/2.0D0+(5.0D0-t+9.0D0*c+4.0D0*c**2)*aa**4/24.0D0 &
   & +(61.0D0-58.0D0*t+t**2+600.0D0*c-330.0D0*ep2)*aa**6/720.0D0))
if (is_south) yn=yn+10000000.0D0
end subroutine geo2utm

end program rk1_gen
