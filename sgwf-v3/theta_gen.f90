!-----------------------------------------------------------------------------
! THETA_GEN
!
! Initial soil moisture of the event from the ERA5-Land reanalysis (Copernicus
! Climate Change Service), downloaded automatically for the date of the event.
!
! The program is run in the run folder, before PAR_GEN. It reads
!    input_theta.dat     date and hour of the beginning of the event (new file)
!    gu.asc              to locate the basin (cells different from 0 and NoData)
!    constant_mph.dat    rn, theta_r, Z_up, Z_low (only read, never written)
! and writes
!    theta_gen_download.csv   the data as downloaded
!    theta_ini.dat            the result: rk_theta_up, rk_theta_low and the details
!    constant_mph.dat         only the values of rk_theta_up and rk_theta_low are
!                             replaced (if "Aggiorna constant_mph" = 1, default);
!                             the previous file is saved in constant_mph_prev.dat
!
! If the download fails the program stops with a message and constant_mph.dat
! is left as it is. Then PAR_GEN, RG, SF as usual.
!
! Method. In RG the initial water content is theta = theta_r + rk_theta*(rn-theta_r),
! so that rk_theta = (theta - theta_r)/(rn - theta_r), limited to [0,1].
! theta is the volumetric water content of ERA5-Land (m3/m3), averaged on the
! sampling points of the basin and on the ERA5-Land layers (0-7, 7-28, 28-100,
! 100-255 cm) with weights equal to their overlap with the layers of the model:
! upper layer [0, Z_up], lower layer [Z_up, Z_up+Z_low].
!
! The download is done with curl (included in Windows 10/11) from the
! Open-Meteo archive, that redistributes ERA5-Land without registration.
!-----------------------------------------------------------------------------

program theta_gen

use iso_fortran_env

implicit none

integer, parameter :: np_max=100
integer, parameter :: nl=4
real(real64), parameter :: zl(0:nl)=(/0.0D0,0.07D0,0.28D0,1.00D0,2.55D0/)
character(len=*), parameter :: var_list='soil_moisture_0_to_7cm,soil_moisture_7_to_28cm,'// &
   & 'soil_moisture_28_to_100cm,soil_moisture_100_to_255cm'

character(len=10) :: date_ev
character(len=16) :: time_ev
character(len=64) :: cval
character(len=8192) :: url, cmd, line
character(len=32) :: field(12)

integer :: hour_ev, zone, ios, istat, i, j, l, np, step, nf, col_t, id_loc, n_ok, i_upd
integer :: ncols, nrows
real(real64) :: xll, yll, cs, nodata, spacing
real(real64) :: rn, theta_r, Z_up, Z_low
real(real64) :: x, y, lat, lon
real(real64), allocatable :: gu(:,:)
real(real64) :: plat(np_max), plon(np_max)
real(real64) :: th(nl,np_max), w_up(nl), w_low(nl), wsum
real(real64) :: th_up(np_max), th_low(np_max), th_up_m, th_low_m, rk_up, rk_low
logical :: ok(np_max), found, south

write(6,*) ' '
write(6,*) 'THETA_GEN: initial soil moisture from ERA5-Land'
write(6,*) ' '

!-----------------------------------------------------------------------------
! input_theta.dat

call get_txt('input_theta.dat','Data inizio evento',cval)
date_ev=adjustl(cval)
if (len_trim(date_ev)/=10.or.date_ev(5:5)/='-'.or.date_ev(8:8)/='-') then
   write(6,*) 'input_theta.dat: the date must be written as yyyy-mm-dd, found: ',trim(cval)
   stop
end if
call get_txt('input_theta.dat','Ora inizio evento',cval)
read(cval,*,iostat=ios) hour_ev
if (ios/=0.or.hour_ev<0.or.hour_ev>23) then
   write(6,*) 'input_theta.dat: the hour must be between 0 and 23'
   stop
end if
call get_txt('input_theta.dat','Fuso UTM',cval)
read(cval,*,iostat=ios) zone
if (ios/=0.or.zone<1.or.zone>60) then
   write(6,*) 'input_theta.dat: wrong UTM zone'
   stop
end if
call get_txt('input_theta.dat','Emisfero',cval)
cval=adjustl(cval)
south=(cval(1:1)=='S'.or.cval(1:1)=='s')
call get_txt('input_theta.dat','Passo punti',cval)
read(cval,*,iostat=ios) spacing
if (ios/=0.or.spacing<=0.0D0) spacing=5.0D0
write(time_ev,'(A10,A1,I2.2,A3)') date_ev,'T',hour_ev,':00'

!-----------------------------------------------------------------------------
! constant_mph.dat (only read)

call get_txt('constant_mph.dat','rn',cval)
read(cval,*) rn
call get_txt('constant_mph.dat','theta_r',cval)
read(cval,*) theta_r
call get_txt('constant_mph.dat','Z_up',cval)
read(cval,*) Z_up
call get_txt('constant_mph.dat','Z_low',cval)
read(cval,*) Z_low

!-----------------------------------------------------------------------------
! gu.asc: sampling points inside the basin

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

step=max(1,nint(spacing*1000.0D0/cs))
do
   np=0
   do i=max(1,step/2),nrows,step
      do j=max(1,step/2),ncols,step
         if (gu(j,i)/=0.0D0.and.gu(j,i)/=nodata) np=np+1
      end do
   end do
   if (np<=np_max) exit
   step=step+max(1,step/4)
end do
if (np==0) then
   ! very small basin: one point, the centre of the basin cells
   x=0.0D0
   y=0.0D0
   do i=1,nrows
      do j=1,ncols
         if (gu(j,i)/=0.0D0.and.gu(j,i)/=nodata) then
            np=np+1
            x=x+xll+(j-0.5D0)*cs
            y=y+yll+(nrows-i+0.5D0)*cs
         end if
      end do
   end do
   if (np==0) then
      write(6,*) 'gu.asc: no cell of the basin found'
      stop
   end if
   call utm2geo(x/np,y/np,zone,south,plat(1),plon(1))
   np=1
else
   np=0
   do i=max(1,step/2),nrows,step
      do j=max(1,step/2),ncols,step
         if (gu(j,i)/=0.0D0.and.gu(j,i)/=nodata) then
            np=np+1
            x=xll+(j-0.5D0)*cs
            y=yll+(nrows-i+0.5D0)*cs
            call utm2geo(x,y,zone,south,plat(np),plon(np))
         end if
      end do
   end do
end if
deallocate(gu)
write(6,'(A,I4,A,F6.2,A)') ' sampling points in the basin: ',np,'  (spacing ',step*cs/1000.0D0,' km)'

!-----------------------------------------------------------------------------
! download

url='https://archive-api.open-meteo.com/v1/archive?latitude='
do i=1,np
   write(cval,'(F9.4)') plat(i)
   url=trim(url)//trim(adjustl(cval))
   if (i<np) url=trim(url)//','
end do
url=trim(url)//'&longitude='
do i=1,np
   write(cval,'(F9.4)') plon(i)
   url=trim(url)//trim(adjustl(cval))
   if (i<np) url=trim(url)//','
end do
url=trim(url)//'&start_date='//date_ev//'&end_date='//date_ev//'&hourly='//var_list// &
   & '&models=era5_land&timezone=GMT&format=csv'
cmd='curl -s -f -o theta_gen_download.csv "'//trim(url)//'"'
write(6,*) 'download of ERA5-Land for ',time_ev,' UTC ...'
call execute_command_line(trim(cmd),exitstat=istat,cmdstat=ios)
if (ios/=0.or.istat/=0) then
   write(6,*) 'Download failed (curl exit code ',istat,').'
   write(6,*) 'Check the internet connection and the date (ERA5-Land is available about 5 days late).'
   stop
end if

!-----------------------------------------------------------------------------
! reading of the downloaded table: rows of the hour of the event

open(21,file='theta_gen_download.csv',status='old',action='read',iostat=ios)
if (ios/=0) then
   write(6,*) 'File theta_gen_download.csv not found'
   stop
end if
ok=.false.
found=.false.
col_t=0
do
   read(21,'(A)',iostat=ios) line
   if (ios/=0) exit
   call split(line,field,nf)
   if (.not.found) then
      ! header of the data table: "time,..." or "location_id,time,..."
      do i=1,min(nf,2)
         if (trim(field(i))=='time') then
            col_t=i
            found=.true.
         end if
      end do
      cycle
   end if
   if (nf<col_t+nl) cycle
   if (trim(field(col_t))/=time_ev) cycle
   id_loc=1
   if (col_t==2) then
      read(field(1),*,iostat=ios) id_loc
      if (ios/=0) cycle
      id_loc=id_loc+1
   end if
   if (id_loc<1.or.id_loc>np) cycle
   ok(id_loc)=.true.
   do l=1,nl
      read(field(col_t+l),*,iostat=ios) th(l,id_loc)
      if (ios/=0) ok(id_loc)=.false.
      if (ok(id_loc)) then
         if (th(l,id_loc)/=th(l,id_loc)) ok(id_loc)=.false.     ! NaN
      end if
   end do
end do
close(21)
n_ok=count(ok(1:np))
if (n_ok==0) then
   write(6,*) 'No valid value found in theta_gen_download.csv for ',time_ev
   stop
end if

!-----------------------------------------------------------------------------
! weights of the ERA5-Land layers on the two layers of the model

call overlap(0.0D0,Z_up,w_up)
call overlap(Z_up,Z_up+Z_low,w_low)

th_up_m=0.0D0
th_low_m=0.0D0
do i=1,np
   if (.not.ok(i)) cycle
   th_up(i)=sum(w_up*th(:,i))
   th_low(i)=sum(w_low*th(:,i))
   th_up_m=th_up_m+th_up(i)/n_ok
   th_low_m=th_low_m+th_low(i)/n_ok
end do
rk_up=min(max((th_up_m-theta_r)/(rn-theta_r),0.0D0),1.0D0)
rk_low=min(max((th_low_m-theta_r)/(rn-theta_r),0.0D0),1.0D0)

!-----------------------------------------------------------------------------
! output

open(22,file='theta_ini.dat',status='replace',action='write')
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A)') '! THETA_GEN: initial soil moisture from ERA5-Land (Copernicus C3S, via Open-Meteo)'
write(22,'(A)') '! Values to be copied in constant_mph.dat, then run PAR_GEN, RG, SF'
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A,F4.2)') 'rk_theta_up (gi) =          ',rk_up
write(22,'(A,F4.2)') 'rk_theta_low (ri) =         ',rk_low
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A,A,A)') '! event start (UTC)            : ',time_ev,' '
write(22,'(A,I4,A,I4)') '! points with data / total     : ',n_ok,' /',np
write(22,'(A,F6.3,A,F6.3,A,F6.3,A)') '! theta upper layer (m3/m3)    : ',th_up_m, &
   & '   (min ',minval(th_up(1:np),mask=ok(1:np)),', max ',maxval(th_up(1:np),mask=ok(1:np)),')'
write(22,'(A,F6.3,A,F6.3,A,F6.3,A)') '! theta lower layer (m3/m3)    : ',th_low_m, &
   & '   (min ',minval(th_low(1:np),mask=ok(1:np)),', max ',maxval(th_low(1:np),mask=ok(1:np)),')'
write(22,'(A,F6.3,A,F6.3)') '! rn, theta_r (constant_mph)   : ',rn,' ,',theta_r
write(22,'(A,F6.3,A,F6.3)') '! Z_up, Z_low (m)              : ',Z_up,' ,',Z_low
write(22,'(A,4F6.2)') '! weights ERA5 layers, upper   : ',w_up
write(22,'(A,4F6.2)') '! weights ERA5 layers, lower   : ',w_low
write(22,'(A)') '! rk_theta = (theta - theta_r)/(rn - theta_r), limited to [0,1]'
write(22,'(A)') '--------------------------------------------------------------------------------'
write(22,'(A)') '! point   lat      lon      th_0-7  th_7-28 th_28-100 th_100-255  th_up  th_low'
do i=1,np
   if (ok(i)) then
      write(22,'(A,I5,2F9.4,4F9.3,2F8.3)') '! ',i,plat(i),plon(i),th(:,i),th_up(i),th_low(i)
   else
      write(22,'(A,I5,2F9.4,A)') '! ',i,plat(i),plon(i),'   no data'
   end if
end do
close(22)

write(6,*) ' '
write(6,'(A,F6.3,A,F6.3)') ' theta upper layer (m3/m3) = ',th_up_m,'    theta lower layer (m3/m3) = ',th_low_m
write(6,*) ' '
write(6,'(A,F4.2)') ' rk_theta_up (gi) =          ',rk_up
write(6,'(A,F4.2)') ' rk_theta_low (ri) =         ',rk_low
write(6,*) ' '
!-----------------------------------------------------------------------------
! update of constant_mph.dat (only the two values, the rest of the file is
! kept byte by byte; the previous file is saved in constant_mph_prev.dat)

call get_txt('input_theta.dat','Aggiorna constant_mph.dat',cval,found)
if (.not. found) call get_txt('input_theta.dat','Aggiorna constant_mph',cval,found)
i_upd=1
if (found) then
   read(cval,*,iostat=ios) i_upd
   if (ios/=0) i_upd=1
end if
if (i_upd==1) then
   call update_constant(rk_up,rk_low)
   write(6,*) 'constant_mph.dat updated (previous file saved in constant_mph_prev.dat).'
   write(6,*) 'Now run PAR_GEN, RG, SF.'
else
   write(6,*) 'Result written in theta_ini.dat: copy the two values in constant_mph.dat,'
   write(6,*) 'then run PAR_GEN, RG, SF.'
end if

contains

!-----------------------------------------------------------------------------
! the values of rk_theta_up and rk_theta_low are replaced in constant_mph.dat

subroutine update_constant(v_up,v_low)
real(real64), intent(IN) :: v_up, v_low
character(len=:), allocatable :: buf, new
integer :: iu, io, fsize
inquire(file='constant_mph.dat',size=fsize)
allocate(character(len=fsize) :: buf)
open(newunit=iu,file='constant_mph.dat',access='stream',form='unformatted',status='old',action='read')
read(iu,iostat=io) buf
close(iu)
if (io/=0) then
   write(6,*) 'constant_mph.dat not readable: file NOT modified'
   stop
end if
new=buf
call put_val(new,'rk_theta_up',v_up)
call put_val(new,'rk_theta_low',v_low)
open(newunit=iu,file='constant_mph_prev.dat',access='stream',form='unformatted',status='replace',action='write')
write(iu) buf
close(iu)
open(newunit=iu,file='constant_mph.dat',access='stream',form='unformatted',status='replace',action='write')
write(iu) new
close(iu)
end subroutine update_constant

!-----------------------------------------------------------------------------
! in the text txt, the value after "=" of the line that begins with label is
! replaced by v (format F4.2)

subroutine put_val(txt,label,v)
character(len=:), allocatable, intent(INOUT) :: txt
character(len=*), intent(IN) :: label
real(real64), intent(IN) :: v
character(len=4) :: cv
integer :: p, q, ie, a, b, n
n=len(txt)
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
do while (a<=n.and.txt(a:a)==' ')
   a=a+1
end do
b=a
do while (b<=n)
   if (txt(b:b)==' '.or.txt(b:b)==achar(9).or.txt(b:b)==achar(10).or.txt(b:b)==achar(13)) exit
   b=b+1
end do
write(cv,'(F4.2)') v
txt=txt(1:a-1)//cv//txt(b:n)
end subroutine put_val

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
   ! after the label only blanks or a note in brackets, e.g. "rn =", "Z_up =", "rk_theta_up (gi) ="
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
! fields of a comma separated row

subroutine split(row,fld,n)
character(len=*), intent(IN) :: row
character(len=*), intent(OUT) :: fld(:)
integer, intent(OUT) :: n
integer :: a, b, lr
n=0
fld=' '
lr=len_trim(row)
if (lr==0) return
a=1
do
   b=index(row(a:lr),',')
   if (n==size(fld)) exit
   n=n+1
   if (b==0) then
      fld(n)=adjustl(row(a:lr))
      exit
   end if
   fld(n)=adjustl(row(a:a+b-2))
   a=a+b
   if (a>lr) exit
end do
end subroutine split

!-----------------------------------------------------------------------------
! weights of the ERA5-Land layers on the model layer [za,zb] (sum = 1)

subroutine overlap(za,zb,w)
real(real64), intent(IN) :: za, zb
real(real64), intent(OUT) :: w(nl)
integer :: k
real(real64) :: zbot
do k=1,nl
   zbot=zl(k)
   if (k==nl) zbot=max(zl(nl),zb)        ! the deepest layer is extended if needed
   w(k)=max(0.0D0,min(zb,zbot)-max(za,zl(k-1)))
end do
wsum=sum(w)
if (wsum>0.0D0) then
   w=w/wsum
else
   w=0.0D0
   w(1)=1.0D0
end if
end subroutine overlap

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

end program theta_gen
