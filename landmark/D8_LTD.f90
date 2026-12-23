!-----------------------------------------------------------------------------
!
! D8_LTD
!
! The subroutine River_net calculates the drainage directions with D8-LTD
! method and defines drainage network
!
!-----------------------------------------------------------------------------

subroutine D8_LTD(id_dr,sumdev,i_out,j_out,ndfl)

use pnt_net

implicit none

integer (kind=ISP), intent(in) :: id_dr
integer (kind=ISP), intent(out) :: i_out,j_out
integer (kind=ISP), intent(out) :: ndfl
real (kind=RSP), intent(out) ::  sumdev
!character (len=1), intent(out) :: ndfl


!INTEGER (kind=ISP) :: cnt_do,id_i,id_j

integer (kind=ISP) :: i,j,ii,jj,l,id_mx
integer (kind=ISP), pointer ::id_curr
integer (kind=ISP) :: i_out1_mx,j_out1_mx,i_out2_mx,j_out2_mx
integer (kind=ISP) :: i_out1(9),j_out1(9),i_out2(9),j_out2(9)
real (kind=RSP) :: e0,e1,e2,pi
real (kind=RSP) :: a1,a2

real (kind=RSP) :: dev_1,dev_2,sumdev_in,sumdev_1,sumdev_2,curr_elev
real (kind=RSP) :: r,s_max_facet,e1_fmx,e2_fmx,r_mx,s_mx,sigma_mx
real (kind=RSP) :: e(9),e1_fmax(9),e2_fmax(9),r_max(9),s_max(9), sigma(9)

pi=4.0_RSP*atan(1.0_RSP)
sumdev=0.0_RSP;
i_out=0_ISP;
j_out=0_ISP;
e(1:9)=0.0_RSP;
s_max(1:9)=nodata;
l=0_ISP;
!ndfl='e'; ! no data flag, 'e' other, 'o' boundary outflow
ndfl=1_ISP; ! no data flag, 1 other, 0 boundary outflow

i=dr_pt(id_dr)%i
j=dr_pt(id_dr)%j
sumdev_in=dr_pt_out(id_dr)%sumdev

do jj=j-1,j+1
    do ii=i+1,i-1,-1
        l=l+1
        if (ii <= 0 .or. ii >= N+1) then
            ndfl=0  ! no data flag
            goto 1200
        end if
        if (jj <= 0 .or. jj >= M+1) then
            ndfl=0  ! no data flag
            goto 1200
        end if 
        !id_curr => mat_id(ii*2-1,jj*2-1)%id_pnt
        if (.not.associated(mat_id(ii*2-1,jj*2-1)%id_pnt)) then
        !if (id_curr <= nodata) then
            ndfl=0  ! no data flag
            goto 1200
        end if
        id_curr => mat_id(ii*2-1,jj*2-1)%id_pnt
        curr_elev=dr_pt(id_curr)%Z      
        if (curr_elev <= nodata) then
            ndfl=0  ! no data flag
            goto 1200
        end if
        e(l)=curr_elev;      
        1200 continue
    end do
end do

e0=e(5)

!
! triangle 021
!
e1=e(2)
e2=e(1)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(1)=e1
    e2_fmax(1)=e2
    r_max(1)=r
    s_max(1)=s_max_facet
    i_out1(1)=i
    j_out1(1)=j-1
    i_out2(1)=i+1
    j_out2(1)=j-1
    sigma(1)=+1.0
end if
!
! triangle 023
!
e1=e(2)
e2=e(3)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(2)=e1
    e2_fmax(2)=e2
    r_max(2)=r
    s_max(2)=s_max_facet
    i_out1(2)=i
    j_out1(2)=j-1
    i_out2(2)=i-1
    j_out2(2)=j-1
    sigma(2)=-1.0
end if
!
! triangle 063
!
e1=e(6)
e2=e(3)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(3)=e1
    e2_fmax(3)=e2
    r_max(3)=r
    s_max(3)=s_max_facet
    i_out1(3)=i-1
    j_out1(3)=j
    i_out2(3)=i-1
    j_out2(3)=j-1
    sigma(3)=+1.0
end if
!
! triangle 069
!
e1=e(6)
e2=e(9)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(4)=e1
    e2_fmax(4)=e2
    r_max(4)=r
    s_max(4)=s_max_facet
    i_out1(4)=i-1
    j_out1(4)=j
    i_out2(4)=i-1
    j_out2(4)=j+1
    sigma(4)=-1.0
end if
!
! triangle 089
!
e1=e(8)
e2=e(9)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(6)=e1
    e2_fmax(6)=e2
    r_max(6)=r
    s_max(6)=s_max_facet
    i_out1(6)=i
    j_out1(6)=j+1
    i_out2(6)=i-1
    j_out2(6)=j+1
    sigma(6)=+1.0
end if
!
! triangle 087
!
e1=e(8)
e2=e(7)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(7)=e1
    e2_fmax(7)=e2
    r_max(7)=r
    s_max(7)=s_max_facet
    i_out1(7)=i
    j_out1(7)=j+1
    i_out2(7)=i+1
    j_out2(7)=j+1
    sigma(7)=-1.0
end if
!
! triangle 047
!
e1=e(4)
e2=e(7)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(8)=e1
    e2_fmax(8)=e2
    r_max(8)=r
    s_max(8)=s_max_facet
    i_out1(8)=i+1
    j_out1(8)=j
    i_out2(8)=i+1
    j_out2(8)=j+1
    sigma(8)=+1.0
end if
!
! triangle 041
!
e1=e(4)
e2=e(1)
if (abs(e1*e2).gt.epsilon(e1*e2)) then      
    call facet(e0,e1,e2,r,s_max_facet)
    e1_fmax(9)=e1
    e2_fmax(9)=e2
    r_max(9)=r
    s_max(9)=s_max_facet
    i_out1(9)=i+1
    j_out1(9)=j
    i_out2(9)=i+1
    j_out2(9)=j-1
    sigma(9)=-1.0
end if

!DO cnt_do=1,9
!if (s_max(cnt_do)>nodata) then
!WRITE(6,*) 'cnt_do',cnt_do
!WRITE(6,*) 's_max',s_max(cnt_do)
!WRITE(6,*) 'e1_fmax',e1_fmax(cnt_do)
!WRITE(6,*) 'e2_fmax',e2_fmax(cnt_do)
!WRITE(6,*) 'i_out1',i_out1(cnt_do)
!WRITE(6,*) 'j_out1',j_out1(cnt_do)
!WRITE(6,*) 'i_out2',i_out2(cnt_do)
!WRITE(6,*) 'j_out2',j_out2(cnt_do)
!END IF
!END DO


s_mx=maxval(s_max,1)
id_mx=maxloc(s_max,1)
e1_fmx=e1_fmax(id_mx)
e2_fmx=e2_fmax(id_mx)
r_mx=r_max(id_mx)
i_out1_mx=i_out1(id_mx)
j_out1_mx=j_out1(id_mx)
i_out2_mx=i_out2(id_mx)
j_out2_mx=j_out2(id_mx)
sigma_mx=sigma(id_mx)

if (s_mx > 0.0) then
    !calculate deviations dev_1 and dev_2 for D8-LTD method
    dev_1=delta_x*sin(r_mx)        ! delta_x=delta_y
    dev_2=delta_x*sqrt(2.0_RSP)*sin(pi/4.0-r_mx)    ! delta_x=delta_y
    !if (dabs(sigma-1.0_REP).lt.epsilon(sigma-1.0_REP)) then
    if (sigma_mx == 1) then
        dev_2=-dev_2
    else ! if (sigma.eq.-1) then
        dev_1=-dev_1
    end if
    sumdev_1=sumdev_in+dev_1
    sumdev_2=sumdev_in+dev_2
    a1=abs(sumdev_1)
    a2=abs(sumdev_2)
    if (a1 == a2 .and. e0 > e1_fmx) then
        sumdev=sumdev_1
        i_out=i_out1_mx
        j_out=j_out1_mx
    else
        if (a1 < a2 .and. e0 > e1_fmx) then
            sumdev=sumdev_1
            i_out=i_out1_mx
            j_out=j_out1_mx
        elseif (a1 > a2 .or. e0 > e2_fmx) then
            sumdev=sumdev_2
            i_out=i_out2_mx
            j_out=j_out2_mx
        end if
    end if
end if

end subroutine D8_LTD


!-----------------------------------------------------------------------------
!
! FACET
!
! The subroutine FACET calculates the aspect and the slope (positive
! downward) of the steepest direction within a given triangle (facet).
!
!-----------------------------------------------------------------------------

subroutine facet(e0,e1,e2,r,s_max_facet)

use pnt_net

implicit none

real(kind=RSP), intent(in) :: e0,e1,e2
real(kind=RSP), intent(out) :: r,s_max_facet
real(kind=RSP) :: pi
real(kind=RSP) :: s1,s2,sp,sd

pi=4.0_RSP*atan(1.0_RSP)

s1=(e0-e1)/delta_x ! delta_x=delta_y
s2=(e1-e2)/delta_x ! delta_x=delta_y
if (abs(s1).lt.epsilon(s1)) then
   if (s2.ge.0.0_RSP) then
      r=+pi/2.0_RSP ! valore di comodo per s1=s2=0
   else ! if (s2.lt.0.0E0) then
      r=-pi/2.0_RSP
   end if
else
   r=atan(s2/s1)
end if

sp=sqrt(s1**2+s2**2)
sd=(e0-e2)/sqrt(delta_x**2+delta_y**2)


if (r.ge.0.0_RSP.and.r.le.pi/4.0_RSP.and.s1.ge.0.0_RSP) then
   s_max_facet=sp
else
   if (s1.gt.sd) then
      s_max_facet=s1
      r=0.0_RSP
   else
      s_max_facet=sd
      r=pi/4.0_RSP
   end if
end if

return
end subroutine facet
