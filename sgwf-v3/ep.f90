!-----------------------------------------------------------------------------
! EP

! La subroutine EP genera i valori dei tassi di evaporazione potenziale 
! per la generica cella elementare (i,j), 
!-----------------------------------------------------------------------------


subroutine ep(h, LAI, p_a, T_z1, T_z2, u_z2, rh_z2, Qn, e_ip, delta, gamma, r_a)

use iso_fortran_env
use sgwf_mod

implicit none

real(real64), intent(IN) :: h,LAI
real(real64), intent(IN) :: p_a,T_z1,T_z2
real(real64), intent(INOUT) :: u_z2,rh_z2

real(real64), intent(INOUT) :: Qn  
real(real64), intent(OUT) :: e_ip,delta,gamma,r_a

real(real64) :: c_pa, e_s, d, z0, z1, z2, rho_a, e_s_z2, rLe, e_z2
real(real64) :: u_z2_phantom=0.01 ! m s-1
real(real64) :: Rd=287.6 ! m2 s-2 K-1
! real(real64) :: z_misure=17.0 !  Rio Missiaga
real(real64) :: z_misure=5.0 !  Zwalw AWS
real(real64) :: vk=0.41
real(real64) :: rho_acqua=1000.0 ! kg m-3

z0=0.1*h
d=0.75*h
z1=z0+d
z2=z_misure
if (z2.lt.z1) then 
    WRITE(6,*) 'h,z1,z2 =',h,z1,z2
    write(6,*) 'z2<z1 in ep'
    stop
end if

! calcolo del gradiente di e_s rispetto a T

! WRITE(6,*) ' '
! WRITE(6,*) 'dentro EP'
! WRITE(6,*) 'Qn = ',Qn 
! WRITE(6,*) 'p_a, T_z1, T_z2 = ',p_a,T_z1,T_z2
! WRITE(6,*) 'u_z2, rh_z2 = ',u_z2,rh_z2


e_s=611.0*exp(17.27*(T_z1-273.15)/(237.3+(T_z1-273.15)))
e_z2=e_s*rh_z2
delta=4098.0*e_s/(237.3+(T_z1-273.15))**2.0

! eventuale elaborazione di Qn

!         ...

! calcolo di rho_a
rho_a=p_a/(Rd*T_z2)*(1-0.378*e_z2/p_a)
!          WRITE(6,*)'l=',l,' rho_a=',rho_a

! calcolo di c_pa

c_pa=1005.0 ! J kg-1 C-1

! calcolo di r_a

if (u_z2.lt.u_z2_phantom) u_z2=u_z2_phantom

r_a=(log((z2-d)/z0))**2./(u_z2*vk**2.)    

! calcolo di e_s_z2

e_s_z2=611.0*exp(17.27*(T_z2-273.15)/(237.3+(T_z2-273.15)))
!          WRITE(6,*)'l=',l,' e_s_z2=',e_s_z2

! calcolo di gamma

rLe=(597.3-0.57*(T_z1-273.15))*4.186E+03 ! J kg-1
gamma=c_pa/(0.622*rLe)*p_a
!          WRITE(6,*)'l=',l,' rLe=',rLe

! calcolo di e_ip

if (Qn.ge.0.0D0) then
    e_ip=(delta*Qn+rho_a*c_pa/r_a*(e_s_z2-e_z2))/(delta+gamma)/(rLe*rho_acqua)
!             WRITE(6,*)'l=',l,' e_ip=',e_ip(l)*3.6E+06*24.0 ! mm day-1
else
    e_ip=0.0D0
!             WRITE(6,*)'e_ip(',l,')=',e_ip(l)
end if

end subroutine ep
