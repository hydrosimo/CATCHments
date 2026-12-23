!-----------------------------------------------------------------------------
! MC_GWF
!
! La subroutine MC_GWF realizza il metodo Muskingum-Cunge per la trasformazione
! dell'idrogramma di inflow, Q_gwf_inflow, e dell'idrogramma dei contributi
! laterali, q_subland, nell'idrogramma di outflow, Q_gwf_outflow, per il 
! generico tratto ll_link del generico link, l_link, del bacino discretizzato. 
!
!-----------------------------------------------------------------------------

subroutine mc_gwf(Wgwn, b1gwn, Pgwn, d1gwn, pendenza_l_link, &
     &           rL_ll_link, Q_gwf_inflow,  &
     &           Q_gwf_inflow_km1, qq_subland, Q_gwf_outflow_km1, Q_gwf_outflow)

use iso_fortran_env
use sgwf_mod

implicit none

real(real64), intent(IN) :: Wgwn, b1gwn, Pgwn, d1gwn
real(real64), intent(IN) :: pendenza_l_link
real(real64), intent(IN) :: rL_ll_link

real(real64), intent(IN) :: Q_gwf_inflow, Q_gwf_inflow_km1, Q_gwf_outflow_km1
real(real64), intent(IN) :: qq_subland
real(real64), intent(OUT) :: Q_gwf_outflow

real(real64) :: rKh_gwf_comp
real(real64) :: D, C1, C2, C3, C4, X, Qc
real(real64) :: ck, cu, cX
real(real64) :: beta, delta_s, delta_tt


! caratteristiche del tratto elementare del link
! versante: A_monte_inflow.lt.A_threshold
! canale: A_monte_inflow.ge.A_threshold

rKh_gwf_comp=rKh_gwf_c

beta=atan(pendenza_l_link) ! inclination angle
delta_s=rL_ll_link

! decomposizione degli intervalli delta_t

delta_tt=delta_t/nr_gwf

! calcolo della celerita' sul link

ck=rKh_gwf_comp*sin(beta)
!       WRITE(6,*)'ck=',ck
cu=ck*delta_tt/delta_s
!       WRITE(6,*)'cu=',cu

! metodo Muskingum-Cunge

cX=(3+2*d1gwn)/3.*Wgwn*sin(beta)*ck*delta_s/cos(beta)
!       WRITE(6,*)'cX=',cX



Qc=1/3.*(Q_gwf_inflow_km1+Q_gwf_outflow_km1+Q_gwf_inflow)
!          WRITE(6,*)'Qc=',Qc
D=Qc**(1-b1gwn)/cX
if (D.lt.(1-cu)) D=1-cu
X=0.5*(1-D)
!  if (X.le.0.0) WRITE(6,*)'X=',X
!  if (X.ge.0.5) WRITE(6,*)'X=',X
!  if (X.le.0.0) X=0.0D0
!  if (X.ge.0.5) X=0.5D0

C1=(cu-2*X)/(2*(1-X)+cu)
!          if (C1.lt.0.0D0) WRITE(6,*)'C1=',C1
!          if (C1.lt.0.0D0) C1=0.0D0
C2=(cu+2*X)/(2*(1-X)+cu)
C3=(2*(1-X)-cu)/(2*(1-X)+cu)
!          WRITE(6,*)'C1+C2+C3=',C1+C2+C3
C4=(2*ck*delta_tt)/(2*(1-X)+cu)
Q_gwf_outflow=C1*Q_gwf_inflow+C2*Q_gwf_inflow_km1+C3*Q_gwf_outflow_km1+C4*qq_subland

if (Q_gwf_outflow.lt.0.0D0) Q_gwf_outflow=0.0D0

end subroutine mc_gwf
