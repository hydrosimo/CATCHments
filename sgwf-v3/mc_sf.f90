!-----------------------------------------------------------------------------
!
! MC_SF
!
! La subroutine MC_SF realizza il metodo Muskingum-Cunge per la trasformazione
! dell'idrogramma di inflow, Q_sf_inflow, e dell'idrogramma dei contributi
! laterali, q_overland, nell'idrogramma di outflow, Q_sf_outflow, per il 
! generico tratto ll_link del generico link, l_link, del bacino discretizzato. 
!
!-----------------------------------------------------------------------------

subroutine mc_sf(Wsn, b1sn, Psn, d1sn,  &
     &           rkS_sf_comp, eQ_sf_outflow, pendenza_l_link, &
     &           rL_ll_link, Q_sf_inflow_km1, Q_sf_inflow,  &
     &           qq_overland, Q_sf_outflow_km1, Q_sf_outflow)

use iso_fortran_env
use sgwf_mod

implicit none

real(real64), intent(IN) :: Wsn, b1sn, Psn, d1sn
real(real64), intent(IN) :: rkS_sf_comp, eQ_sf_outflow
real(real64), intent(IN) :: pendenza_l_link
real(real64), intent(IN) :: rL_ll_link

real(real64), intent(IN) :: Q_sf_inflow, Q_sf_inflow_km1, Q_sf_outflow_km1
real(real64), intent(IN) :: qq_overland
real(real64), intent(OUT) :: Q_sf_outflow

integer(int64) :: it, max_it

real(real64) :: Qcph
real(real64) :: D, C1, C2, C3, C4, X, Qc
real(real64) :: cc, ccu, ck, cu, cX
real(real64) :: beta, delta_s
real(real64) :: delta_Q_sf_outflow, Q_sf_outflow_prev

Qcph=0.001D0 ! m3 s-1
       
beta=atan(pendenza_l_link) ! inclination angle
delta_s=rL_ll_link ! lunghezza

! decomposizione degli intervalli delta_t

delta_tt=delta_t/nr_sf

! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*) 'delta_tt',delta_tt
! WRITE(6,*) 'Wsn = ',Wsn
! WRITE(6,*) 'pendenza_l_link = ',pendenza_l_link
! WRITE(6,*) 'd1sn = ',d1sn
! WRITE(6,*) 'Psn = ',Psn
! WRITE(6,*) 'rkS_sf_comp = ',rkS_sf_comp
! WRITE(6,*) 'beta = ',beta
! END IF  



! metodo Muskingum-Cunge a celerita' variabile
!
 cc=5.0D0/(3.0D0+2.0D0*d1sn)*Psn**(-2.0D0/5.0D0)*rkS_sf_comp**(3.0D0/5.0D0)*sin(beta)**(3.0D0/10.0D0)
 ccu=delta_tt/delta_s
cX=(3.0D0+2.0D0*d1sn)/3.0D0*Wsn*sin(beta)*delta_s/cos(beta)
! IF (curr_lk==cnt_lk_w) then
! WRITE(6,*) '5./(3+2*d1sn)',5./(3+2*d1sn) 
! WRITE(6,*) 'Psn**(-2/5.)',Psn**(-2/5.)
! WRITE(6,*) 'rkS_sf_comp**(3/5.)',rkS_sf_comp**(3/5.)
! WRITE(6,*) 'sin(beta)**(3/10.)',sin(beta)**(3/10.)
! WRITE(6,*) 'cc',cc
! WRITE(6,*) 'ccu',ccu
! WRITE(6,*)'cX=',cX
! END IF       

! cu_min=1000.0
! cu_max=0.0
Qc=1.0D0/3.0D0*(Q_sf_inflow_km1+Q_sf_outflow_km1+Q_sf_inflow)
!  WRITE(6,*)'Qc=',Qc
if (Qc.lt.Qcph) Qc=Qcph
ck=cc*Qc**(2.0D0/5.0D0*(1.0D0-d1sn))
cu=ccu*ck

! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*) 'ck',ck
! WRITE(6,*) 'cu',cu
! END IF  

D=Qc**(1.0D0-b1sn)/cX/ck
if (D.lt.(1.0D0-cu)) D=1.0D0-cu
X=0.5D0*(1.0D0-D)
! IF (curr_lk==cnt_lk_w) THEN
! WRITE(6,*) 'Qc = ',Qc
! WRITE(6,*) 'b1sn = ',b1sn
! WRITE(6,*) 'D = ',D
! WRITE(6,*)'X = ',X
! END IF

! IF (X<0) X=0.0  ! DA CANC AGGIUNTA GM PER PROVA

! if (X.le.0.0) WRITE(6,*)'X=',X
! if (X.ge.0.5) WRITE(6,*)'X=',X
C1=(cu-2.0D0*X)/(2.0D0*(1.0D0-X)+cu)
!  if (C1.lt.0.0D0) WRITE(6,*)'C1=',C1
C2=(cu+2.0D0*X)/(2.0D0*(1.0D0-X)+cu)
C3=(2.0D0*(1.0D0-X)-cu)/(2.0D0*(1.0D0-X)+cu)
C4=(2.0D0*ck*delta_tt)/(2.0D0*(1.0D0-X)+cu)
! IF (curr_lk==cnt_lk_w) then 
! WRITE(6,*) 'C1 = ',C1
! WRITE(6,*) 'Q_sf_inflow = ',Q_sf_inflow

! WRITE(6,*) 'C2 = ',C2
! WRITE(6,*) 'Q_sf_inflow_km1 = ',Q_sf_inflow_km1

! WRITE(6,*) 'C3 = ',C3
! WRITE(6,*) 'Q_sf_outflow_km1',Q_sf_outflow_km1

! WRITE(6,*) 'C4 = ',C4
! WRITE(6,*) 'qq_overland',qq_overland

! END IF  

Q_sf_outflow=C1*Q_sf_inflow+C2*Q_sf_inflow_km1+C3*Q_sf_outflow_km1+C4*qq_overland

it=0
delta_Q_sf_outflow=2*eQ_sf_outflow
do while(delta_Q_sf_outflow > eQ_sf_outflow)
   it=it+1 
   Q_sf_outflow_prev=Q_sf_outflow
   Qc=1.0D0/4.0D0*(Q_sf_inflow_km1+Q_sf_outflow_km1+Q_sf_inflow+Q_sf_outflow_prev)
   if (Qc.lt.Qcph) Qc=Qcph
   ck=cc*Qc**(2.0D0/5.0D0*(1.0D0-d1sn))
   cu=ccu*ck

   D=Qc**(1.0D0-b1sn)/cX/ck
   if (D.lt.(1.0D0-cu)) D=1.0D0-cu
   X=0.5D0*(1.0D0-D)

   C1=(cu-2.0D0*X)/(2.0D0*(1.0D0-X)+cu)
   C2=(cu+2.0D0*X)/(2.0D0*(1.0D0-X)+cu)
   C3=(2.0D0*(1.0D0-X)-cu)/(2.0D0*(1.0D0-X)+cu)
   C4=(2.0D0*ck*delta_tt)/(2.0D0*(1.0D0-X)+cu)
   
   Q_sf_outflow=C1*Q_sf_inflow+C2*Q_sf_inflow_km1+C3*Q_sf_outflow_km1+C4*qq_overland
   delta_Q_sf_outflow=dabs(Q_sf_outflow-Q_sf_outflow_prev)
   if (it > max_it_mc) then
      write(6,*) 'max iteration reached in mc_sf at link = ',cnt_lk
      delta_Q_sf_outflow=eQ_sf_outflow/2
   end if
end do

end subroutine mc_sf
