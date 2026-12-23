!-----------------------------------------------------------------------------
! ST
!
! La subroutine ST esegue il bilancio idrologico per la generica cella 
! elementare (i,j), nel generico periodo di storm 
! [(k_is-1)*delta_t,k_fs*delta_t].
!
!-----------------------------------------------------------------------------
 
subroutine st(Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r, &
   & Storage_km1,theta_up_km1,theta_low_km1, &
   & Storage,theta_up,theta_low,  &
   & e_ip,p,e_i,p_n,f_i, &
   & evaporazione,surface_water,subsurface_water)

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: l, ll, N_n

real(real64), intent(IN) :: Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r
real(real64), intent(IN) :: Storage_km1,theta_up_km1,theta_low_km1
real(real64), intent(OUT) :: Storage,theta_up,theta_low
real(real64), intent(IN) :: e_ip,p
real(real64), intent(OUT) :: e_i,p_n,f_i
real(real64), intent(OUT) :: evaporazione,surface_water,subsurface_water

real(real64) :: pi=3.141592654D0

real(real64) :: Ai,Si,Fi_i,s,sum_f,delta_s,fik,gk
real(real64) :: zlow, pnk
real(real64) :: mi,ni,epsilon_c
real(real64) :: c,d,epsilon_s
real(real64) :: s_0,theta_ci,s_i
real(real64) :: zup,eik,rskkmu,sum_fi,rcupkkmu
real(real64) :: rskk, pnkk, eikk, fickkmu, fikkmu, gkkmu, rcupkk, gkk, rkkmu
real(real64) :: rclowkk, rkk, Rvk, rk, rclowkkmu

! parametri della copertura vegetale

Storage=0.0D0
theta_up=0.0D0
theta_low=0.0D0
e_i=0.0D0
p_n=0.0D0
f_i=0.0D0
evaporazione=0.0D0
surface_water=0.0D0
subsurface_water=0.0D0


mi=1.0D0/7.0D0 ! parametro per il calcolo di e_i
ni=3.0D0 ! parametro per il calcolo di p_n
epsilon_c=0.10D0 ! necessario per p/c > 0.30

! parametri del suolo

 c=(2.0D0+3.0D0*rm)/rm
!       WRITE(6,*)'c=',c
d=c-(1.0D0/rm)-1.0D0
epsilon_s=0.10D0

! parametri strutturali

! nr_st=36*6
delta_tt=delta_t/nr_st
!       WRITE(6,*)'delta_tt=',delta_tt

! lettura delle variabili di input dal file 'sva_b'

! calcolo della sorptivita' del suolo Si

s_0=1.0D0
!       WRITE(6,*)'theta_up(',k_is-1,')=',theta_up(k_is-1)
!       WRITE(6,*)'theta_low(',k_is-1,')=',theta_low(k_is-1)
!       WRITE(6,*)'rn=',rn
theta_ci=(theta_up_km1*Z_up+theta_low_km1*Z_low)/(Z_up+Z_low)
s_i=(theta_ci-theta_r)/(rn-theta_r)
!       WRITE(6,*)'k_is=',k_is,' s_i=',s_i

! calcolo di Fi_i(d,s_0) (metodo dei trapezi)

N_n=20
delta_s=(s_0-s_i)/N_n
sum_f=0.5D0*(s_i**d*(s_i-s_i)**(2.0D0/3.0D0))
do l=1,N_n-1
   s=s_i+l*delta_s
   sum_f=sum_f+s**d*(s-s_i)**(2.0D0/3.0D0)
end do
sum_f=sum_f+0.5D0*(s_0**d*(s_0-s_i)**(2.0D0/3.0D0))
!       WRITE(6,*)'sum_f=',sum_f

Fi_i=(s_0-s_i)**(-5.0D0/3.0D0)*sum_f*delta_s
!       WRITE(6,*)'Fi_i=',Fi_i

Si=2.0D0*(s_0-s_i)*(5.0D0*rn*rK_1*psi_1*Fi_i/(3.0D0*rm*pi))**0.5D0
Si=(Si**2.0D0+2.0D0*rn*rK_1*psi_1*(1-s_i))**0.5D0
!       WRITE(6,*)'Si=',Si
!       PAUSE

! calcolo del termine gravitazionale Ai

Ai=rK_1

! inizializzazione di sum_fi per la TCA

sum_fi=1.0D-06*delta_tt
!       WRITE(6,*)'sum_fi=',sum_fi

! calcolo dei flussi ed aggiornamento dei contenuti idrici


! variabili della copertura vegetale

if (Cc.gt.0.0D0) then
   rskkmu=Storage_km1/Cc
   eik=0.0D0
   pnk=0.0D0
end if

! variabili dello strato superiore del suolo

zup=Z_up*(rn-theta_r)
!          WRITE(6,*)'Z_up=',Z_up
!          WRITE(6,*)'rn=',rn
!          WRITE(6,*)'theta_r=',theta_r
!          WRITE(6,*)'zup=',zup
rcupkkmu=(theta_up_km1-theta_r)/(rn-theta_r)
fik=0.0D0
gk=0.0D0

! variabili dello strato inferiore del suolo

zlow=Z_low*(rn-theta_r)
rclowkkmu=(theta_low_km1-theta_r)/(rn-theta_r)
rk=0.0D0

! bilancio a scala delta_tt

do ll=1,nr_st

! copertura vegetale

!             WRITE(6,*)'ll=',ll
   if (Cc.gt.0.0D0) then
      rskk=rskkmu+1/Cc*(p-e_ip*rskkmu**mi-p*rskkmu**ni)*delta_tt
      if (rskk.lt.0.0D0) rskk=0.0D0
      if (rskk.gt.1.0D0) rskk=0.5*(rskkmu+1.0D0)
!       WRITE(6,*)'ll=',ll,' rskk=',rskk
      pnkk=0.5*p*(rskkmu**ni+rskk**ni)
      eikk=0.5*e_ip*(rskkmu**mi+rskk**mi)
      pnk=pnk+pnkk*delta_tt
      eik=eik+eikk*delta_tt
      rskkmu=rskk
   else
      pnkk=p
   end if

! strato superiore del suolo

! TCA

   if (Ai.gt.0.0D0) then
!                WRITE(6,*)'Ai=',Ai
!                WRITE(6,*)'sum_fi=',sum_fi
       fickkmu=Ai*(1+(-1+(1+4.0*Ai*sum_fi/Si**2.0D0)**0.5D0)**(-1.0D0))
!                WRITE(6,*)'fickkmu=',fickkmu
   else
       fickkmu=Si**2.0D0/(2.0D0*sum_fi)
   end if
   fikkmu=min(fickkmu,pnkk)
!         WRITE(6,*)'fickkmu=',fickkmu
   sum_fi=sum_fi+fikkmu*delta_tt
!supersva             gkkmu=max(fikkmu,rK_1)*rcupkkmu**c
   gkkmu=fikkmu*rcupkkmu**c
   rcupkk=rcupkkmu+1/zup*(fikkmu-gkkmu)*delta_tt
   rcupkk=max(rcupkk,0.0D0)
!supersva             gkk=0.5*max(fikkmu,rK_1)*(rcupkkmu**c+rcupkk**c)
   gkk=0.5*fikkmu*(rcupkkmu**c+rcupkk**c)
   fik=fik+fikkmu*delta_tt
   gk=gk+gkk*delta_tt
   rcupkkmu=rcupkk

! strato inferiore del suolo

! supersva             rkkmu=max(gkk,rK_1)*rclowkkmu**c
   rkkmu=gkk*rclowkkmu**c
   rclowkk=rclowkkmu+1/zlow*(gkk-rkkmu)*delta_tt
   rclowkk=max(rclowkk,0.0D0)
! supersva             rkk=0.5*max(gkk,rK_1)*(rclowkkmu**c+rclowkk**c)
   rkk=0.5D0*gkk*(rclowkkmu**c+rclowkk**c)
   rk=rk+rkk*delta_tt
   rclowkkmu=rclowkk

end do    ! do ll=1,nr_st

! bilancio a scala delta_t

! copertura vegetale

if (Cc.gt.0.0D0) then
   Storage=rskk*Cc
   e_i=eik/delta_t
   p_n=pnk/delta_t
   Rvk=(Storage-Storage_km1)-(p-e_i-p_n)*delta_t
   if (dabs(Rvk/Cc).gt.epsilon_c) then
       write(6,*) 'st A |Rvk/Cc| >',epsilon_c

! WRITE(6,*) 'Rvk, Cc = ',Rvk,Cc
! WRITE(6,*) 'Rvk/Cc = ',Rvk/Cc
! WRITE(6,*) 'p = ',p
! WRITE(6,*) 'e_i = ',e_i
! WRITE(6,*) 'p_n = ',p_n
! WRITE(6,*) 'delta_t = ',delta_t
! WRITE(6,*) 'Storage, Storage_km1 = ',Storage,Storage_km1

       stop
   end if
   e_i=max(e_i-0.5*Rvk/delta_t,0.0D0)
   p_n=max(p_n-0.5*Rvk/delta_t,0.0D0)
!             WRITE(6,*)'e_i(',l,')=',e_i(l)
!             WRITE(6,*)'p(',l,')=',p(l)
!             WRITE(6,*)'p_n(',l,')=',p_n(l)
!             Rvkc=(Storage(l)-Storage(l-1))-(p(l)-e_i(l)-p_n(l))*delta_t
!             WRITE(6,*)'Rvkc/Cc=',Rvkc/Cc
else
   Storage=0.0D0
   e_i=0.0D0
   p_n=p
end if

! strato superiore del suolo

!          WRITE(6,*)'theta_up(',l-1,')=',theta_up(l-1)
!          WRITE(6,*)'theta_up(',l,')=',theta_up(l)
!          WRITE(6,*)'fik=',fik
!          WRITE(6,*)'gk=',gk
theta_up=rcupkk*(rn-theta_r)+theta_r
fik=fik/delta_t
gk=gk/delta_t
Rvk=(theta_up-theta_up_km1)*Z_up-(fik-gk)*delta_t
if (dabs(Rvk/(rn-theta_r)).gt.epsilon_s) then
   write(6,*)'st B |Rvk/(rn-theta_r)| >',epsilon_s

! WRITE(6,*) 'p = ',p

   stop
end if
gk=gk-Rvk/delta_t
!          Rvkc=(theta_up(l)-theta_up(l-1))*Z_up-(fik-gk)*delta_t
f_i=fik

! strato inferiore del suolo

theta_low=rclowkk*(rn-theta_r)+theta_r
rk=rk/delta_t
Rvk=(theta_low-theta_low_km1)*Z_low-(gk-rk)*delta_t
if (dabs(Rvk/(rn-theta_r)).gt.epsilon_s) then
   write(6,*)'st ! |Rvk/(rn-theta_r)| >',epsilon_s
   stop
end if
rk=rk-Rvk/delta_t
!          Rvkc=(theta_low(l)-theta_low(l-1))*Z_low-(gk-rk)*delta_t

evaporazione=e_i
surface_water=p_n-f_i
surface_water=max(surface_water,0.0D0) ! non dovrebbe servire
subsurface_water=max(rk,0.0D0)       


! IF (cnt_nd==2) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'IST '
! WRITE(6,*) 'Storage =',Storage
! WRITE(6,*) 'theta_up =',theta_up
! WRITE(6,*) 'theta_low =',theta_low
! WRITE(6,*) 'e_i =',e_i
! WRITE(6,*) 'p_n =',p_n
! WRITE(6,*) 'f_i =',f_i
! WRITE(6,*) 'evaporazione =',evaporazione
! WRITE(6,*) 'surface_water =',surface_water
! WRITE(6,*) 'subsurface_water =',subsurface_water
! END IF

end subroutine st
