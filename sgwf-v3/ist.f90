!-----------------------------------------------------------------------------
! IST
!
! La subroutine IST esegue il bilancio idrologico per la generica cella 
! elementare (i,j), nel generico periodo di interstorm 
! [(k_ii-1)*delta_t,k_fi*delta_t]. 
!
!-----------------------------------------------------------------------------
! 
subroutine ist(rl_min,LAI,Cc,rn,rm,psi_1,rK_1, &
   &          Z_low,Z_up,theta_r,rl_max,  &
   &          Storage_km1,theta_up_km1,theta_low_km1, &
   &          Storage,theta_up,theta_low, &
   &          e_ip,e_r,p,e_i,p_n,f_e,dfd, &
   &          evaporazione,subsurface_water,delta,gamma,r_a)

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: l, ll, N_n

real(real64), intent(IN) :: rl_min,LAI,Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r,rl_max
real(real64), intent(IN) :: Storage_km1,theta_up_km1,theta_low_km1
real(real64), intent(OUT) :: Storage, theta_up, theta_low
real(real64), intent(IN) :: e_r,p
real(real64), intent(INOUT) :: e_ip
real(real64), intent(OUT) :: e_i,p_n,f_e,dfd
real(real64), intent(OUT) :: evaporazione,subsurface_water
real(real64), intent(IN) :: delta,gamma,r_a

real(real64) :: pi=3.141592654D0

real(real64) :: mi,ni,epsilon_c
real(real64) :: d
real(real64) :: c,epsilon_s
real(real64) :: s_0,theta_ci,s_i

real(real64) :: delta_s,s,sum_f
real(real64) :: Fi_e,Se,AA,B,gdf,qdf,qde
real(real64) :: rcqdkkmu,rcqdkk,sum_fe,sum_g,rskkmu
real(real64) :: eik,pnk,zup,rcupkkmu,feupk,gupk,qdupk
real(real64) :: zlow,rclowkkmu,felowk,glowk,qdlowk
real(real64) :: rskk,eikk,pnkk
real(real64) :: dfdkkmu,erkkmu,feckkmu,fekkmu,gkkmu
real(real64) :: feupkkmu,gupkkmu,felowkkmu,glowkkmu
real(real64) :: qdkkmu,rcupkk,rclowkk
real(real64) :: dfdkk,erkk,feckk,fekk,gkk
real(real64) :: feupkk,gupkk,felowkk,glowkk,qdkk
real(real64) :: dfdk,fek,gk
real(real64) :: Rvk

real(real64) :: alpha  


! parametri della copertura vegetale

Storage=0.0D0
theta_up=0.0D0
theta_low=0.0D0
e_i=0.0D0
p_n=0.0D0
f_e=0.0D0
dfd=0.0D0
evaporazione=0.0D0
subsurface_water=0.0D0


!IF (cnt_nd==2) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'INIZIO IST '
! WRITE(6,*) 'Storage_km1 =',Storage_km1
! WRITE(6,*) 'theta_up_km1 =',theta_up_km1
! WRITE(6,*) 'theta_low_km1 =',theta_low_km1
! WRITE(6,*) 'Storage =',Storage
! WRITE(6,*) 'theta_up =',theta_up
! WRITE(6,*) 'theta_low =',theta_low
! WRITE(6,*) 'e_i =',e_i
! WRITE(6,*) 'e_ip =',e_ip
! WRITE(6,*) 'p_n =',p_n
! WRITE(6,*) 'f_e =',f_e
! WRITE(6,*) 'dfd',dfd
! WRITE(6,*) 'evaporazione =',evaporazione
! WRITE(6,*) 'subsurface_water =',subsurface_water
!END IF

mi=1.0D0/7.0D0 ! parametro per il calcolo di e_i
ni=3.0D0 ! parametro per il calcolo di p_n
epsilon_c=0.10D0

! parametri del suolo

 c=(2.0+3.0*rm)/rm
d=c-(1.0/rm)-1.0D0
epsilon_s=0.10D0

! parametri strutturali

! nr_ist=36*6
delta_tt=delta_t/nr_ist

! WRITE(6,*) ' '
! WRITE(6,*) 'delta_tt = ',delta_tt

! calcolo della desorptivita' del suolo Se

s_0=0.0D0

! IF (cnt_nd==2) THEN
! WRITE(6,*) ''
! WRITE(6,*) 'theta_up_km1,Z_up,theta_low_km1,Z_low',theta_up_km1,Z_up,theta_low_km1,Z_low
! END IF

theta_ci=(theta_up_km1*Z_up+theta_low_km1*Z_low)/(Z_up+Z_low)
!       WRITE(6,*)'l=',k_ii-1,' theta_low=',theta_low(k_ii-1)
! theta_ci=max(theta_ci,theta_r) ! Aggiunta d aGM 19/02/2025 per evitare erorri di precisione che portavano a s_i negativo
s_i=(theta_ci-theta_r)/(rn-theta_r)
!       WRITE(6,*)'l=',k_ii,' s_i=',s_i

! IF (cnt_nd==2)  WRITE(6,*) 's_i,theta_ci',s_i,theta_ci

! calcolo di Fi_e(d,s_0) (metodo dei trapezi)

N_n=20
delta_s=(s_i-s_0)/N_n

! IF (cnt_nd==2) THEN
! WRITE(6,*) ' '
! WRITE(6,*) 'delta_s',delta_s
! WRITE(6,*) 's_0',s_0
! WRITE(6,*) 'd',d
! WRITE(6,*) 's_i',s_i
! END IF

! sum_f=0.5*(s_0**d*(s_i-s_0)**0.85)
sum_f=0.0  ! prova 

! IF (cnt_nd==2)  WRITE(6,*) '1 sum_f=',sum_f
do l=1,N_n-1
   s=s_0+l*delta_s
! IF (cnt_nd==2) THEN
! WRITE(6,*) ' '
! WRITE(6,*) 'sum_f=',sum_f
! WRITE(6,*) 'delta_s',delta_s
! WRITE(6,*) 's',s
! WRITE(6,*) 'd',d
! WRITE(6,*) 's_i',s_i
! WRITE(6,*) '(s**d)',(s**d)
! WRITE(6,*) '(s_i-s)',(s_i-s)
! WRITE(6,*) '(s_i-s)**0.85',(s_i-s)**0.85
! END IF
   ! sum_f=sum_f+(s**d)*((s_i-s)**0.85)
   sum_f=sum_f+(s**d)*((s_i-s)**0.85D0)
   !IF (cnt_nd==2)  WRITE(6,*) 'sum_f=',sum_f
end do
sum_f=sum_f+0.5*(s_i**d*(s_i-s_i)**0.85D0)
! IF (cnt_nd==2)  WRITE(6,*) '3 sum_f=',sum_f

! IF (cnt_nd==2) then 
! WRITE(6,*) 's_i,d,s_0,sum_f,delta_s',s_i,d,s_0,sum_f,delta_s
! WRITE(6,*) 's_i**d',s_i**d
! WRITE(6,*) '(s_i-s_0)**(-1.85)',(s_i-s_0)**(-1.85)
! END IF

Fi_e=1/s_i**d*1.85D0*(s_i-s_0)**(-1.85D0)*sum_f*delta_s

! IF (cnt_nd==2) then 
! WRITE(6,*) ''
! WRITE(6,*) 'Fi_e=',Fi_e
! WRITE(6,*) 's_i,s_0,d,rn,rK_1,psi_1,Fi_e,rm,pi',s_i,s_0,d,rn,rK_1,psi_1,Fi_e,rm,pi
! END IF

Se=2.0*(s_i-s_0)*s_i**(d/2.0D0)*(rn*rK_1*psi_1*Fi_e/(rm*pi))**0.5D0
!       WRITE(6,*)'l=',l,' Se=',Se

! parametri per il calcolo della resistenza superficiale

AA=rl_max/LAI
B=-log(rl_max/rl_min)

! drainage at the (moving) drying front

! IF (cnt_nd==2) then 
! WRITE(6,*) ''
! WRITE(6,*) 'rK_1 s_i c',rK_1,s_i,c
! END IF 

gdf=rK_1*s_i**c
!       WRITE(6,*)'gdf=' ,gdf
! supersva       gdf=0.0D0

! parametri per il calcolo del flusso diffusivo tra strato superiore e
! inferiore

! supersva       qdf=-rK_1*2.0*psi_1/rm/(Z_up+Z_low)
qdf=0.0D0 ! per disabilitare il flusso diffusivo tra gli strati
qde=(1+2*rm)/rm
rcqdkkmu=s_i
rcqdkk=s_i

! inizializzazione di sum_fe e sum_g per la TCA

sum_fe=1.0D-08*delta_tt
sum_g=1.0D-08*delta_tt

! calcolo dei flussi ed aggiornamento dei contenuti idrici

! variabili della copertura vegetale

if (Cc.gt.0.0D0) then
   rskkmu=Storage_km1/Cc
   eik=0.0D0
   pnk=0.0D0
end if

! variabili dello strato superiore del suolo

zup=Z_up*(rn-theta_r)
rcupkkmu=(theta_up_km1-theta_r)/(rn-theta_r)
feupk=0.0D0
gupk=0.0D0
qdupk=0.0D0

! variabili dello strato inferiore del suolo

zlow=Z_low*(rn-theta_r)
rclowkkmu=(theta_low_km1-theta_r)/(rn-theta_r)
felowk=0.0D0
glowk=0.0D0
qdlowk=0.0D0

! variabili dell'intero profilo di essiccamento

fek=0.0D0
gk=0.0D0
dfdk=0.0D0

! bilancio a scala delta_tt

do ll=1,nr_ist

! copertura vegetale

!  WRITE(6,*)'ll=',ll
   if (Cc.gt.0.0D0) then
      rskk=rskkmu+1/Cc*(p-e_ip*rskkmu**mi-p*rskkmu**ni)*delta_tt
      if (rskk.lt.0.0D0) rskk=0.0D0
!            WRITE(6,*)'ll=',ll,' rskk=',rskk
      eikk=0.5*e_ip*(rskkmu**mi+rskk**mi)
      pnkk=0.5*p*(rskkmu**ni+rskk**ni)
      eik=eik+eikk*delta_tt
      pnk=pnk+pnkk*delta_tt
      rskkmu=rskk
   else
      eikk=0.0D0
      pnkk=p
   end if

! suolo
! IF (cnt_nd==2) then 
! WRITE(6,*) ''
! WRITE(6,*) 'psi_1',psi_1
! WRITE(6,*) 'rcupkkmu',rcupkkmu
! WRITE(6,*) 'rm',rm
! WRITE(6,*) 'Z_up,Z_low',Z_up,Z_low
! END IF

   dfdkkmu=max(psi_1*rcupkkmu**(-1.0/rm),Z_up+Z_low)
   
! IF (cnt_nd==2) then 
! WRITE(6,*) 'e_ip,eikk',e_ip,eikk
! WRITE(6,*) 'alpha',alpha(AA,B,delta,gamma,r_a,rcupkkmu)
! END IF

   erkkmu=(e_ip-eikk)*alpha(AA,B,delta,gamma,r_a,rcupkkmu)

! IF (cnt_nd==2) then 
! WRITE(6,*) 'erkkmu',erkkmu
! WRITE(6,*) 'Se,sum_fe,sum_g',Se,sum_fe,sum_g

! END IF

   feckkmu=Se**2.0D0/2.0D0/(sum_fe+sum_g)



   fekkmu=min(erkkmu,feckkmu)
   gkkmu=gdf
   sum_fe=sum_fe+fekkmu*delta_tt
   sum_g=sum_g+gkkmu*delta_tt

! IF (cnt_nd==2) then 
! WRITE(6,*) 'fekkmu',fekkmu
! WRITE(6,*) 'gkkmu',gkkmu
! WRITE(6,*) 'Z_up',Z_up
! WRITE(6,*) 'dfdkkmu',dfdkkmu
! END IF

   feupkkmu=fekkmu*Z_up/dfdkkmu
   gupkkmu=gkkmu*Z_up/dfdkkmu
   felowkkmu=fekkmu*Z_low/dfdkkmu
   glowkkmu=gkkmu*Z_low/dfdkkmu

   rcqdkkmu=(rcupkkmu*Z_up+rclowkkmu*Z_low)/(Z_up+Z_low)
   qdkkmu=qdf*(rcupkkmu-rclowkkmu)*rcqdkkmu**qde


! IF (cnt_nd==2) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'rcupkkmu =',rcupkkmu
! WRITE(6,*) 'zup =',zup
! WRITE(6,*) 'feupkkmu',feupkkmu
! WRITE(6,*) 'gupkkmu',gupkkmu
! WRITE(6,*) 'qdkkmu',qdkkmu
! WRITE(6,*) 'delta_tt',delta_tt

! END IF

   rcupkk=rcupkkmu+1/zup*(-feupkkmu-gupkkmu+qdkkmu)*delta_tt
   rclowkk=rclowkkmu+1/zlow*(-felowkkmu-glowkkmu-qdkkmu)*delta_tt

   dfdkk=max(psi_1*rcupkk**(-1.0D0/rm),Z_up+Z_low)
   erkk=(e_ip-eikk)*alpha(AA,B,delta,gamma,r_a,rcupkk)
   feckk=Se**2.0D0/2.0D0/(sum_fe+sum_g)
   fekk=min(erkk,feckk)             
   gkk=gdf

   feupkk=fekk*Z_up/dfdkk
   gupkk=gkk*Z_up/dfdkk
   felowkk=fekk*Z_low/dfdkk
   glowkk=gkk*Z_low/dfdkk

   rcqdkk=(rcupkk*Z_up+rclowkk*Z_low)/(Z_up+Z_low)
   qdkk=qdf*(rcupkk-rclowkk)*rcqdkk**qde

   dfdk=dfdk+0.5D0*(dfdkkmu+dfdkk)
   fek=fek+0.5D0*(fekkmu+fekk)*delta_tt
   gk=gk+0.5D0*(gkkmu+gkk)*delta_tt
   feupk=feupk+0.5D0*(feupkkmu+feupkk)*delta_tt
   gupk=gupk+0.5D0*(gupkkmu+gupkk)*delta_tt
   qdupk=qdupk+0.5D0*(qdkkmu+qdkk)*delta_tt
   felowk=felowk+0.5D0*(felowkkmu+felowkk)*delta_tt
   glowk=glowk+0.5D0*(glowkkmu+glowkk)*delta_tt
   qdlowk=qdlowk+0.5D0*(qdkkmu+qdkk)*delta_tt

   rcupkkmu=rcupkk
   rclowkkmu=rclowkk

end do

! bilancio a scala delta_t

! copertura vegetale

if (Cc.gt.0.0D0) then
   Storage=rskk*Cc
   e_i=eik/delta_t
   p_n=pnk/delta_t
!  WRITE(6,*)'Storage(',l-1,')=',Storage(l-1)
!  WRITE(6,*)'Storage(',l,')=',Storage(l)
   Rvk=(Storage-Storage_km1)-(p-e_i-p_n)*delta_t
!  WRITE(6,*)'Rvk/Cc=',Rvk/Cc
   if (dabs(Rvk/Cc).gt.epsilon_c) then
      write(6,*) 'ist A |Rvk/Cc| >',epsilon_c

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
!   WRITE(6,*)'e_i(',l,')=',e_i(l)
!   WRITE(6,*)'p(',l,')=',p(l)
!   WRITE(6,*)'p_n(',l,')=',p_n(l)
!   Rvkc=(Storage(l)-Storage(l-1))-(p(l)-e_i(l)-p_n(l))*delta_t
!   WRITE(6,*)'Rvkc/Cc=',Rvkc/Cc
else
   Storage=0.0D0
   e_i=0.0D0
   p_n=p
end if

! profilo insaturo

dfdk=dfdk/nr_ist
fek=fek/delta_t
gk=gk/delta_t

f_e=fek
dfd=dfdk

! IF (cnt_nd==2) then 
! WRITE(6,*) 'rcupkk = ',rcupkk
! WRITE(6,*) 'rn =',rn
! END IF


! strato superiore del suolo

theta_up=rcupkk*(rn-theta_r)+theta_r
feupk=feupk/delta_t
gupk=gupk/delta_t
         !  WRITE(6,*) 'feupk=',feupk
         !  WRITE(6,*) 'gupk=',gupk
         !  WRITE(6,*) 'theta_up',theta_up
qdupk=qdupk/delta_t
Rvk=(theta_up-theta_up_km1)*Z_up+(feupk+gupk-qdupk)*delta_t
if (dabs(Rvk/(rn-theta_r)).gt.epsilon_s) then
   write(6,*)'ist B |Rvk/(rn-theta_r)| >',epsilon_s

! WRITE(6,*) 'Rvk, rn, theta_r = ',Rvk,rn,theta_r
! WRITE(6,*) 'Rvk/(rn-theta_r = ', Rvk/(rn-theta_r)
! WRITE(6,*) 'p = ',p
! WRITE(6,*) 'e_i = ',e_i
! WRITE(6,*) 'p_n = ',p_n
! WRITE(6,*) 'delta_t = ',delta_t
! WRITE(6,*) 'Storage, Storage_km1 = ',Storage,Storage_km1

   stop
end if
feupk=feupk-Rvk/(2*delta_t)
gupk=gupk-Rvk/(2*delta_t)
!          WRITE(6,*) 'Rvk=',Rvk

! strato inferiore del suolo

theta_low=rclowkk*(rn-theta_r)+theta_r
felowk=felowk/delta_t
glowk=glowk/delta_t
qdlowk=qdlowk/delta_t
Rvk=(theta_low-theta_low_km1)*Z_low-(-felowk-glowk-qdlowk)*delta_t
if (dabs(Rvk/(rn-theta_r)).gt.epsilon_s) then
   write(6,*)'ist ! |Rvk/(rn-theta_r)| >',epsilon_s
   stop
end if
felowk=felowk-Rvk/delta_t
glowk=glowk-Rvk/delta_t

evaporazione=e_i+f_e
! if (ISNAN(theta_up)) theta_up=0.0  ! Aggiunta da GM 19/02/2025 per evitare NAN
! if (ISNAN(theta_low)) theta_low=0.0  ! Aggiunta da GM 19/02/2025 per evitare NAN
! if (ISNAN(evaporazione)) evaporazione=0.0  ! Aggiunta da GM 19/02/2025 per evitare NAN
! if (ISNAN(f_e)) f_e=0.0  ! Aggiunta da GM 19/02/2025 per evitare NAN
subsurface_water=max(gupk+glowk,0.0D0)

! IF (cnt_nd==2) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'FINE IST '
! WRITE(6,*) 'Storage =',Storage
! WRITE(6,*) 'theta_up =',theta_up
! WRITE(6,*) 'theta_low =',theta_low
! WRITE(6,*) 'e_i =',e_i
! WRITE(6,*) 'p_n =',p_n
! WRITE(6,*) 'f_e =',f_e
! WRITE(6,*) 'dfd',dfd
! WRITE(6,*) 'evaporazione =',evaporazione
! WRITE(6,*) 'subsurface_water =',subsurface_water
! END IF

end subroutine ist   


!-----------------------------------------------------------------------------
! Function alpha

function alpha(AA,B,delta_l,gamma_l,r_a_l,rsmc)

use iso_fortran_env
use sgwf_mod

real(real64) :: alpha     
real(real64) AA,B
real(real64) delta_l,gamma_l,r_a_l,rsmc
!       WRITE(6,*) 'A=',AA
!       WRITE(6,*) 'B=',B
!       WRITE(6,*) 'delta_l=',delta_l
!       WRITE(6,*) 'gamma_l=',gamma_l
!       WRITE(6,*) 'r_a_l=',r_a_l
!       WRITE(6,*) 'rsmc=',rsmc
alpha=(delta_l+gamma_l)/(delta_l+gamma_l*(1+AA*exp(B*rsmc)/r_a_l))
!       WRITE(6,*)'alpha=',alpha
end function

!-----------------------------------------------------------------------------
