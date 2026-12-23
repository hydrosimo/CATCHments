!-----------------------------------------------------------------------------
!
! RG
!
! The program RG (Runoff Generation), calculates vertical fluxes of
! soil vegetation atmosphere model
!
!-----------------------------------------------------------------------------

program RG

use iso_fortran_env
use sgwf_mod

implicit none

interface
  subroutine load_input
  use iso_fortran_env
  use sgwf_mod
  implicit none
  end subroutine
end interface

interface
  subroutine load_data
  use iso_fortran_env
  use sgwf_mod
  implicit none
  end subroutine
end interface

interface
  subroutine ep(h, LAI, p_a, T_z1, T_z2, u_z2, rh_z2, Qn, e_ip, delta, gamma, r_a)
  use iso_fortran_env
  use sgwf_mod
  implicit none
  real(real64), intent(IN) :: h,LAI
  real(real64), intent(IN) :: p_a,T_z1,T_z2
  real(real64), intent(INOUT) :: u_z2,rh_z2
  real(real64), intent(INOUT) :: Qn  
  real(real64), intent(OUT) :: e_ip,delta,gamma,r_a
  end subroutine
end interface

interface
  subroutine ist(rl_min,LAI,Cc,rn,rm,psi_1,rK_1, &
     &          Z_low,Z_up,theta_r,rl_max,  &
     &          Storage_km1,theta_up_km1,theta_low_km1, &
     &          Storage,theta_up,theta_low, &
     &          e_ip,e_r,p,e_i,p_n,f_e,dfd, &
     &          evaporazione,subsurface_water,delta,gamma,r_a)
  use iso_fortran_env
  use sgwf_mod
  implicit none
  real(real64), intent(IN) :: rl_min,LAI,Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r,rl_max
  real(real64), intent(IN) :: Storage_km1,theta_up_km1,theta_low_km1
  real(real64), intent(OUT) :: Storage, theta_up, theta_low     
  real(real64), intent(IN) :: e_r,p
  real(real64), intent(INOUT) :: e_ip
  real(real64), intent(OUT) :: e_i,p_n,f_e,dfd
  real(real64), intent(OUT) :: evaporazione,subsurface_water
  real(real64), intent(IN) :: delta,gamma,r_a
  end subroutine
end interface

interface
  subroutine st(Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r, &
     & Storage_km1,theta_up_km1,theta_low_km1, &
     & Storage,theta_up,theta_low,  &
     & e_ip,p,e_i,p_n,f_i, &
     & evaporazione,surface_water,subsurface_water) 
    use iso_fortran_env
    use sgwf_mod
    implicit none
  real(real64), intent(IN) :: Cc,rn,rm,psi_1,rK_1,Z_low,Z_up,theta_r
  real(real64), intent(IN) :: Storage_km1,theta_up_km1,theta_low_km1
  real(real64), intent(OUT) :: Storage,theta_up,theta_low
  real(real64), intent(IN) :: e_ip,p
  real(real64), intent(OUT) :: e_i,p_n,f_i
  real(real64), intent(OUT) :: evaporazione,surface_water,subsurface_water
  end subroutine
end interface

interface
  subroutine save_runoff
  use sgwf_mod
  implicit none
  end subroutine
end interface

real(real64) :: rk_Storage, rk_theta_up, rk_theta_low
real(real64) :: Cc, theta_r, rn
real(real64) :: p_curr, p_a_curr, T_z1_curr, T_z2_curr, u_z2_curr, rh_z2_curr, Qn_curr
real(real64) :: h_curr, rl_min_curr, LAI_curr, Cc_curr, rn_curr, rm_curr, psi_1_curr
real(real64) :: rK_1_curr, Z_low_curr, Z_up_curr, theta_r_curr, rl_max_curr


call cpu_time(start_time_tot)
call date_and_time(values = dt_start_tot)

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mRunoff generation...'//achar(27)//'[0m'
call load_input()
call load_gmu()
call load_met()
call load_par()



write(6,*) ' '
write(6,'(a)') ''//achar(27)//'[38;2;123;160;93mPotential evaporation, interstorm and storm analysis...'//achar(27)//'[0m'

cnt_perc=10
step=10

write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mnodes analysis...'//achar(27)//'[0m'

do cnt_nd=1,n_node
! WRITE(6,*), '' 
! WRITE(6,*), '-------------------------------' 
! WRITE(6,*), 'cnt_nd, n_node', cnt_nd, n_node 
! WRITE(6, *), 'node(cnt_nd)%h, rg.f90 = ', node(cnt_nd)%h
  ! Initial condition  (csvabi le variabili a secondo membro sono caricate leggendo il file input.dat)
  ! si prende (1) perché sia che sia constante nel tempo, sia che vari, per definire la condizione iniziale
  ! va sempre bene
   
   !  Commentato GM 06/06/2025 sostituiti dalle righe omologhe sotto
   ! rk_Storage=node(cnt_nd)%rk_Storage(1)
   ! Cc=node(cnt_nd)%Cc(1)
   ! theta_r=node(cnt_nd)%theta_r(1)
   ! rk_theta_up=node(cnt_nd)%rk_theta_up(1)
   ! rk_theta_low=node(cnt_nd)%rk_theta_low(1)
   ! rn=node(cnt_nd)%rn(1)

   rk_Storage=node_rk_Storage(cnt_nd,1)
   Cc=node_Cc(cnt_nd,1)
   theta_r=node_theta_r(cnt_nd,1)
   rk_theta_up=node_rk_theta_up(cnt_nd,1)
   rk_theta_low=node_rk_theta_low(cnt_nd,1)
   rn=node_rn(cnt_nd,1)
   node(cnt_nd)%Storage(k_isim-1)=rk_Storage*Cc
   node(cnt_nd)%theta_up(k_isim-1)=theta_r+rk_theta_up*(rn-theta_r)
   node(cnt_nd)%theta_low(k_isim-1)=theta_r+rk_theta_low*(rn-theta_r)


! IF (cnt_nd==2) then 
!    WRITE(6,*) '' 
!    WRITE(6,*) 'k_isim',k_isim
!    WRITE(6,*) 'theta_r',theta_r
!    WRITE(6,*) 'rk_theta_up',rk_theta_up
!    WRITE(6,*) 'rn',rn
!    WRITE(6,*) 'node(cnt_nd)%Storage(k_isim-1)',node(cnt_nd)%Storage(k_isim-1)
!    WRITE(6,*) 'node(cnt_nd)%theta_up(k_isim-1)',node(cnt_nd)%theta_up(k_isim-1)
!    WRITE(6,*) 'node(cnt_nd)%theta_low(k_isim-1)',node(cnt_nd)%theta_low(k_isim-1)
! END IF


  do k=k_isim,k_fsim
      ! WRITE(6,*), '' 
      ! WRITE(6,*), 'k', k 
      ! WRITE(6,*), 'ep ------------------------' 

! Chiamata originale      
    !   call ep(node(cnt_nd)%h, node(cnt_nd)%LAI, node(cnt_nd)%p_a(k), &
    ! &      node(cnt_nd)%T_z1(k), node(cnt_nd)%T_z2(k), node(cnt_nd)%u_z2(k), &
    ! &      node(cnt_nd)%rh_z2(k), node(cnt_nd)%Qn(k), node(cnt_nd)%e_ip(k), &    
    ! &      node(cnt_nd)%delta(k), node(cnt_nd)%gamma(k), node(cnt_nd)%r_a(k))  


      p_a_curr=node_p_a(cnt_nd,k)
      T_z1_curr=node_T_z1(cnt_nd,k)
      T_z2_curr=node_T_z2(cnt_nd,k)
      u_z2_curr=node_u_z2(cnt_nd,k)
      rh_z2_curr=node_rh_z2(cnt_nd,k)
      Qn_curr=node_Qn(cnt_nd,k)

      h_curr=node_h(cnt_nd,k)
      rl_min_curr=node_rl_min(cnt_nd,k)
      LAI_curr=node_LAI(cnt_nd,k)
      Cc_curr=node_Cc(cnt_nd,k)
      rn_curr=node_rn(cnt_nd,k)
      rm_curr=node_rm(cnt_nd,k)
      psi_1_curr=node_psi_1(cnt_nd,k)
      rK_1_curr=node_rK_1(cnt_nd,k)
      Z_low_curr=node_Z_low(cnt_nd,k)
      Z_up_curr=node_Z_up(cnt_nd,k)
      theta_r_curr=node_theta_r(cnt_nd,k)
      rl_max_curr=node_rl_max(cnt_nd,k)

! Chiamata sostitutiva GM 06/06/2025 per cui servono le linee sopra
      call ep(h_curr, LAI_curr, p_a_curr, T_z1_curr, T_z2_curr, u_z2_curr, &
        &   rh_z2_curr, Qn_curr, node(cnt_nd)%e_ip(k), &    
        &   node(cnt_nd)%delta(k), node(cnt_nd)%gamma(k), node(cnt_nd)%r_a(k))  


    !  call ep(node(cnt_nd)%h, node(cnt_nd)%LAI, node(cnt_nd)%p_a(k), node(cnt_nd)%T_z1(k), node(cnt_nd)%T_z2(k), node(cnt_nd)%u_z2(k), node(cnt_nd)%e_z2(k), node(cnt_nd)%Qn(k), node(cnt_nd)%e_ip(k), node(cnt_nd)%delta(k), node(cnt_nd)%gamma(k), node(cnt_nd)%r_a(k))  


      
      p_curr=node_p(cnt_nd,k)
      !if (dabs(node(cnt_nd)%p(k)-0.0D0)>1.0D-12) then
      if (dabs(p_curr-0.0D0)>1.0D-12) then
      ! storm period 

         call st(Cc_curr, rn_curr, rm_curr, psi_1_curr, rK_1_curr, Z_low_curr, &
            &  Z_up_curr, theta_r_curr, &
            &  node(cnt_nd)%Storage(k-1), node(cnt_nd)%theta_up(k-1),  &
            &  node(cnt_nd)%theta_low(k-1),  &
            &  node(cnt_nd)%Storage(k), node(cnt_nd)%theta_up(k), node(cnt_nd)%theta_low(k), &
            &  node(cnt_nd)%e_ip(k), node(cnt_nd)%p(k), node(cnt_nd)%e_i(k), &
            &  node(cnt_nd)%p_n(k), node(cnt_nd)%f_i(k), node(cnt_nd)%evaporazione(k), &
            &  node(cnt_nd)%surface_water(k), node(cnt_nd)%subsurface_water(k))
      else ! node(cnt_nd)%p(k) == 0.0D0
      ! interstorm period
 
         call ist(rl_min_curr, LAI_curr, Cc_curr, rn_curr, rm_curr, psi_1_curr, &
            &  rK_1_curr, Z_low_curr, Z_up_curr, theta_r_curr, rl_max_curr, &
            &  node(cnt_nd)%Storage(k-1), node(cnt_nd)%theta_up(k-1), &
            &  node(cnt_nd)%theta_low(k-1), &
            &  node(cnt_nd)%Storage(k), node(cnt_nd)%theta_up(k), node(cnt_nd)%theta_low(k), &
            &  node(cnt_nd)%e_ip(k), node(cnt_nd)%e_r(k), node(cnt_nd)%p(k), &
            &  node(cnt_nd)%e_i(k), node(cnt_nd)%p_n(k), node(cnt_nd)%f_e(k), &
            &  node(cnt_nd)%dfd(k), node(cnt_nd)%evaporazione(k), &
            &  node(cnt_nd)%subsurface_water(k), node(cnt_nd)%delta(k), &
            &  node(cnt_nd)%gamma(k), node(cnt_nd)%r_a(k))
      end if
   end do

   perc=real(cnt_nd)/real(n_node)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

cnt_perc=10
step=10

write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mlinks analysis...'//achar(27)//'[0m'

do cnt_lk=1,n_link

  ! Initial condition  (csvabi le variabili a secondo membro sono caricate leggendo il file input.dat)
  ! si prende (1) perché sia che sia constante nel tempo, sia che vari, per definire la condizione iniziale
  ! va sempre bene
  
  !  Commentato GM 06/06/2025 sostituiti dalle righe omologhe sotto
  !  rk_Storage=link(cnt_lk)%rk_Storage(1)
  !  Cc=link(cnt_lk)%Cc(1)
  !  theta_r=link(cnt_lk)%theta_r(1)
  !  rk_theta_up=link(cnt_lk)%rk_theta_up(1)
  !  rk_theta_low=link(cnt_lk)%rk_theta_low(1)
  !  rn=link(cnt_lk)%rn(1)

   rk_Storage=link_rk_Storage(cnt_lk,1)
   Cc=link_Cc(cnt_lk,1)
   theta_r=link_theta_r(cnt_lk,1)
   rk_theta_up=link_rk_theta_up(cnt_lk,1)
   rk_theta_low=link_rk_theta_low(cnt_lk,1)
   rn=link_rn(cnt_lk,1)
   link(cnt_lk)%Storage(k_isim-1)=rk_Storage*Cc
   link(cnt_lk)%theta_up(k_isim-1)=theta_r+rk_theta_up*(rn-theta_r)
   link(cnt_lk)%theta_low(k_isim-1)=theta_r+rk_theta_low*(rn-theta_r)

   do k=k_isim,k_fsim

      p_a_curr=link_p_a(cnt_lk,k)
      T_z1_curr=link_T_z1(cnt_lk,k)
      T_z2_curr=link_T_z2(cnt_lk,k)
      u_z2_curr=link_u_z2(cnt_lk,k)
      rh_z2_curr=link_rh_z2(cnt_lk,k)
      Qn_curr=link_Qn(cnt_lk,k)

      h_curr=link_h(cnt_lk,k)
      rl_min_curr=link_rl_min(cnt_lk,k)
      LAI_curr=link_LAI(cnt_lk,k)
      Cc_curr=link_Cc(cnt_lk,k)
      rn_curr=link_rn(cnt_lk,k)
      rm_curr=link_rm(cnt_lk,k)
      psi_1_curr=link_psi_1(cnt_lk,k)
      rK_1_curr=link_rK_1(cnt_lk,k)
      Z_low_curr=link_Z_low(cnt_lk,k)
      Z_up_curr=link_Z_up(cnt_lk,k)
      theta_r_curr=link_theta_r(cnt_lk,k)
      rl_max_curr=link_rl_max(cnt_lk,k)


      call ep(h_curr, LAI_curr, p_a_curr, T_z1_curr, T_z2_curr, u_z2_curr, &
        &   rh_z2_curr, Qn_curr, link(cnt_lk)%e_ip(k), & 
        &   link(cnt_lk)%delta(k), link(cnt_lk)%gamma(k), link(cnt_lk)%r_a(k)) 
      !if (link(cnt_lk)%p(k) > 0.0D0) then
      if (dabs(link(cnt_lk)%p(k)-0.0D0)>1.0D-12) then
      ! storm period
         call st(Cc_curr, rn_curr, rm_curr, psi_1_curr, rK_1_curr, Z_low_curr, &
            &   Z_up_curr, theta_r_curr, &
            &   link(cnt_lk)%Storage(k-1), link(cnt_lk)%theta_up(k-1), &
            &   link(cnt_lk)%theta_low(k-1), &
            &   link(cnt_lk)%Storage(k), link(cnt_lk)%theta_up(k), link(cnt_lk)%theta_low(k), &
            &   link(cnt_lk)%e_ip(k), link(cnt_lk)%p(k), link(cnt_lk)%e_i(k), &
            &   link(cnt_lk)%p_n(k), link(cnt_lk)%f_i(k), link(cnt_lk)%evaporazione(k), &
            &   link(cnt_lk)%surface_water(k), link(cnt_lk)%subsurface_water(k))
      else ! link(cnt_lk)%p(k) == 0.0D0
      ! interstorm period
         call ist(rl_min_curr, LAI_curr, Cc_curr, rn_curr, rm_curr, psi_1_curr, &
               &  rK_1_curr, Z_low_curr, Z_up_curr, theta_r_curr, rl_max_curr, &
               &  link(cnt_lk)%Storage(k-1), link(cnt_lk)%theta_up(k-1), &
               &  link(cnt_lk)%theta_low(k-1), &
               &  link(cnt_lk)%Storage(k), link(cnt_lk)%theta_up(k), link(cnt_lk)%theta_low(k), &
               &  link(cnt_lk)%e_ip(k), link(cnt_lk)%e_r(k), link(cnt_lk)%p(k), &
               &  link(cnt_lk)%e_i(k), link(cnt_lk)%p_n(k), link(cnt_lk)%f_e(k), &
               &  link(cnt_lk)%dfd(k), link(cnt_lk)%evaporazione(k), &
               &  link(cnt_lk)%subsurface_water(k), link(cnt_lk)%delta(k), &
               &  link(cnt_lk)%gamma(k), link(cnt_lk)%r_a(k))
      end if   
   end do

   perc=real(cnt_lk)/real(n_link)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mSaving results...'//achar(27)//'[0m'
call save_runoff()
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


call cpu_time(finish_time_tot)
call date_and_time(values = dt_end_tot)

elapsed_time_tot=finish_time_tot-start_time_tot
hours=elapsed_time_tot/sph
minutes=mod(elapsed_time_tot, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m Total elapsed time :', int(hours),'h',int(minutes),'m', &
    seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start_tot(7))+real(dt_start_tot(8))/1000.0+real(dt_start_tot(6))*ms+real(dt_start_tot(5))*sph
finish_time=real(dt_end_tot(7))+real(dt_end_tot(8))/1000.0+real(dt_end_tot(6))*ms+real(dt_end_tot(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'


write(6,*) ''//achar(27)//'[38;2;123;160;93mrg terminated'//achar(27)//'[0m'


end program rg



