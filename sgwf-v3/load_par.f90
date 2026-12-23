!-----------------------------------------------------------------------------
!
! LOAD_PAR
!
! The subroutine Load Parameter, loads node_par.bin, link_par.bin.
!
!-----------------------------------------------------------------------------

subroutine load_par

use iso_fortran_env
use sgwf_mod

implicit none


open(50,file='node_par.bin',access='stream',status='old',form='unformatted')
! read(50) n_node
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file node_par.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_node

select case(input_rk_Storage)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_Storage(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_Storage(k_isim:k_fsim)
      end do   
end select

select case(input_rk_theta_up)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_theta_up(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_theta_up(k_isim:k_fsim)
      end do   
end select

select case(input_rk_theta_low)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_theta_low(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_theta_low(k_isim:k_fsim)
      end do   
end select

select case(input_h)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%h(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%h(k_isim:k_fsim)
      end do   
end select

select case(input_rl_min)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rl_min(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rl_min(k_isim:k_fsim)
      end do   
end select

select case(input_LAI)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%LAI(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%LAI(k_isim:k_fsim)
      end do   
end select

select case(input_Cc)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Cc(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Cc(k_isim:k_fsim)
      end do   
end select

select case(input_rn)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rn(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rn(k_isim:k_fsim)
      end do   
end select

select case(input_rm)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rm(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rm(k_isim:k_fsim)
      end do   
end select

select case(input_psi_1)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%psi_1(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%psi_1(k_isim:k_fsim)
      end do   
end select

select case(input_rk_1)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_1(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rk_1(k_isim:k_fsim)
      end do   
end select

select case(input_Z_low)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Z_low(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Z_low(k_isim:k_fsim)
      end do   
end select

select case(input_Z_up)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Z_up(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%Z_up(k_isim:k_fsim)
      end do   
end select

select case(input_theta_r)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%theta_r(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%theta_r(k_isim:k_fsim)
      end do   
end select

select case(input_rl_max)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rl_max(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%rl_max(k_isim:k_fsim)
      end do   
end select


write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(50)

open(51,file='link_par.bin',access='stream',status='old',form='unformatted')
! read(51) n_link
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file link_par.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_link

select case(input_rk_Storage)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_Storage(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_Storage(k_isim:k_fsim)
      end do   
end select

select case(input_rk_theta_up)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_theta_up(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_theta_up(k_isim:k_fsim)
      end do   
end select

select case(input_rk_theta_low)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_theta_low(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_theta_low(k_isim:k_fsim)
      end do   
end select

select case(input_h)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%h(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%h(k_isim:k_fsim)
      end do   
end select

select case(input_rl_min)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rl_min(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rl_min(k_isim:k_fsim)
      end do   
end select

select case(input_LAI)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%LAI(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%LAI(k_isim:k_fsim)
      end do   
end select

select case(input_Cc)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Cc(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Cc(k_isim:k_fsim)
      end do   
end select

select case(input_rn)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rn(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rn(k_isim:k_fsim)
      end do   
end select

select case(input_rm)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rm(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rm(k_isim:k_fsim)
      end do   
end select

select case(input_psi_1)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%psi_1(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%psi_1(k_isim:k_fsim)
      end do   
end select

select case(input_rk_1)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_1(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rk_1(k_isim:k_fsim)
      end do   
end select

select case(input_Z_low)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Z_low(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Z_low(k_isim:k_fsim)
      end do   
end select

select case(input_Z_up)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Z_up(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Z_up(k_isim:k_fsim)
      end do   
end select

select case(input_theta_r)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%theta_r(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%theta_r(k_isim:k_fsim)
      end do   
end select

select case(input_rl_max)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rl_max(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rl_max(k_isim:k_fsim)
      end do   
end select

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(51)


open(50,file='node_flow_par.bin',access='stream',status='old',form='unformatted')
! ead(50) n_node
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file node_flow_par.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_node

! allocate(node(n_node))

select case(input_v_sf)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%v_sf(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%v_sf(k_isim:k_fsim)
      end do   
end select

select case(input_v_gwf)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%v_gwf(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         read(50) node(cnt_nd)%v_gwf(k_isim:k_fsim)
      end do   
end select

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(50)

open(51,file='link_flow_par.bin',access='stream',status='old',form='unformatted')
! read(51) n_link
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file link_flow_par.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_link

select case(input_v_sf)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%v_sf(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%v_sf(k_isim:k_fsim)
      end do   
end select

select case(input_v_gwf)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%v_gwf(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%v_gwf(k_isim:k_fsim)
      end do   
end select

select case(input_eQ_sf_outflow)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%eQ_sf_outflow(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%eQ_sf_outflow(k_isim:k_fsim)
      end do   
end select

select case(input_W_R0_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%W_R0_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%W_R0_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_P_R0_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%P_R0_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%P_R0_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_b1_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%b1_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%b1_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_d1_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%d1_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%d1_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_b2_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%b2_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%b2_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_d2_sn_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%d2_sn_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%d2_sn_c(k_isim:k_fsim)
      end do   
end select

select case(input_Q_sf_outlet_i)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Q_sf_outlet_i(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%Q_sf_outlet_i(k_isim:k_fsim)
      end do   
end select

select case(input_rkS_sf_c)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rkS_sf_c(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
        read(51) link(cnt_lk)%rkS_sf_c(k_isim:k_fsim)
      end do   
end select

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(51)

cnt_nd=cnt_nd_w
 IF (cnt_nd==cnt_nd_w) then
   write(6,*) 'node(cnt_nd)%v_sf =', node(cnt_nd)%v_sf
   write(6,*) 'node(cnt_nd)%v_gwf =', node(cnt_nd)%v_gwf
END IF

cnt_lk=cnt_lk_w
 IF (cnt_lk==cnt_lk_w) then
   write(6,*) 'link(cnt_lk)%v_sf =', link(cnt_lk)%v_sf
   write(6,*) 'link(cnt_lk)%v_gwf =', link(cnt_lk)%v_gwf
END IF


end subroutine load_par