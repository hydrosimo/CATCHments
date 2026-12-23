!-----------------------------------------------------------------------------
!
! LOAD_MET
!
! The subroutine Load Meteo, loads node_met.bin, link_met.bin.
!
!-----------------------------------------------------------------------------

subroutine load_met

use iso_fortran_env
use sgwf_mod

implicit none



open(50,file='node_met.bin',access='stream',status='old',form='unformatted')
! ead(50) n_node
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file node_met.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_node

! allocate(node(n_node))

select case(input_p)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         node(cnt_nd)%p(1) = node(cnt_nd)%p(1)/p_SI
         read(50) node(cnt_nd)%p(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         node(cnt_nd)%p(k_isim:k_fsim) =  node(cnt_nd)%p(k_isim:k_fsim)/p_SI
         read(50) node(cnt_nd)%p(k_isim:k_fsim)
      end do   
end select 

select case(input_p_a)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%p_a(1) = node(cnt_nd)%p_a(1)*p_a_SI
      read(50) node(cnt_nd)%p_a(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%p_a(k_isim:k_fsim) = node(cnt_nd)%p_a(k_isim:k_fsim)*p_a_SI
      read(50) node(cnt_nd)%p_a(k_isim:k_fsim)
      end do   
end select 

select case(input_T_z1)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z1(1) = node(cnt_nd)%T_z1(1)+T_z1_SI
      read(50) node(cnt_nd)%T_z1(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z1(k_isim:k_fsim) = node(cnt_nd)%T_z1(k_isim:k_fsim)+T_z1_SI
      read(50) node(cnt_nd)%T_z1(k_isim:k_fsim)
      end do   
end select

select case(input_T_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z2(1) = node(cnt_nd)%T_z1(1)+T_z2_SI
      read(50) node(cnt_nd)%T_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z2(k_isim:k_fsim) = node(cnt_nd)%T_z2(k_isim:k_fsim)+T_z2_SI
      read(50) node(cnt_nd)%T_z2(k_isim:k_fsim)
      end do   
end select

select case(input_u_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%u_z2(1) = node(cnt_nd)%u_z2(1)*u_z2_SI
      read(50) node(cnt_nd)%u_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%u_z2(k_isim:k_fsim) = node(cnt_nd)%u_z2(k_isim:k_fsim)*u_z2_SI
      read(50) node(cnt_nd)%u_z2(k_isim:k_fsim)
      end do   
end select

select case(input_rh_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%rh_z2(1) = node(cnt_nd)%rh_z2(1)/rh_z2_SI
      read(50) node(cnt_nd)%rh_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%rh_z2(k_isim:k_fsim) = node(cnt_nd)%rh_z2(k_isim:k_fsim)/rh_z2_SI
      read(50) node(cnt_nd)%rh_z2(k_isim:k_fsim)
      end do   
end select

select case(input_Qn)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%Qn(1) = node(cnt_nd)%Qn(1)*Qn_SI
      read(50) node(cnt_nd)%Qn(1) 
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%Qn(k_isim:k_fsim) = node(cnt_nd)%Qn(k_isim:k_fsim)*Qn_SI
      read(50) node(cnt_nd)%Qn(k_isim:k_fsim) 
      end do   
end select

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(50)

open(51,file='link_met.bin',access='stream',status='old',form='unformatted')
! read(51) n_link
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file link_met.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_link

select case(input_p)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
         link(cnt_lk)%p(1) =  link(cnt_lk)%p(1)/p_SI
         read(51) link(cnt_lk)%p(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
         link(cnt_lk)%p(k_isim:k_fsim) =  link(cnt_lk)%p(k_isim:k_fsim)/p_SI
         read(51) link(cnt_lk)%p(k_isim:k_fsim)
      end do   
end select 

select case(input_p_a)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%p_a(1) = link(cnt_lk)%p_a(1)*p_a_SI
      read(51) link(cnt_lk)%p_a(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%p_a(k_isim:k_fsim) = link(cnt_lk)%p_a(k_isim:k_fsim)*p_a_SI
      read(51) link(cnt_lk)%p_a(k_isim:k_fsim)
      end do   
end select 

select case(input_T_z1)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z1(1) = link(cnt_lk)%T_z1(1)+T_z1_SI
      read(51) link(cnt_lk)%T_z1(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z1(k_isim:k_fsim) = link(cnt_lk)%T_z1(k_isim:k_fsim)+T_z1_SI
      read(51) link(cnt_lk)%T_z1(k_isim:k_fsim)
      end do   
end select

select case(input_T_z2)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z2(1) = link(cnt_lk)%T_z1(1)+T_z2_SI
      read(51) link(cnt_lk)%T_z2(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z2(k_isim:k_fsim) = link(cnt_lk)%T_z2(k_isim:k_fsim)+T_z2_SI
      read(51) link(cnt_lk)%T_z2(k_isim:k_fsim)
      end do   
end select

select case(input_u_z2)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%u_z2(1) = link(cnt_lk)%u_z2(1)*u_z2_SI
      read(51) link(cnt_lk)%u_z2(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%u_z2(k_isim:k_fsim) = link(cnt_lk)%u_z2(k_isim:k_fsim)*u_z2_SI
      read(51) link(cnt_lk)%u_z2(k_isim:k_fsim)
      end do   
end select

select case(input_rh_z2)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%rh_z2(1) = link(cnt_lk)%rh_z2(1)/rh_z2_SI
      read(51) link(cnt_lk)%rh_z2(1)
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%rh_z2(k_isim:k_fsim) = link(cnt_lk)%rh_z2(k_isim:k_fsim)/rh_z2_SI
      read(51) link(cnt_lk)%rh_z2(k_isim:k_fsim)
      end do   
end select

select case(input_Qn)
   case(1:2) ! Steady
      do cnt_lk=1,n_link
      link(cnt_lk)%Qn(1) = link(cnt_lk)%Qn(1)*Qn_SI
      read(51) link(cnt_lk)%Qn(1) 
      end do
   case(3:4) ! Unsteady
      do cnt_lk=1,n_link
      link(cnt_lk)%Qn(k_isim:k_fsim) = link(cnt_lk)%Qn(k_isim:k_fsim)*Qn_SI
      read(51) link(cnt_lk)%Qn(k_isim:k_fsim) 
      end do   
end select

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(51)

end subroutine load_met