!-----------------------------------------------------------------------------
!
! SAVE METEO
!
! The subroutine Saves nodes and links metreological data
!
!-----------------------------------------------------------------------------

subroutine save_met

use iso_fortran_env
use sgwf_mod

implicit none


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;179;245;103mwriting file node_met.bin...'//achar(27)//'[0m'
open(50,file='node_met.bin',access='stream',status='replace',form='unformatted')


! write(50) n_node

select case(input_p)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
         node(cnt_nd)%p(1) =  node(cnt_nd)%p(1)/p_SI
         write(50) node(cnt_nd)%p(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
         node(cnt_nd)%p(k_isim:k_fsim) =  node(cnt_nd)%p(k_isim:k_fsim)/p_SI
         write(50) node(cnt_nd)%p(k_isim:k_fsim)
      end do   
end select 

select case(input_p_a)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%p_a(1) = node(cnt_nd)%p_a(1)*p_a_SI
      write(50) node(cnt_nd)%p_a(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%p_a(k_isim:k_fsim) = node(cnt_nd)%p_a(k_isim:k_fsim)*p_a_SI
      write(50) node(cnt_nd)%p_a(k_isim:k_fsim)
      end do   
end select 

select case(input_T_z1)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z1(1) = node(cnt_nd)%T_z1(1)+T_z1_SI
      write(50) node(cnt_nd)%T_z1(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z1(k_isim:k_fsim) = node(cnt_nd)%T_z1(k_isim:k_fsim)+T_z1_SI
      write(50) node(cnt_nd)%T_z1(k_isim:k_fsim)
      end do   
end select

select case(input_T_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z2(1) = node(cnt_nd)%T_z1(1)+T_z2_SI
      write(50) node(cnt_nd)%T_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%T_z2(k_isim:k_fsim) = node(cnt_nd)%T_z2(k_isim:k_fsim)+T_z2_SI
      write(50) node(cnt_nd)%T_z2(k_isim:k_fsim)
      end do   
end select

select case(input_u_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%u_z2(1) = node(cnt_nd)%u_z2(1)*u_z2_SI
      write(50) node(cnt_nd)%u_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%u_z2(k_isim:k_fsim) = node(cnt_nd)%u_z2(k_isim:k_fsim)*u_z2_SI
      write(50) node(cnt_nd)%u_z2(k_isim:k_fsim)
      end do   
end select

select case(input_rh_z2)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%rh_z2(1) = node(cnt_nd)%rh_z2(1)/rh_z2_SI
      write(50) node(cnt_nd)%rh_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%rh_z2(k_isim:k_fsim) = node(cnt_nd)%rh_z2(k_isim:k_fsim)/rh_z2_SI
      write(50) node(cnt_nd)%rh_z2(k_isim:k_fsim)
      end do   
end select

select case(input_Qn)
   case(1:2) ! time-constant
      do cnt_nd=1,n_node
      node(cnt_nd)%Qn(1) = node(cnt_nd)%Qn(1)*Qn_SI
      write(50) node(cnt_nd)%Qn(1) 
      end do
   case(3:4) ! time-varying
      do cnt_nd=1,n_node
      node(cnt_nd)%Qn(k_isim:k_fsim) = node(cnt_nd)%Qn(k_isim:k_fsim)*Qn_SI
      write(50) node(cnt_nd)%Qn(k_isim:k_fsim) 
      end do   
end select


close(50)
write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ''//achar(27)//'[38;2;179;245;103mwriting file link_met.bin...'//achar(27)//'[0m'
open(51,file='link_met.bin',access='stream',status='replace',form='unformatted')


select case(input_p)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
         link(cnt_lk)%p(1) =  link(cnt_lk)%p(1)/p_SI
         write(51) link(cnt_lk)%p(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
         link(cnt_lk)%p(k_isim:k_fsim) =  link(cnt_lk)%p(k_isim:k_fsim)/p_SI
         write(51) link(cnt_lk)%p(k_isim:k_fsim)
      end do   
end select 

select case(input_p_a)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%p_a(1) = link(cnt_lk)%p_a(1)*p_a_SI
      write(51) link(cnt_lk)%p_a(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%p_a(k_isim:k_fsim) = link(cnt_lk)%p_a(k_isim:k_fsim)*p_a_SI
      write(51) link(cnt_lk)%p_a(k_isim:k_fsim)
      end do   
end select 

select case(input_T_z1)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z1(1) = link(cnt_lk)%T_z1(1)+T_z1_SI
      write(51) link(cnt_lk)%T_z1(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z1(k_isim:k_fsim) = link(cnt_lk)%T_z1(k_isim:k_fsim)+T_z1_SI
      write(51) link(cnt_lk)%T_z1(k_isim:k_fsim)
      end do   
end select

select case(input_T_z2)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z2(1) = link(cnt_lk)%T_z1(1)+T_z2_SI
      write(51) link(cnt_lk)%T_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%T_z2(k_isim:k_fsim) = link(cnt_lk)%T_z2(k_isim:k_fsim)+T_z2_SI
      write(51) link(cnt_lk)%T_z2(k_isim:k_fsim)
      end do   
end select

select case(input_u_z2)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%u_z2(1) = link(cnt_lk)%u_z2(1)*u_z2_SI
      write(51) link(cnt_lk)%u_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%u_z2(k_isim:k_fsim) = link(cnt_lk)%u_z2(k_isim:k_fsim)*u_z2_SI
      write(51) link(cnt_lk)%u_z2(k_isim:k_fsim)
      end do   
end select

select case(input_rh_z2)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%rh_z2(1) = link(cnt_lk)%rh_z2(1)/rh_z2_SI
      write(51) link(cnt_lk)%rh_z2(1)
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%rh_z2(k_isim:k_fsim) = link(cnt_lk)%rh_z2(k_isim:k_fsim)/rh_z2_SI
      write(51) link(cnt_lk)%rh_z2(k_isim:k_fsim)
      end do   
end select

select case(input_Qn)
   case(1:2) ! time-constant
      do cnt_lk=1,n_link
      link(cnt_lk)%Qn(1) = link(cnt_lk)%Qn(1)*Qn_SI
      write(51) link(cnt_lk)%Qn(1) 
      end do
   case(3:4) ! time-varying
      do cnt_lk=1,n_link
      link(cnt_lk)%Qn(k_isim:k_fsim) = link(cnt_lk)%Qn(k_isim:k_fsim)*Qn_SI
      write(51) link(cnt_lk)%Qn(k_isim:k_fsim) 
      end do   
end select



close(51)
write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ' '

end subroutine save_met