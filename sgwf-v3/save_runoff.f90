!-----------------------------------------------------------------------------
!
!SAVE_RUNOFF
!
! The subroutine Save Data saves data in binary files.
!
!-----------------------------------------------------------------------------

subroutine save_runoff

use iso_fortran_env
use sgwf_mod

implicit none


write(6,*) 'saving file node_runoff.bin...'
open(50,file='node_runoff.bin',access='stream',status='replace',form='unformatted')


! write(50) n_node
do cnt_nd=1,n_node


! IF (cnt_nd==2) then
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%e_ip ',node(cnt_nd)%e_ip
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%e_r',node(cnt_nd)%e_r
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%e_i',node(cnt_nd)%e_i
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%p_n',node(cnt_nd)%p_n
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%f_e',node(cnt_nd)%f_e
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%f_i',node(cnt_nd)%f_i
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%evaporazione',node(cnt_nd)%evaporazione
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%surface_water',node(cnt_nd)%surface_water
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%subsurface_water',node(cnt_nd)%subsurface_water
! END IF

    write(50) node(cnt_nd)%Storage((k_isim-1):k_fsim)
    write(50) node(cnt_nd)%theta_up((k_isim-1):k_fsim)
    write(50) node(cnt_nd)%theta_low((k_isim-1):k_fsim)
    write(50) node(cnt_nd)%e_ip(k_isim:k_fsim)
    write(50) node(cnt_nd)%e_r(k_isim:k_fsim)
    write(50) node(cnt_nd)%e_i(k_isim:k_fsim)
    write(50) node(cnt_nd)%p_n(k_isim:k_fsim)
    write(50) node(cnt_nd)%f_e(k_isim:k_fsim)
    write(50) node(cnt_nd)%f_i(k_isim:k_fsim)
    write(50) node(cnt_nd)%dfd(k_isim:k_fsim)
    write(50) node(cnt_nd)%evaporazione(k_isim:k_fsim)
    write(50) node(cnt_nd)%wd(k_isim:k_fsim)
    write(50) node(cnt_nd)%surface_water(k_isim:k_fsim)
    write(50) node(cnt_nd)%subsurface_water(k_isim:k_fsim)
    write(50) node(cnt_nd)%delta(k_isim:k_fsim)
    write(50) node(cnt_nd)%gamma(k_isim:k_fsim)
    write(50) node(cnt_nd)%r_a(k_isim:k_fsim)   
end do



write(6,*) 'saving file link_runoff.bin...'
open(51,file='link_runoff.bin',access='stream',status='replace',form='unformatted')

! write(51) n_link
do cnt_lk=1,n_link
    write(51) link(cnt_lk)%Storage((k_isim-1):k_fsim)
    write(51) link(cnt_lk)%theta_up((k_isim-1):k_fsim)
    write(51) link(cnt_lk)%theta_low((k_isim-1):k_fsim)
    write(51) link(cnt_lk)%e_ip(k_isim:k_fsim)
    write(51) link(cnt_lk)%e_r(k_isim:k_fsim)
    write(51) link(cnt_lk)%e_i(k_isim:k_fsim)
    write(51) link(cnt_lk)%p_n(k_isim:k_fsim)
    write(51) link(cnt_lk)%f_e(k_isim:k_fsim)
    write(51) link(cnt_lk)%f_i(k_isim:k_fsim)
    write(51) link(cnt_lk)%dfd(k_isim:k_fsim)
    write(51) link(cnt_lk)%evaporazione(k_isim:k_fsim)
    write(51) link(cnt_lk)%wd(k_isim:k_fsim)
    write(51) link(cnt_lk)%surface_water(k_isim:k_fsim)
    write(51) link(cnt_lk)%subsurface_water(k_isim:k_fsim)
    write(51) link(cnt_lk)%delta(k_isim:k_fsim)
    write(51) link(cnt_lk)%gamma(k_isim:k_fsim)
    write(51) link(cnt_lk)%r_a(k_isim:k_fsim)   
end do

end subroutine save_runoff