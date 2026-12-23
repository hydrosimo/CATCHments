!-----------------------------------------------------------------------------
!
! LOAD_MET
!
! The subroutine Load Meteo, loads node_met.bin, link_met.bin.
!
!-----------------------------------------------------------------------------

subroutine load_runoff

use iso_fortran_env
use sgwf_mod

implicit none



open(50,file='node_runoff.bin',access='stream',status='old',form='unformatted')
! ead(50) n_node
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file node_runoff.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_node

! allocate(node(n_node))





do cnt_nd=1,n_node         
    read(50) node(cnt_nd)%Storage((k_isim-1):k_fsim)    
    read(50) node(cnt_nd)%theta_up((k_isim-1):k_fsim)
    read(50) node(cnt_nd)%theta_low((k_isim-1):k_fsim)
    read(50) node(cnt_nd)%e_ip(k_isim:k_fsim)
    read(50) node(cnt_nd)%e_r(k_isim:k_fsim)
    read(50) node(cnt_nd)%e_i(k_isim:k_fsim)   
    read(50) node(cnt_nd)%p_n(k_isim:k_fsim)   
    read(50) node(cnt_nd)%f_e(k_isim:k_fsim)  
    read(50) node(cnt_nd)%f_i(k_isim:k_fsim)   
    read(50) node(cnt_nd)%dfd(k_isim:k_fsim)   
    read(50) node(cnt_nd)%evaporazione(k_isim:k_fsim)   
    read(50) node(cnt_nd)%wd(k_isim:k_fsim)   
    read(50) node(cnt_nd)%surface_water(k_isim:k_fsim)   
    read(50) node(cnt_nd)%subsurface_water(k_isim:k_fsim)   
    read(50) node(cnt_nd)%delta(k_isim:k_fsim)   
    read(50) node(cnt_nd)%gamma(k_isim:k_fsim)   
    read(50) node(cnt_nd)%r_a(k_isim:k_fsim) 

!     IF (cnt_nd==cnt_nd_w) then
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%Storage',node(cnt_nd)%Storage
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%theta_up',node(cnt_nd)%theta_up
!    WRITE(6,*) ' '
!    WRITE(6,*) 'node(cnt_nd)%theta_low',node(cnt_nd)%theta_low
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

end do

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

close(50)

open(51,file='link_runoff.bin',access='stream',status='old',form='unformatted')
! read(51) n_link
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file link_runoff.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements:', n_link

! allocate(link(n_link))

do cnt_lk=1,n_link
    read(51) link(cnt_lk)%Storage((k_isim-1):k_fsim)    
    read(51) link(cnt_lk)%theta_up((k_isim-1):k_fsim)
    read(51) link(cnt_lk)%theta_low((k_isim-1):k_fsim)
    read(51) link(cnt_lk)%e_ip(k_isim:k_fsim)
    read(51) link(cnt_lk)%e_r(k_isim:k_fsim)
    read(51) link(cnt_lk)%e_i(k_isim:k_fsim)   
    read(51) link(cnt_lk)%p_n(k_isim:k_fsim)   
    read(51) link(cnt_lk)%f_e(k_isim:k_fsim)  
    read(51) link(cnt_lk)%f_i(k_isim:k_fsim)   
    read(51) link(cnt_lk)%dfd(k_isim:k_fsim)   
    read(51) link(cnt_lk)%evaporazione(k_isim:k_fsim)   
    read(51) link(cnt_lk)%wd(k_isim:k_fsim)   
    read(51) link(cnt_lk)%surface_water(k_isim:k_fsim)   
    read(51) link(cnt_lk)%subsurface_water(k_isim:k_fsim)   
    read(51) link(cnt_lk)%delta(k_isim:k_fsim)   
    read(51) link(cnt_lk)%gamma(k_isim:k_fsim)   
    read(51) link(cnt_lk)%r_a(k_isim:k_fsim)

end do 

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ' '

close(51)

end subroutine load_runoff