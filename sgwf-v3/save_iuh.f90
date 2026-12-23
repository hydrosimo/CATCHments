!-----------------------------------------------------------------------------
!
! SAVE IUH
!
! The subroutine Saves nodes and links istantaneous unit hydrograph calculated with MC
!
!-----------------------------------------------------------------------------

subroutine save_iuh

use iso_fortran_env
use sgwf_mod

implicit none


!write(6,*) ' '
write(6,'(a)') "saving file node_iuh.bin..."
open(50,file='node_iuh.bin',access='stream',status='replace',form='unformatted')


! write(50) n_node
do cnt_nd=1,n_node
!      IF (cnt_nd==cnt_nd_w) then 
!       WRITE(6,*) ' '
!       WRITE(6,*) 'dentro save_iuh '
!       WRITE(6,*) 'node(cnt_nd)%A_H_sf',node(cnt_nd)%A_H_sf
!       WRITE(6,*) 'node(cnt_nd)%IUH_sf',node(cnt_nd)%IUH_sf
!     END IF
        write(50) node(cnt_nd)%A_H_sf  
        write(50) node(cnt_nd)%IUH_sf
        write(50) node(cnt_nd)%A_H_gwf   
        write(50) node(cnt_nd)%IUH_gwf
end do

close(50)
!write(6,'(a)') '... completed'
!write(6,'(a)') ''

write(6,'(a)') 'saving file link_iuh.bin...'
open(51,file='link_iuh.bin',access='stream',status='replace',form='unformatted')

! write(51) n_link
do cnt_lk=1,n_link    
        write(51) link(cnt_lk)%A_H_sf           
        write(51) link(cnt_lk)%IUH_sf
        write(51) link(cnt_lk)%A_H_gwf           
        write(51) link(cnt_lk)%IUH_gwf           
end do

close(51)
! write(6,'(a)') '... completed'
! write(6,'(a)') ''

end subroutine save_iuh