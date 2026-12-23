!-----------------------------------------------------------------------------
!
! SAVE FLOW
!
! The subroutine Saves nodes and links flow discharge calculated with MC
!
!-----------------------------------------------------------------------------

subroutine save_flow

use iso_fortran_env
use sgwf_mod

implicit none


!write(6,*) ' '
write(6,'(a)') 'saving file node_flow.bin...'
open(50,file='node_flow.bin',access='stream',status='replace',form='unformatted')


! write(50) n_node
do cnt_nd=1,n_node
    ! if (input_par == 1 .or. input_par == 2) then
    !  IF (cnt_nd==cnt_nd_w) then 
    !   WRITE(6,*)
    !   WRITE(6,*) 'node(cnt_nd)%Q_sf',node(cnt_nd)%Q_sf
    ! END IF
        write(50) node(cnt_nd)%Q_hm_sf     
        write(50) node(cnt_nd)%Q_hm_gwf
        ! Forse si può anche omettere per pulizia ma nel file matlab bisogna ricordarsi che la dimensione
        ! è (0:(k_fsim-(k_isim-1))*nr_sf) ovvero:
        ! write(50) ((k_fsim-(k_isim-1))*nr_sf)+1  
        write(50) node(cnt_nd)%Q_sf           
    ! end if
end do

close(50)
!write(6,'(a)') '... completed'
!write(6,'(a)') ''

write(6,'(a)') 'saving file link_flow.bin...'
open(51,file='link_flow.bin',access='stream',status='replace',form='unformatted')

! write(51) n_link
do cnt_lk=1,n_link
    ! if (input_par == 1 .or. input_par == 2) then
        write(51) link(cnt_lk)%Q_hm_sf            
        write(51) link(cnt_lk)%Q_hm_gwf 

! IF (cnt_lk==cnt_lk_w) then 
! WRITE(6,*) ' '
! WRITE(6,*) 'in save flow'
! WRITE(6,*)  'link(curr_lk)%Q_out_sf',link(curr_lk)%Q_out_sf
! END IF

        write(51) link(cnt_lk)%Q_out_sf                            
        write(51) link(cnt_lk)%qq_overland
    ! end if 
end do

close(51)
! write(6,'(a)') '... completed'
! write(6,'(a)') ''

end subroutine save_flow