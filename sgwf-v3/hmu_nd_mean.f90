!-----------------------------------------------------------------------------
!
! hydromorphological unit mean
!
! The subroutine calculates the mean of metereological variables for each
! hydromofological unit
!
!-----------------------------------------------------------------------------
subroutine hmu_nd_mean(id_ptstart,mean_var)

use iso_fortran_env
use sgwf_mod

implicit none 

integer(int64), intent(IN) :: id_ptstart
real(real64), intent(OUT) :: mean_var

integer(int64), dimension(:),allocatable :: fifo ! commentato per prova,  scommentare anche allocate e deallocate
!integer(int64) fifo(100000)   ! sostituisce per prova la linea sopra

integer(int64) :: cnt_fifo, pos_fifo, cnt_s2l, s2l
real(real64) :: sum_var

mean_var=0.0
    ! if (tw_pt(id_ptstart)%n_ptin > 0 .and. tw_pt(id_ptstart)%pos_node == 0) then
! WRITE(6,*), 'id_ptstart', id_ptstart
! WRITE(6,*), 'tw_pt(id_ptstart)%n_ptin', tw_pt(id_ptstart)%n_ptin 
    if (tw_pt(id_ptstart)%n_ptin > 0) then
        cnt_fifo=0
        pos_fifo=1
        sum_var=tw_pt(id_ptstart)%var
        ! tw_pt(id_ptstart)%id_gmu=id_ptstart
        if (tw_pt(id_ptstart)%n_ptin > node(cnt_nd)%n_lkin) then
            allocate(fifo(tw_pt(id_ptstart)%A_in+10))
            !allocate(fifo(node(tw_pt(id_ptstart)%id_pt)%A(node )%dim_dac)
!WRITE(6, *) 'tw_pt(id_ptstart)%A_in', tw_pt(id_ptstart)%A_in
            do cnt_el=1,tw_pt(id_ptstart)%n_ptin
                cnt_s2l=0
                ! qui distinguo tra nodi che hanno solo drenaggio effimero/bacini di monte e nodi che hanno sia drenaggio effimero che costante.
                if (node(cnt_nd)%n_lkin > 0) then ! se è verificata, ho sia drenaggio effimero che costante, altrimenti vado in else (drenaggio costante)
                    do cnt_lk=1, node(cnt_nd)%n_lkin                        
                        s2l=link( node(cnt_nd)%id_lkin(cnt_lk) )%id_pt( link( node(cnt_nd)%id_lkin(cnt_lk) )%n_pt-1)
                        if (tw_pt(id_ptstart)%id_ptin(cnt_el) == s2l) then
                            cnt_s2l = cnt_s2l+1
                        end if
                    end do
                    if (cnt_s2l == 0) then
                        ! inizializza i bacini con contributi effimeri delle junction
                        ! if (tw_pt( tw_pt(id_ptstart)%id_ptin(cnt_el) )%pos_node == 0) then
                            cnt_fifo=cnt_fifo+1
                            ! WRITE(6, *) 'inizializza il bacino contributi effimeri ' 
                            ! WRITE(6, *) 'tw_pt(id_ptstart)%id_ptin(cnt_el)',tw_pt(id_ptstart)%id_ptin(cnt_el)
                            fifo(cnt_fifo)=tw_pt(id_ptstart)%id_ptin(cnt_el)
                        ! end if
                    end if
                else 
                    ! inizializza il bacino di monte
                    ! if (tw_pt( tw_pt(id_ptstart)%id_ptin(cnt_el) )%pos_node == 0) then
                        cnt_fifo=cnt_fifo+1
                        ! WRITE(6, *) 'inizializza il bacino di monte' 
                        ! WRITE(6, *) 'tw_pt(id_ptstart)%id_ptin(cnt_el)',tw_pt(id_ptstart)%id_ptin(cnt_el)
                        fifo(cnt_fifo)=tw_pt(id_ptstart)%id_ptin(cnt_el)  
                    ! end if
                end if 
            end do

            do while (cnt_fifo >= pos_fifo)   
                ! qui memorizzo dentro dpl_tmp la distanza di ciascuna cella del sottobacino corrente dalla cella di chiusura dello stesso
                !tw_pt(fifo(pos_fifo))%id_gmu=id_ptstart
 !WRITE(6, *) 'cnt_fifo, pos_fifo, fifo(pos_fifo)', cnt_fifo, pos_fifo, fifo(pos_fifo)
                sum_var=sum_var+tw_pt(fifo(pos_fifo))%var
 ! WRITE(6, *) 'tw_pt(fifo(pos_fifo))%var', tw_pt(fifo(pos_fifo))%var
 ! WRITE(6, *) 'sum_var', sum_var
                !dpl_tmp(pos_fifo)=tw_pt(fifo(pos_fifo))%dpl-dist_node  
! WRITE(6, *)  ' '
! WRITE(6, *) 'fifo(pos_fifo)',fifo(pos_fifo)
! WRITE(6, *)  'tw_pt(fifo(pos_fifo))%n_ptin',tw_pt(fifo(pos_fifo))%n_ptin               
                do cnt_el=1,tw_pt(fifo(pos_fifo))%n_ptin
                    ! if (tw_pt( tw_pt(fifo(pos_fifo))%id_ptin(cnt_el) )%pos_node == 0) then
                        cnt_fifo=cnt_fifo+1
                        ! WRITE(6, *) 'tw_pt(fifo(pos_fifo))%id_ptin(cnt_el)',tw_pt(fifo(pos_fifo))%id_ptin(cnt_el)
                        fifo(cnt_fifo)=tw_pt(fifo(pos_fifo))%id_ptin(cnt_el) 
                    ! end if
                end do
                pos_fifo=pos_fifo+1
 ! WRITE(6, *) 'cnt_fifo, pos_fifo', cnt_fifo, pos_fifo
            end do
 ! WRITE(6, *) 'dealloco'
            deallocate(fifo)
 ! WRITE(6, *) 'deallocato'

        end if ! if  (tw_pt(id_ptstart)%n_ptin > node(cnt_nd)%n_lkin)
        mean_var=sum_var/real(cnt_fifo+1)
 ! WRITE(6, *) 'mean_var', mean_var
    end if


! ORIGINALE DA CANCELLARE UNA VOLTA CHE SOPRA FUNZIONA

! sum_var=0.0D0
! cnt_fifo=0
! pos_fifo=1
! allocate(fifo(tw_pt(id_ptstart)%A_in))
! do cnt_el=1,tw_pt(id_ptstart)%n_ptin
!    cnt_fifo=cnt_fifo+1
!    fifo(cnt_fifo)=tw_pt(id_ptstart)%id_ptin(cnt_el)   
! end do
! do while (cnt_fifo >= pos_fifo)     
!     sum_var=sum_var+tw_pt(fifo(pos_fifo))%var
!     do cnt_el=1,tw_pt(fifo(pos_fifo))%n_ptin
!        cnt_fifo=cnt_fifo+1
!        fifo(cnt_fifo)=tw_pt(fifo(pos_fifo))%id_ptin(cnt_el) 
!     end do
!     pos_fifo=pos_fifo+1
! end do

! deallocate(fifo)
! mean_var=sum_var/real(cnt_fifo)

end subroutine hmu_nd_mean