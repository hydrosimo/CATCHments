!-----------------------------------------------------------------------------
!
! A_RS
!
! The subroutine AV_DAM calculates for each cell, the area and the volume
! of the resarvoir delimited from a dam of fixed heigth
!
!-----------------------------------------------------------------------------
subroutine a_rs

use pnt_net
    
implicit none

integer (kind=ISP) :: i_curr, j_curr, ir, ic, ir_dtm, ic_dtm
integer (kind=ISP) :: cnt_el !, cnt_fifo, pos_fifo, flag_fifo
type(aop_pnt), dimension(:), pointer :: fifo

integer (kind=ISP), dimension(:,:), allocatable :: idtm
character(len=24) :: fstr

allocate (idtm(N,M))

do ir=1,N   ! righe
    do ic=1,M   ! colonne
        idtm(ir,ic)=int(nodata)
    end do
end do

!cnt_perc=10_ISP

do cnt_el=1,n_rs
    cnt_fifo=1_ISP
    pos_fifo=1_ISP 

    i_curr=nint(yllcorner-rs_y(cnt_el)+N*delta_y+delta_y/2)/delta_y
    j_curr=nint((rs_x(cnt_el)-xllcorner+delta_x/2)/delta_x)
    ir=i_curr*2-1
    ic=j_curr*2-1
        
    if (associated(mat_id(ir,ic)%id_pnt)) then
    allocate(fifo(dr_pt( mat_id(ir,ic)%id_pnt )%A_in+1))
    fifo(cnt_fifo)%id_pnt => mat_id(ir,ic)%id_pnt  ! oppure dr_pt( mat_id(i,j)%id_pnt )%id_pnt

    do while (cnt_fifo >= pos_fifo)     
        i_curr=dr_pt( fifo(pos_fifo)%id_pnt )%i
        j_curr=dr_pt( fifo(pos_fifo)%id_pnt )%j 
        idtm(i_curr,j_curr)=cnt_el       
        do ir_dtm=i_curr-1,i_curr+1
           do ic_dtm=j_curr-1,j_curr+1
               ir=ir_dtm*2-1
               ic=ic_dtm*2-1
               if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then
                   if (associated(mat_id(ir,ic)%id_pnt)) then                   
                      if (associated(dr_pt( mat_id(ir,ic)%id_pnt )%fldir_ss )) then
                        if (dr_pt( mat_id(ir,ic)%id_pnt )%fldir_ss == fifo(pos_fifo)%id_pnt ) then                                                                  
                            cnt_fifo=cnt_fifo+1_ISP                            
                            fifo(cnt_fifo)%id_pnt => mat_id(ir,ic)%id_pnt                             
                         end if
                      end if
                   end if
               end if 
           end do
        end do

        pos_fifo=pos_fifo+1_ISP 
    end do

    deallocate(fifo)

    end if

    ! perc=real(cnt_el)/real(n_drpt)
    ! if (floor(perc*100) >= cnt_perc) then   
    !    write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
    !    cnt_perc=cnt_perc+step       
    ! end if


end do

open(80,file='A_rs.dat',status='unknown')

write(fstr,'(i10)') M
fstr='('//trim(adjustl(fstr))//'i6'//')'

do ir=1,N 
     write(80,fstr) (idtm(ir,ic),ic=1,M) 
end do

close(80)

end subroutine a_rs