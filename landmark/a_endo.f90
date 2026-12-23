!-----------------------------------------------------------------------------
!
! A_ENDO
!
! The subroutine A_ENDO calculates the area of the portion of upslope
! basin of each endorehic saddle spill that is less then OR equal to
! the elevation of the spill
!
!-----------------------------------------------------------------------------
subroutine a_endo

use pnt_net
    
implicit none

integer (kind=ISP) :: i_curr, j_curr, ir, ic, ir_dtm, ic_dtm
integer (kind=ISP) :: cnt_sdl !, cnt_fifo, pos_fifo, flag_fifo
type(aop_pnt), dimension(:), pointer :: fifo

real (RSP) :: Z_saddle

do  cnt_sdl=1,n_sdlpt
    if (associated(sdl_pt(cnt_sdl)%id_cis_endo)) then
    Z_saddle=rd_pt( sdl_pt(cnt_sdl)%id_rdpt )%Z
    allocate(fifo(dr_pt( sdl_pt(cnt_sdl)%id_cis_endo )%A_in+1))   !+1 aggiunto il 19/06/2024 
    cnt_fifo=1_ISP
    pos_fifo=1_ISP
    fifo(cnt_fifo)%id_pnt => sdl_pt(cnt_sdl)%id_cis_endo
    do while (cnt_fifo >= pos_fifo)     
        i_curr=dr_pt( fifo(pos_fifo)%id_pnt )%i
        j_curr=dr_pt( fifo(pos_fifo)%id_pnt )%j
        do ir_dtm=i_curr-1,i_curr+1
           do ic_dtm=j_curr-1,j_curr+1
               ir=ir_dtm*2-1
               ic=ic_dtm*2-1
               if (ir >= 1 .and. ir <= N*2-1 .and. ic >= 1 .and. ic <= M*2-1) then
                   if (associated(mat_id(ir,ic)%id_pnt)) then
                      if (associated(dr_pt( mat_id(ir,ic)%id_pnt )%fldir_ss )) then
                        if (dr_pt( mat_id(ir,ic)%id_pnt )%fldir_ss == fifo(pos_fifo)%id_pnt ) then  
                            if (dr_pt( mat_id(ir,ic)%id_pnt )%Z <= Z_saddle) then
                                cnt_fifo=cnt_fifo+1_ISP
                                fifo(cnt_fifo)%id_pnt => mat_id(ir,ic)%id_pnt 
                                !flag_fifo=1_ISP                                   
                            end if
                         end if
                      end if
                   end if
               end if 
           end do
        end do
        pos_fifo=pos_fifo+1_ISP 
    end do
    sdl_pt(cnt_sdl)%A_endo=cnt_fifo
    deallocate(fifo)   ! aggiunto il 19/06/2024 per analogia con av_dam.
    end if
end do


end subroutine a_endo