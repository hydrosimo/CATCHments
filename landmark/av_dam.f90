!-----------------------------------------------------------------------------
!
! AV_DAM
!
! The subroutine AV_DAM calculates for each cell, the area and the volume
! of the resarvoir delimited from a dam of fixed heigth
!
!-----------------------------------------------------------------------------
subroutine av_dam

use pnt_net
    
implicit none

integer (kind=ISP) :: i_curr, j_curr, ir, ic, ir_dtm, ic_dtm
integer (kind=ISP) :: cnt_el !, cnt_fifo, pos_fifo, flag_fifo
type(aop_pnt), dimension(:), pointer :: fifo

real (kind=RSP) :: Z_dam,Z_spill
real (kind=RSP) :: vol_fifo
real (kind=RSP), dimension(:,:), allocatable :: adtm,vdtm
!real (kind=ISP), dimension(:,:), allocatable :: idtm
character(len=24) :: fstr

allocate (adtm(N,M))
allocate (vdtm(N,M))

do ir=1,N   ! righe
    do ic=1,M   ! colonne
        adtm(ir,ic)=nodata
        vdtm(ir,ic)=nodata        
    end do
end do

! Z_dam=90_RSP
Z_dam=60_RSP

if (Z_dam > 0_RSP) then
cnt_perc=10_ISP

do cnt_el=1,n_drpt
    allocate(fifo(dr_pt(cnt_el)%A_in+1))

    cnt_fifo=1_ISP
    pos_fifo=1_ISP    
    fifo(cnt_fifo)%id_pnt => dr_pt(cnt_el)%id_pnt
    Z_spill=dr_pt(cnt_el)%Z+Z_dam
    vol_fifo=Z_dam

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
                            !if (dr_pt( mat_id(ir,ic)%id_pnt )%Z <= Z_spill) then
                            if (dr_pt( mat_id(ir,ic)%id_pnt )%Z < Z_spill) then
                                cnt_fifo=cnt_fifo+1_ISP
                                vol_fifo=vol_fifo+(Z_spill-dr_pt( mat_id(ir,ic)%id_pnt )%Z)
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

    adtm(dr_pt(cnt_el)%i,dr_pt(cnt_el)%j)=cnt_fifo*delta_x*delta_y
    vdtm(dr_pt(cnt_el)%i,dr_pt(cnt_el)%j)=vol_fifo*delta_x*delta_y 
    deallocate(fifo)

    perc=real(cnt_el)/real(n_drpt)
    if (floor(perc*100) >= cnt_perc) then   
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

open(80,file='A_reservoir.dat',status='unknown')

write(fstr,'(i10)') M
fstr='('//trim(adjustl(fstr))//'f14.2'//')'

do ir=1,N
    write(80,fstr) (adtm(ir,ic),ic=1,M)
end do

close(80)

open(81,file='V_reservoir.dat',status='unknown')

write(fstr,'(i10)') M
fstr='('//trim(adjustl(fstr))//'f14.2'//')'


do ir=1,N
    write(81,fstr) (vdtm(ir,ic),ic=1,M)
end do

close(81)

end if  ! if (Z_dam > 0_RSP)

end subroutine av_dam