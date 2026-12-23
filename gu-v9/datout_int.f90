! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Subroutine datout_in.f90 write  *.ASC files 
! in integer format for visualizing the GUs 
! in GIS.
!
!---------------------------------------------

subroutine datout_int 

use iso_fortran_env
use kinds
use tools

implicit none

integer (i32) :: ir,ic,w
integer (i32), dimension(:,:), allocatable :: idtm
character(len=24) :: fstr

allocate(idtm(N,M))


WRITE(6, *) ''
WRITE(6, *) '- saving gu.asc'
do ir=1,N   ! righe
    do ic=1,M   ! colonne
        idtm(ir,ic)=int(nodata)
    end do
end do

cnt_perc=10
step=10
do cnt_el=1,n_pt 
    ir=tw_pt(cnt_el)%i
    ic=tw_pt(cnt_el)%j
    select case(tw_pt(cnt_el)%id_gu)
        case (:-1)   ! if (tw_pt(cnt_el)%id_gu < 0) then 
            idtm(ir,ic)=tw_pt(cnt_el)%id_gu
            link(-1*tw_pt(cnt_el)%id_gu)%ncell=link(-1*tw_pt(cnt_el)%id_gu)%ncell+1    !  GM 24/11/25 per risolvere baco curva dA
        case (1:)   ! elseif (tw_pt(cnt_el)%id_gu > 0) then
            if (node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%id_lkout > 0) then
                idtm(ir,ic)=node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%id_node
                node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%ncell=node(tw_pt(tw_pt(cnt_el)%id_gu)%pos_node)%ncell+1   !  GM 24/11/25 per risolvere baco curva dA
            end if
        case default
    end select
	perc=real(cnt_el)/real(n_pt)
	if (floor(perc*100) >= cnt_perc) then   
		write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
	cnt_perc=cnt_perc+step       
	end if 
end do

do w = 1, n_node
    ! if (node(w)%ncell /= node(w)%A(node(w)%dim_dac)) then
       WRITE(6,*) 'node, ncell, A =', w,node(w)%ncell,node(w)%A(node(w)%dim_dac)
    ! end if
end do

do w = 1, n_link
    ! if (link(w)%ncell /= link(w)%A(link(w)%dim_dac)) then
       WRITE(6,*) 'link, ncell, A =', w,link(w)%ncell,link(w)%A(link(w)%dim_dac)
    ! end if
end do



open(80,file='gu.asc',status='unknown')

write(fstr,'(i10)') M
fstr='('//trim(adjustl(fstr))//'i10'//')'

write(80,"(a,8x,i5)") 'ncols',M
write(80,"(a,9x,i5)") 'nrows',N
write(80,"(a,1x,f20.8)") 'xllcorner',xllcorner
write(80,"(a,1x,f20.8)") 'yllcorner',yllcorner
write(80,"(a,8x,f6.2)") 'cellsize',dx
write(80,"(a,4x,f8.2)") 'NODATA_value', nodata

do ir=1,N
    write(80,fstr) (idtm(ir,ic),ic=1,M)
end do

end subroutine datout_int
