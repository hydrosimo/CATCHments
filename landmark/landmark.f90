!-----------------------------------------------------------------------------
!
! LANDMARK
!
! The program LENDMARK, starting from the DTM,
! extracts drainage network by using D8-TD method.
! Calculates mutual distance for each ridgeline point based on downslope path
! lenth.
! Defines connections between endorheic basins, even nested, and esorheic basins.
! For each endorheic basin defines the outflow path from the lowest saddle spilling
! to an esorheic basin.
! Constructs a hierarchically ordered ridglines network.
!
!-----------------------------------------------------------------------------

program landmarks

use pnt_net

implicit none

interface
  subroutine load_data
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine slopeline
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine dpl
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine mutual_dist
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine endo_del
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine saddle_spill
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine ridge_point
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine ridge_hier
  use pnt_net
  implicit none
  end subroutine
end interface

interface
  subroutine shapeout
  use pnt_net
  use ShapeFile
  use DBF
  use GestoreCampi
  implicit none
  end subroutine
end interface

interface
  subroutine datout
  use pnt_net
  implicit none
  end subroutine
end interface

call cpu_time(start_time_tot)
call date_and_time(values = dt_start_tot)

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mDtm data are loading'
write(6,*) 'and elevation are sorting in ascending order...'//achar(27)//'[0m'
call load_data
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mDrainage network construction...'//achar(27)//'[0m'
call slopeline
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mDownslope length calculation...'//achar(27)//'[0m'
call dpl
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mMutual distance calculation...'//achar(27)//'[0m'
call mutual_dist
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mEndorheic basins delineation...'//achar(27)//'[0m'
call endo_del
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mEndorheic basins saddle spill...'//achar(27)//'[0m'
call saddle_spill
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mRidgelines points relationship definition...'//achar(27)//'[0m'
call ridge_point
write(6,*) ''//achar(27)//'[38;2;123;160;93m...ridgelines points relationship definition completed'//achar(27)//'[0m'
write(6,*) ' '


write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mRidgelines network hierarchization...'//achar(27)//'[0m'
call ridge_hier
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '

write(6,*) ' '
write(6,*) ''//achar(27)//'[38;2;123;160;93mShapefiles writing...'//achar(27)//'[0m'
ffss=7_ISP ! writing ridge point if selected in the header
call shapeout 
ffss=8_ISP ! writing ridge network if selected in the header
call shapeout
if (bas_flp == 0_ISP) then 
   ffss=10_ISP ! writing ridge network single elements if selected in the header
   call shapeout 
end if
write(6,*) ''//achar(27)//'[38;2;123;160;93m...completed'//achar(27)//'[0m'
write(6,*) ' '


do cnt_rd=1,n_rdnet
  ! do cnt_rdel=1,rd_net(cnt_rd)%nel
  !     if (associated(rd_net(cnt_rd)%id_pnts(cnt_rdel)%id_pnt)) nullify(rd_net(cnt_rd)%id_pnts(cnt_rdel)%id_pnt)
  ! end do
  deallocate(rd_net(cnt_rd)%id_pnts)  
end do
deallocate(rd_net)
do cnt_rd=1,n_rdpnt
  ! do cnt_rdel=1,size(rd_pt(cnt_rd)%id_neigh)
  !     if (associated(rd_pt(cnt_rd)%id_neigh(cnt_rdel)%id_pnt)) nullify(rd_pt(cnt_rd)%id_neigh(cnt_rdel)%id_pnt)
  ! end do
  deallocate(rd_pt(cnt_rd)%id_neigh)
  ! do cnt_rdel=1,rd_pt(cnt_rd)%nrdl
  !   if (associated(rd_pt(cnt_rd)%id_rdl(cnt_rdel)%id_rl)) nullify(rd_pt(cnt_rd)%id_rdl(cnt_rdel)%id_rl)
  ! end do
  deallocate(rd_pt(cnt_rd)%id_rdl)
end do
deallocate(rd_pt)

call cpu_time(finish_time_tot)
call date_and_time(values = dt_end_tot)

elapsed_time_tot=finish_time_tot-start_time_tot
hours=elapsed_time_tot/sph
minutes=mod(elapsed_time_tot, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m Total elapsed time :', int(hours),'h',int(minutes),'m', &
    seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start_tot(7))+real(dt_start_tot(8))/1000_RSP+real(dt_start_tot(6))*ms+real(dt_start_tot(5))*sph
finish_time=real(dt_end_tot(7))+real(dt_end_tot(8))/1000_RSP+real(dt_end_tot(6))*ms+real(dt_end_tot(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'


write(6,*) ''//achar(27)//'[38;2;123;160;93mRidgelines network terminated!'//achar(27)//'[0m'

end program landmarks

