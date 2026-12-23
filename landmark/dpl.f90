!-----------------------------------------------------------------------------
!
! DPL
!
! The subroutine Downslope Path Legth calculates the legth of the path 
! between each DTM cell and the outflow point even if the basin is 
! endorheic 
!
!-----------------------------------------------------------------------------

subroutine dpl

use pnt_net

implicit none

integer (kind=ISP) :: i_curr, j_curr, i_out, j_out
integer (kind=ISP) :: i_mat, j_mat, n_path
integer (kind=ISP) :: cnt_endo, cnt_pt, cnt_in, cnt_qoi
integer (kind=ISP), pointer :: id_dr, main, in_curr, curr_sub
real (RSP) :: l1, l2

call cpu_time(start_time)
call date_and_time(values = dt_start)
cnt_perc=10

do cnt_endo=1,n_enpt   ! questo ciclo potrebbe essere parallelizzabile
    main => dr_pt(endo_pt(cnt_endo)%id_pnt)%id_ch
    dr_net(main)%id_endo => endo_pt(cnt_endo)%id_eo
    ! downslope length of points belonging to the current channel
    cnt_pt=1
    dr_pt(dr_net(main)%id_pnts(cnt_pt)%id_pnt)%dpl=0_RSP        
    dr_net(main)%n_path=1
    allocate(dr_net(main)%id_path(1))
    dr_net(main)%id_path(1)=dr_net(main)%id_ch      
   
    perc=real(cnt_endo)/real(n_enpt)
    if (floor(perc*100) >= cnt_perc) then   
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if    

end do


do cnt_qoi=1,n_drpt
  id_dr => qoi(cnt_qoi)%id_pnt
  i_curr=dr_pt(id_dr)%i
  j_curr=dr_pt(id_dr)%j
  if  (dr_pt(id_dr)%fldir > 0_ISP) then
      i_curr=dr_pt(id_dr)%i
      j_curr=dr_pt(id_dr)%j       
      i_out=dr_pt( dr_pt(id_dr)%fldir )%i
      j_out=dr_pt( dr_pt(id_dr)%fldir )%j
      l1=dr_pt( dr_pt(id_dr)%fldir )%dpl
      l2=((i_curr-i_out)**2+(j_curr-j_out)**2)**0.5
      dr_pt(id_dr)%dpl=l1+l2*delta_x
      i_mat=i_curr*2-1+(i_out-i_curr)
      j_mat=j_curr*2-1+(j_out-j_curr)  
      mat_id(i_mat,j_mat)%id_pnt => dr_net( dr_pt(id_dr)%id_ch )%id_ch !Is needed in mutual distance to consider only points outside drainage network
      ! if the current point is the first point of the network element, the downslope channel path
      ! have to be stored
      
      in_curr => dr_pt(id_dr)%id_ch
      curr_sub => dr_pt( dr_pt(id_dr)%fldir )%id_ch
      if (dr_net(in_curr)%n_path == 0_ISP) then
        dr_net(in_curr)%n_path=dr_net(curr_sub)%n_path+1     
        n_path=dr_net(in_curr)%n_path
        allocate(dr_net(in_curr)%id_path(n_path))
        dr_net(in_curr)%id_path(1)=dr_net(in_curr)%id_ch        
        do cnt_in=2,n_path        
           dr_net(in_curr)%id_path(cnt_in)=dr_net(curr_sub)%id_path(cnt_in-1)
        end do
        dr_net(in_curr)%id_endo => dr_net(curr_sub)%id_endo
      end if
  end if
  
  perc=real(cnt_qoi)/real(n_drpt)
  if (floor(perc*100) >= cnt_perc) then   
     write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
     cnt_perc=cnt_perc+step       
  end if    

end do

deallocate(qoi)   ! aggiunto 23/07/2025 dopo analisi con valgrind

call cpu_time(finish_time)
call date_and_time(values = dt_end)
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m elapsed time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start(7))+real(dt_start(8))/1000_RSP+real(dt_start(6))*ms+real(dt_start(5))*sph
finish_time=real(dt_end(7))+real(dt_end(8))/1000_RSP+real(dt_end(6))*ms+real(dt_end(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'    


end subroutine dpl