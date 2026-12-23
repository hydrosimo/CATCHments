!-----------------------------------------------------------------------------
!
! Downslope Path Length Saddle Spill
!
! The subroutine Downslope Path Legth calculates the legth of the path 
! between each DTM cell and the outflow point even if the basin is 
! endorheic. This task is carried out after the definition of saddle spill path
!
!-----------------------------------------------------------------------------

subroutine dpl_ss

use pnt_net

implicit none

! INTEGER (kind=ISP) :: cnt_qoi,cnt_in

integer (kind=ISP) :: in_curr, main
integer (kind=ISP) :: cnt_endo, cnt_in, cnt_ph, nin, n_path

interface
  subroutine up_ss(curr)
  use pnt_net
  implicit none
  integer (kind=ISP), intent(in) :: curr
  integer (kind=ISP) :: n_path, cnt_pt, cnt_in, cnt_ph, nin, end_el, in_curr
  integer (kind=ISP),pointer :: id_dr
  real (RSP) :: l1, l2, l3
  end subroutine up_ss
end interface

call cpu_time(start_time)
call date_and_time(values = dt_start)


!WRITE(6,*) 'fifo_q allocated'

do cnt_endo=1,n_enpt
    if (dr_pt( endo_pt(cnt_endo)%id_pnt )%upl /= 0_ISP) then
    if ( associated(dr_net( dr_pt( endo_pt(cnt_endo)%id_pnt )%id_ch )%id_end_pt, dr_pt( endo_pt(cnt_endo)%id_pnt)%id_pnt)) then     
    allocate(fifo_q(dr_pt( endo_pt(cnt_endo)%id_pnt )%A_in))
    cnt_fifo=0_ISP
    pos_fifo=1_ISP
    main=dr_pt(endo_pt(cnt_endo)%id_pnt)%id_ch    
    dr_net(main)%id_endo => endo_pt(cnt_endo)%id_eo   ! SERVE? FORSE NO SI POTREBBE CANCELLARE
    dr_net(main)%n_path=1
    allocate(dr_net(main)%id_path(1))
    dr_net(main)%id_path(1)=dr_net(main)%id_ch
    nin=dr_pt_in(endo_pt(cnt_endo)%id_pnt)%ninf

! WRITE(6,*) '  '
! WRITE(6,*) '---------------'
! WRITE(6,*) 'main,cnt_endo',main,cnt_endo

       do cnt_in=1,nin          
          in_curr=dr_pt_in(endo_pt(cnt_endo)%id_pnt)%inflow(cnt_in)
          if (in_curr /= main) then
            dr_net(in_curr)%n_path=dr_net(main)%n_path+1     
            n_path=dr_net(in_curr)%n_path
            !WRITE(6,*) 'alloca in_curr = ', in_curr            
            allocate(dr_net(in_curr)%id_path(n_path))
            dr_net(in_curr)%id_path(1)=dr_net(in_curr)%id_ch
            do cnt_ph=2,n_path
                !dr_net(in_curr)%id_path(cnt_in)%id_ch => dr_net(curr)%id_path(cnt_in-1)%id_ch
                dr_net(in_curr)%id_path(cnt_ph)=dr_net(main)%id_path(cnt_ph-1)
            end do
          end if
          !call up_recurs_ss(in_curr)   
          cnt_fifo=cnt_fifo+1_ISP
          fifo_q(cnt_fifo)=in_curr
          dr_net(in_curr)%id_ch_out => dr_net(main)%id_ch
          ! WRITE(6,*) 'aggiorno fifi dentro main'          
          ! WRITE(6,*) 'cnt_fifo,fifo_q(cnt_fifo)',cnt_fifo,fifo_q(cnt_fifo)
          !fifo_q(cnt_fifo) => in_curr          
       end do     
   

    
    !do while (associated(fifo_q(cnt_fifo_r)))
    do while (cnt_fifo >= pos_fifo)
      ! WRITE(6,*) ' '
      ! WRITE(6,*) '-.-.-.-.-.-.-.-.-'
      ! WRITE(6,*) 'cnt_fifo,pos_fifo',cnt_fifo,pos_fifo
      call up_ss(fifo_q(pos_fifo))
      pos_fifo=pos_fifo+1_ISP
    end do
    deallocate(fifo_q)
  end if   ! if associated
  end if  ! if upl 

end do

call cpu_time(finish_time)
call date_and_time(values = dt_end)

elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m cpu time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start(7))+real(dt_start(8))/1000_RSP+real(dt_start(6))*ms+real(dt_start(5))*sph
finish_time=real(dt_end(7))+real(dt_end(8))/1000_RSP+real(dt_end(6))*ms+real(dt_end(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'

end subroutine dpl_ss

!-----------------------------------------------------------------------------
subroutine up_ss(curr)

use pnt_net

implicit none

integer (kind=ISP), intent(in) :: curr
integer (kind=ISP) :: n_path, cnt_pt, cnt_in, cnt_ph, nin, end_el, in_curr
integer (kind=ISP),pointer :: id_dr
real (RSP) :: l1, l2, l3

end_el=dr_net(curr)%nel
do cnt_pt=dr_net(curr)%nel-1,1,-1         
    id_dr => dr_net(curr)%id_pnts(cnt_pt)%id_pnt
    l1=dr_net(curr)%length
    l2=dr_pt(id_dr)%upl
    l3=dr_pt(dr_net(curr)%id_pnts(end_el)%id_pnt)%dpl
    dr_pt(id_dr)%dpl=l1-l2+l3 
    nin=dr_pt_in(id_dr)%ninf

    ! WRITE(6,*)
    ! WRITE(6,*) '-------------------'
    ! WRITE(6,*) 'curr = ',curr
    ! WRITE(6,*) 'id_dr = ',id_dr

    if (nin > 1) then
       do cnt_in=1,nin  
          in_curr=dr_pt_in(id_dr)%inflow(cnt_in)
          if (in_curr /= curr) then
            dr_net(in_curr)%n_path=dr_net(curr)%n_path+1     
            n_path=dr_net(in_curr)%n_path 
            if (allocated(dr_net(in_curr)%id_path(n_path))) then
              write(6,*) 'dr_net(in_curr)%id_path(n_path) already allocated'
              write(6,*) 'number of dr_net = ',in_curr
              write(6,*) 'number of elements = ',n_path
              write(6,*) 'current point = ',id_dr
              !WRITE(6,*) 'i,j',dr_pt(id_dr)%i,dr_pt(id_dr)%j
              !WRITE(6,*) 'alloca in_curr dentro sub = ', in_curr   
              !stop
            else
               allocate(dr_net(in_curr)%id_path(n_path))     
            end if
            dr_net(in_curr)%id_path(1)=dr_net(in_curr)%id_ch
            do cnt_ph=2,n_path
                dr_net(in_curr)%id_path(cnt_ph)=dr_net(curr)%id_path(cnt_ph-1)
            end do
            !call up_recurs_ss(in_curr)
            cnt_fifo=cnt_fifo+1_ISP
            fifo_q(cnt_fifo)=in_curr
            dr_net(in_curr)%id_ch_out => dr_net(curr)%id_ch  
            !WRITE(6,*) 'aggiorno fifo dentro sub'          
            !WRITE(6,*) 'cnt_fifo,fifo_q(cnt_fifo)',cnt_fifo,fifo_q(cnt_fifo)
          end if          
       end do
    end if
end do   

end subroutine up_ss
