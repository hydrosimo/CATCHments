!-----------------------------------------------------------------------------
!
! Mutual Distance
!
! The subroutine Mutual distance for each ridge point calculates the mutual
! distance (called REJUNCTION PATH in the paper) between the two neighbor 
! drainage points
!
!-----------------------------------------------------------------------------

subroutine mutual_dist

use pnt_net

implicit none

integer (kind=ISP) :: id_eo1, id_eo2
integer (kind=ISP) :: rr, cr, cnt_rdpt, id_max
integer (kind=ISP), pointer :: pos1, pos2, pos3, pos4
real (kind=RSP) :: mtldst, mtldst12, mtldst34
real (kind=RSP), dimension(2) :: mtldst_ar

interface
  subroutine md(pos1,pos2,mutdist)
  use pnt_net
  implicit none
  integer (kind=ISP), pointer, intent(in) :: pos1, pos2
  real (kind=RSP), intent(out) :: mutdist
  end subroutine md
end interface

call cpu_time(start_time)
call date_and_time(values = dt_start)

cnt_rdpt=0_ISP
allocate(rd_pt(2*N*2*M))
write(6,*) ' '
write(6,*) '2*N*2*M, size(rd_pt) = ', 2*N*2*M, size(rd_pt, kind=IEP)

!cardinal direction vertical
!  o    drainage point (rr-1,cr)
!  +    ridge point  (rr,cr)
!  o    drainage point (rr+1,cr)
!
do rr=2,N*2-1,2   ! row ridge
    do cr=1,M*2-1,2   ! column ridge
        if (.not.associated(mat_id(rr,cr)%id_pnt)) then                       
            if (associated(mat_id(rr-1,cr)%id_pnt) .and. associated(mat_id(rr+1,cr)%id_pnt)) then
               pos1 => mat_id(rr-1,cr)%id_pnt
               pos2 => mat_id(rr+1,cr)%id_pnt
               ! if (dr_pt(pos1)%Z < 0 .or. dr_pt(pos2)%Z < 0) then                
                if (dr_pt(pos1)%Z < -10 .or. dr_pt(pos2)%Z < -10) then                
                   continue
               else            
                   call md(pos1,pos2,mtldst)   
                   cnt_rdpt=cnt_rdpt+1                   
                   rd_pt(cnt_rdpt)%i=rr
                   rd_pt(cnt_rdpt)%j=cr
                   rd_pt(cnt_rdpt)%Z=maxval((/dr_pt(pos1)%Z, dr_pt(pos2)%Z/))
                   rd_pt(cnt_rdpt)%id_pnt=cnt_rdpt
                   mat_id(rr,cr)%id_pnt => rd_pt(cnt_rdpt)%id_pnt
                   rd_pt(cnt_rdpt)%md=mtldst
                   nullify(rd_pt(cnt_rdpt)%id_sdl)
                   id_eo1=dr_net(dr_pt(pos1)%id_ch)%id_endo
                   id_eo2=dr_net(dr_pt(pos2)%id_ch)%id_endo
                   if (id_eo1 <= id_eo2) then
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos1)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos2)%id_pnt
                   else
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos2)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos1)%id_pnt
                   end if   
                   rd_pt(cnt_rdpt)%nen=0_ISP                                                
               end if
            end if
        end if
    end do
end do

!cardinal direction horizontal
! drainage point (rr-1,cr)
! |  /ridge point  (rr,cr)
!
! o + o
!
!      \drainage point (rr+1,cr)
!
do rr=1,N*2-1,2   ! row ridge
    do cr=2,M*2-1,2   ! column ridge    
        if (.not.associated(mat_id(rr,cr)%id_pnt)) then
            if (associated(mat_id(rr,cr-1)%id_pnt) .and. associated(mat_id(rr,cr+1)%id_pnt)) then
              pos1 => mat_id(rr,cr-1)%id_pnt
              pos2 => mat_id(rr,cr+1)%id_pnt
              ! if (dr_pt(pos1)%Z < 0 .or. dr_pt(pos2)%Z < 0) then
              if (dr_pt(pos1)%Z < -10 .or. dr_pt(pos2)%Z < -10) then   
                continue             
              else
                call md(pos1,pos2,mtldst)                
                cnt_rdpt=cnt_rdpt+1                
                rd_pt(cnt_rdpt)%i=rr
                rd_pt(cnt_rdpt)%j=cr
                rd_pt(cnt_rdpt)%Z=maxval((/dr_pt(pos1)%Z, dr_pt(pos2)%Z/))
                rd_pt(cnt_rdpt)%id_pnt=cnt_rdpt
                mat_id(rr,cr)%id_pnt => rd_pt(cnt_rdpt)%id_pnt
                rd_pt(cnt_rdpt)%md=mtldst
                nullify(rd_pt(cnt_rdpt)%id_sdl)
                id_eo1=dr_net(dr_pt(pos1)%id_ch)%id_endo
                id_eo2=dr_net(dr_pt(pos2)%id_ch)%id_endo
                if (id_eo1 <= id_eo2) then
                   rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos1)%id_pnt
                   rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos2)%id_pnt
                else
                   rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos2)%id_pnt
                   rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos1)%id_pnt
                end if                                   
                rd_pt(cnt_rdpt)%nen=0_ISP
              end if
            end if
        end if
    end do
end do

!diagonal directions 
! drainage point (rr-1,cr)
! |  /ridge point  (rr,cr)
! o   o
!   + 
! o   o
!      \drainage point (rr+1,cr)
!
do rr=2,N*2-2,2   ! row ridge
    do cr=2,M*2-2,2   ! column ridge   
        if (.not.associated(mat_id(rr,cr)%id_pnt)) then
            if (associated(mat_id(rr-1,cr-1)%id_pnt) .and. associated(mat_id(rr+1,cr+1)%id_pnt) .and. & 
                 associated(mat_id(rr+1,cr-1)%id_pnt) .and. associated(mat_id(rr-1,cr+1)%id_pnt) ) then           
              pos1 => mat_id(rr-1,cr-1)%id_pnt
              pos2 => mat_id(rr+1,cr+1)%id_pnt
              pos3 => mat_id(rr+1,cr-1)%id_pnt
              pos4 => mat_id(rr-1,cr+1)%id_pnt
              ! if (dr_pt(pos1)%Z < 0 .or. dr_pt(pos2)%Z < 0 .or. dr_pt(pos3)%Z < 0 .or. dr_pt(pos4)%Z < 0) then
              if (dr_pt(pos1)%Z < -10 .or. dr_pt(pos2)%Z < -10 .or. dr_pt(pos3)%Z < -10 .or. dr_pt(pos4)%Z < -10) then
                continue
              else
                call md(pos1,pos2,mtldst12) 
                call md(pos1,pos2,mtldst34) 
                cnt_rdpt=cnt_rdpt+1
                rd_pt(cnt_rdpt)%i=rr
                rd_pt(cnt_rdpt)%j=cr
                rd_pt(cnt_rdpt)%Z=maxval((/dr_pt(pos1)%Z, dr_pt(pos2)%Z, dr_pt(pos3)%Z, dr_pt(pos4)%Z/))
                rd_pt(cnt_rdpt)%id_pnt=cnt_rdpt 
                mat_id(rr,cr)%id_pnt => rd_pt(cnt_rdpt)%id_pnt
                mtldst_ar=(/mtldst12, mtldst34/)
                rd_pt(cnt_rdpt)%md=maxval(mtldst_ar)
                nullify(rd_pt(cnt_rdpt)%id_sdl)
                id_max=maxloc(mtldst_ar,1)              
                if (id_max ==1) then
                   id_eo1=dr_net(dr_pt(pos1)%id_ch)%id_endo
                   id_eo2=dr_net(dr_pt(pos2)%id_ch)%id_endo
                   if (id_eo1 <= id_eo2) then
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos1)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos2)%id_pnt
                   else
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos2)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos1)%id_pnt
                   end if 
                else
                   id_eo1=dr_net(dr_pt(pos1)%id_ch)%id_endo
                   id_eo2=dr_net(dr_pt(pos2)%id_ch)%id_endo
                   if (id_eo1 <= id_eo2) then
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos1)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos2)%id_pnt
                   else
                      rd_pt(cnt_rdpt)%id_drpt1 => dr_pt(pos2)%id_pnt
                      rd_pt(cnt_rdpt)%id_drpt2 => dr_pt(pos1)%id_pnt
                   end if                     
                end if
                rd_pt(cnt_rdpt)%nen=0_ISP
              end if
            end if
        end if        
    end do 
end do

n_rdpnt=cnt_rdpt

write(6,*) ' '
write(6,*) 'n_rdpnt, size(rd_pt) = ', n_rdpnt, size(rd_pt, kind=IEP)
if (n_rdpnt < size(rd_pt)) then   
   write(6,*) 'the number of rd_pt elements are less then allocated'
end if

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


end subroutine mutual_dist


!-------------------------------------------------------------------

subroutine md(pos1,pos2,mutdist)

use pnt_net

implicit none

integer (kind=ISP),pointer, intent(in) :: pos1, pos2
real (kind=RSP), intent(out) :: mutdist

integer (kind=ISP) :: curr_cnt1, curr_cnt2, cnt_path
integer (kind=ISP) :: jun1, jun2
integer (kind=ISP) :: min_n_pth, n_path1, n_path2, n_com
integer (kind=ISP), pointer :: curr_ch1, curr_ch2

curr_ch1 => dr_pt(pos1)%id_ch   
curr_ch2 => dr_pt(pos2)%id_ch   
n_path1=dr_net(curr_ch1)%n_path
n_path2=dr_net(curr_ch2)%n_path
min_n_pth=minval((/n_path1, n_path2/))

n_com=0  ! number of channels belonging to both path

do cnt_path=min_n_pth,1,-1
   curr_cnt1=cnt_path+n_path1-min_n_pth
   curr_cnt2=cnt_path+n_path2-min_n_pth
   if (dr_net(curr_ch1)%id_path(curr_cnt1) == dr_net(curr_ch2)%id_path(curr_cnt2)) n_com=n_com+1
end do

if (n_com == 0) then
    ! the two points belongs to different basins    
    mutdist=10e10
else
    if (n_path1 == n_path2 .and. &        
       dr_net(curr_ch1)%id_path(1) == dr_net(curr_ch2)%id_path(1)) then    
       ! both points belogns to the same stream
       mutdist=abs(dr_pt(pos1)%upl-dr_pt(pos2)%upl)
    else
        if (n_path1-n_com > 0_ISP .and. n_path2-n_com > 0_ISP) then
            jun1=dr_net(dr_net(curr_ch1)%id_path(n_path1-n_com))%id_end_pt;  ! id of the first point of the path #1 belonging to the same path after the rejunction
            jun2=dr_net(dr_net(curr_ch2)%id_path(n_path2-n_com))%id_end_pt ! id of the first point of the path #2 belonging to the same path after the rejunction
        else
           ! the two points belongs to the same basin
           if (n_path1 == min_n_pth .and. n_path1 /= n_path2) then
               jun1=pos1
           else
               jun1=dr_net(dr_net(curr_ch1)%id_path(n_path1-n_com))%id_end_pt;  ! id del primo punto del percorso 1 appartenente allo stream comune
           end if
           if (n_path2 == min_n_pth .and. n_path1 /= n_path2) then
               jun2=pos2
           else
               jun2=dr_net(dr_net(curr_ch2)%id_path(n_path2-n_com))%id_end_pt ! id del primo punto del percorso 2 appartenente allo stream comune
            end if
        end if        
        mutdist=dr_pt(pos1)%dpl+dr_pt(pos2)%dpl-2*minval((/dr_pt(jun1)%dpl, dr_pt(jun2)%dpl/))
    end if
endif


end subroutine md
