!-----------------------------------------------------------------------------
!
! ENDOrheic basins DELineation
!
!
!-----------------------------------------------------------------------------
subroutine endo_del

use pnt_net

implicit none 

integer (kind=ISP) :: id_eo1, id_eo2, cnt_rdpt, sdl_mem, cnt_sdl


call cpu_time(start_time)
call date_and_time(values = dt_start)
cnt_perc=10

allocate(sdl_pt(n_rdpnt))

cnt_sdl=0_ISP
do cnt_rdpt=1,n_rdpnt
    if (rd_pt(cnt_rdpt)%md == 10e10) then
        id_eo1=dr_net(dr_pt(rd_pt(cnt_rdpt)%id_drpt1)%id_ch)%id_endo
        id_eo2=dr_net(dr_pt(rd_pt(cnt_rdpt)%id_drpt2)%id_ch)%id_endo
        sdl_mem=1_ISP        
        call find_saddle(cnt_rdpt,id_eo1,id_eo2,sdl_mem,cnt_sdl)        
        sdl_mem=0_ISP
        call find_saddle(cnt_rdpt,id_eo2,id_eo1,sdl_mem,cnt_sdl)         
    end if 

    perc=real(cnt_rdpt)/real(n_rdpnt)
    if (floor(perc*100) >= cnt_perc) then   
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

n_sdlpt=cnt_sdl

if (n_sdlpt < size(sdl_pt)) then 
   write(6,*) ' '
   write(6,*) 'n_sdlpt size(sdl_pt) = ', n_sdlpt, size(sdl_pt)
   write(6,*) 'the number of sdl_pt elements are less then allocated'
   allocate(tmp_sdl(n_sdlpt))
   do cnt_sdl=1,n_sdlpt
      tmp_sdl(cnt_sdl)%id_pnt=sdl_pt(cnt_sdl)%id_pnt
      tmp_sdl(cnt_sdl)%id_rdpt => sdl_pt(cnt_sdl)%id_rdpt
   end do
   deallocate(sdl_pt)
   allocate(sdl_pt(n_sdlpt))
   do cnt_sdl=1,n_sdlpt
      sdl_pt(cnt_sdl)%id_pnt=tmp_sdl(cnt_sdl)%id_pnt
      sdl_pt(cnt_sdl)%id_rdpt => tmp_sdl(cnt_sdl)%id_rdpt      
      rd_pt(sdl_pt(cnt_sdl)%id_rdpt)%id_sdl => sdl_pt(cnt_sdl)%id_pnt
      sdl_pt(cnt_sdl)%id_rdpt2=0_ISP
      nullify(sdl_pt(cnt_sdl)%id_cis_endo)
      nullify(sdl_pt(cnt_sdl)%id_trans_out)
   end do
   deallocate(tmp_sdl)

   write(6,*) 'new sdl_pt size', size(sdl_pt)
   write(6,*) ' '
end if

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
     
end subroutine endo_del

!-----------------------------------------------------------------------------
!
! FIND minimum SADDLE point for each ridge separating two endorheic basins
!
!-----------------------------------------------------------------------------
subroutine find_saddle(cnt_rdpt,id_cis,id_trans,sdl_mem,cnt_sdl)

use pnt_net

implicit none 

integer (kind=ISP), intent(in) :: cnt_rdpt, id_cis, id_trans, sdl_mem
integer (kind=ISP), intent(inout) :: cnt_sdl
integer (kind=ISP) :: flag, cnt_tmp, cnt_en_sdl
integer (kind=ISP), pointer :: curr_sdl
integer (kind=ISP), dimension(:), allocatable :: arr_tmp

if (endo_pt(id_cis)%nsaddle == 0_ISP) then
   allocate(endo_pt(id_cis)%beyo_sad(1))
   allocate(endo_pt(id_cis)%idms(1))
   endo_pt(id_cis)%nsaddle=1_ISP
   endo_pt(id_cis)%beyo_sad(1_ISP)=id_trans  ! id endo other side of the saddle
   endo_pt(id_cis)%idms(1)=cnt_rdpt ! id of rd_pt that is also the min saddle 
   
   
   ! New saddle point 
   if (sdl_mem == 1_ISP) then
      cnt_sdl=cnt_sdl+1
      sdl_pt(cnt_sdl)%id_pnt=cnt_sdl  ! SE SERVE SI SCOMMENTA e si aggiorna il type
      sdl_pt(cnt_sdl)%id_rdpt => rd_pt(cnt_rdpt)%id_pnt
      rd_pt(cnt_rdpt)%id_sdl => sdl_pt(cnt_sdl)%id_pnt
      sdl_pt(cnt_sdl)%id_rdpt2=0_ISP
      nullify(sdl_pt(cnt_sdl)%id_cis_endo)
      nullify(sdl_pt(cnt_sdl)%id_trans_out)
   end if
   
else
   flag=0                   
   do cnt_en_sdl=1,endo_pt(id_cis)%nsaddle
      if (endo_pt(id_cis)%beyo_sad(cnt_en_sdl) == id_trans) then             
        ! already stored a saddle point between the two current endorheic basins
        flag=1
        ! it verify if the current is lower then the stored        
        if ( rd_pt(cnt_rdpt)%Z < rd_pt(endo_pt(id_cis)%idms(cnt_en_sdl))%Z ) then
           if (sdl_mem == 1_ISP)then
              rd_pt(cnt_rdpt)%id_sdl => rd_pt(endo_pt(id_cis)%idms(cnt_en_sdl))%id_sdl              
              nullify(rd_pt(endo_pt(id_cis)%idms(cnt_en_sdl))%id_sdl)
              endo_pt(id_cis)%idms(cnt_en_sdl)=cnt_rdpt                   
              ! saddle point
              curr_sdl => rd_pt(cnt_rdpt)%id_sdl
              sdl_pt(curr_sdl)%id_rdpt => rd_pt(cnt_rdpt)%id_pnt                                
              flag=1
           else
              endo_pt(id_cis)%idms(cnt_en_sdl)=cnt_rdpt
              flag=1     
           end if
        end if
      end if
   end do
   if (flag == 0) then
      ! No saddle point between the two current endorheic basins already stored
      ! Add a new saddle point
      endo_pt(id_cis)%nsaddle=endo_pt(id_cis)%nsaddle+1
      allocate(arr_tmp(endo_pt(id_cis)%nsaddle))
      arr_tmp=endo_pt(id_cis)%beyo_sad
      deallocate(endo_pt(id_cis)%beyo_sad)                      
      allocate(endo_pt(id_cis)%beyo_sad(endo_pt(id_cis)%nsaddle))
      endo_pt(id_cis)%beyo_sad(1:endo_pt(id_cis)%nsaddle-1)=arr_tmp
      endo_pt(id_cis)%beyo_sad(endo_pt(id_cis)%nsaddle)=id_trans  ! id endo other side of the saddle
      arr_tmp=endo_pt(id_cis)%idms                      
      deallocate(endo_pt(id_cis)%idms)
      allocate(endo_pt(id_cis)%idms(endo_pt(id_cis)%nsaddle))
      do cnt_tmp=1,endo_pt(id_cis)%nsaddle-1
        endo_pt(id_cis)%idms(cnt_tmp)=arr_tmp(cnt_tmp)
      end do  
      endo_pt(id_cis)%idms(endo_pt(id_cis)%nsaddle)=cnt_rdpt ! id of rd_pt that is also the min saddle
      deallocate(arr_tmp) 
      
      ! New saddle point 
      if (sdl_mem == 1_ISP) then
         cnt_sdl=cnt_sdl+1
         sdl_pt(cnt_sdl)%id_pnt=cnt_sdl   ! SE SERVE SI SCOMMENTA e si aggiorna il type
         rd_pt(cnt_rdpt)%id_sdl => sdl_pt(cnt_sdl)%id_pnt
         sdl_pt(cnt_sdl)%id_rdpt => rd_pt(cnt_rdpt)%id_pnt 
      end if   
   end if
end if

end subroutine find_saddle
