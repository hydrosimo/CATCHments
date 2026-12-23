!-----------------------------------------------------------------------------
!
! SLOPELINE
!
! The subroutine SLOPELINE calculates the drainage directions with D8-LTD
! method and defines slopelines
! Length choice
!-----------------------------------------------------------------------------

subroutine slopeline

use pnt_net

implicit none

integer (kind=ISP) :: cnt_in, cnt_el, cnt_qoi, cnt_jun, i_max
integer (kind=ISP), pointer :: id_out, curr_ch
integer (kind=ISP) :: i_curr, j_curr, i_out, j_out
integer (kind=ISP) :: cnt_taop,ndfl
integer (kind=ISP) :: inet=0, ie=0
integer (kind=ISP), pointer :: id_up_max, id_main, id_in, id_dr
real (kind=RSP) :: l_com(8), l_max
real (kind=RSP) ::  sumdev

call cpu_time(start_time)
call date_and_time(values = dt_start)
cnt_perc=10

allocate(dr_net(n_drpt))
allocate(endo_pt(n_drpt))


! elevations of DTM cells stored in dr_pt are evaluated in descending order
do cnt_qoi=n_drpt,1,-1  

    id_dr => qoi(cnt_qoi)%id_pnt
    i_curr=dr_pt(id_dr)%i
    j_curr=dr_pt(id_dr)%j

    ! drainage network
    if (dr_pt(id_dr)%ninf > 0_ISP) then
        ! channel points
        ! all upslope points are already considered
        l_com=dr_pt_out(id_dr)%Linflow
        l_max=maxval(l_com,1)
        i_max=maxloc(l_com,1)
        dr_pt(id_dr)%upl=l_max
        dr_pt_out(id_dr)%sumdev=dr_pt_out(id_dr)%Sinflow(i_max)
        id_up_max => dr_pt_out(id_dr)%inflow(i_max)%id_pnt  ! id of the point with maximum upslope length
        dr_pt(id_dr)%id_ch => dr_pt(id_up_max)%id_ch
        id_main => dr_pt(id_dr)%id_ch                       
        do cnt_in=1,dr_pt(id_dr)%ninf
            id_in => dr_pt_out(id_dr)%inflow(cnt_in)%id_pnt          
            curr_ch => dr_pt(id_in)%id_ch             
            !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
            allocate(taop(dr_net(curr_ch)%nel))
            do cnt_taop=1,dr_net(curr_ch)%nel
                taop(cnt_taop)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt
            end do
            dr_net(curr_ch)%nel=dr_net(curr_ch)%nel+1
            cnt_el=dr_net(curr_ch)%nel                                                            
            deallocate(dr_net(curr_ch)%id_pnts)
            allocate(dr_net(curr_ch)%id_pnts(cnt_el))
            do cnt_taop=1,cnt_el-1           
                dr_net(curr_ch)%id_pnts(cnt_taop)%id_pnt => taop(cnt_taop)%id_pnt  
            end do          
            deallocate(taop) 
            !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.          
            dr_net(curr_ch)%id_pnts(cnt_el)%id_pnt => mat_id(i_curr*2-1,j_curr*2-1)%id_pnt          
            dr_net(curr_ch)%length=dr_pt_out(id_dr)%Linflow(cnt_in)
            dr_net(curr_ch)%id_ch_out => dr_pt(id_dr)%id_ch
            dr_net(curr_ch)%id_end_pt => dr_pt(id_dr)%id_pnt ! id of the end point
                                    
            if (curr_ch /= id_main) then               
                ! Add triburaties index to main channel
                !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.               
                if (dr_net(id_main)%n_jun == 0) then
                    dr_net(id_main)%n_jun=dr_net(id_main)%n_jun+1
                    cnt_jun=dr_net(id_main)%n_jun
                    allocate(dr_net(id_main)%id_in(cnt_jun))
                else
                    dr_net(id_main)%n_jun=dr_net(id_main)%n_jun+1
                    cnt_jun=dr_net(id_main)%n_jun
                    allocate(taop_ch(cnt_jun-1))
                    do cnt_taop=1,cnt_jun-1
                       taop_ch(cnt_taop)%id_ch => dr_net(id_main)%id_in(cnt_taop)%id_ch
                    end do
                    deallocate(dr_net(id_main)%id_in)
                    allocate(dr_net(id_main)%id_in(cnt_jun))
                    do cnt_taop=1,cnt_jun-1
                        dr_net(id_main)%id_in(cnt_taop)%id_ch => taop_ch(cnt_taop)%id_ch
                    end do 
                    deallocate(taop_ch)
                end if
                !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.               
                dr_net(id_main)%id_in(cnt_jun)%id_ch => curr_ch               
            end if
        end do
    else  ! (dr_pt(is)%ninf == 0)
        ! channel head
        ! new element (channel) in drainage network        
        inet=inet+1
        dr_net(inet)%id_ch=inet
        dr_pt(id_dr)%id_ch => dr_net(inet)%id_ch        
        dr_net(inet)%nel=1                        
        allocate(dr_net(inet)%id_pnts(1))
        dr_net(inet)%id_pnts(1)%id_pnt => mat_id(i_curr*2-1,j_curr*2-1)%id_pnt
        dr_net(inet)%id_start_pt => id_dr  ! id of the start point
        ! for the other cases they will be reassigned
        dr_net(inet)%id_end_pt => id_dr ! id of the end point
        dr_net(inet)%length=0
        dr_net(inet)%id_ch_out => dr_net(inet)%id_ch ! first assignement
        dr_net(inet)%n_jun=0
        dr_net(inet)%hso=0_ISP  
    end if
    
    ! drainage point        
    call D8_LTD(id_dr,sumdev,i_out,j_out,ndfl)
    
    if (i_out > 0_ISP .and. j_out > 0_ISP) then
        id_out => mat_id(i_out*2-1,j_out*2-1)%id_pnt   ! id of the point pointed by the current point
        dr_pt(id_dr)%fldir => id_out
        nullify(dr_pt(id_dr)%fldir_ss)
        if (dr_pt(id_out)%ninf == 0) then
            dr_pt(id_out)%ninf=dr_pt(id_out)%ninf+1
            allocate(dr_pt_out(id_out)%inflow(1_ISP))
        else
            allocate(taop(dr_pt(id_out)%ninf))
            do cnt_taop=1,dr_pt(id_out)%ninf
                taop(cnt_taop)%id_pnt => dr_pt_out(id_out)%inflow(cnt_taop)%id_pnt
            end do
            dr_pt(id_out)%ninf=dr_pt(id_out)%ninf+1
            deallocate(dr_pt_out(id_out)%inflow)
            allocate(dr_pt_out(id_out)%inflow(dr_pt(id_out)%ninf))
            do cnt_taop=1,dr_pt(id_out)%ninf-1
               dr_pt_out(id_out)%inflow(cnt_taop)%id_pnt => taop(cnt_taop)%id_pnt
            end do
            deallocate(taop) 
        end if
        dr_pt_out(id_out)%inflow(dr_pt(id_out)%ninf)%id_pnt => mat_id(i_curr*2-1,j_curr*2-1)%id_pnt   
        dr_pt_out(id_out)%Linflow(dr_pt(id_out)%ninf)=dr_pt(id_dr)%upl+sqrt(((i_curr-i_out)*delta_x)**2+ &
            ((j_curr-j_out)*delta_y)**2)
        dr_pt_out(id_out)%Sinflow(dr_pt(id_out)%ninf)=sumdev        
        
    else
        ! outflow or low points of edorheic basins
        ie=ie+1;
        dr_pt(id_dr)%id_endo=ie
        endo_pt(ie)%id_eo => dr_pt(id_dr)%id_endo   
        endo_pt(ie)%id_pnt => dr_pt(id_dr)%id_pnt 
        endo_pt(ie)%bas_type=ndfl
    end if  
    
    perc=real(cnt_qoi)/real(n_drpt)
    if (floor(perc*100) >= cnt_perc) then   
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

! ciclo do aggiunto il 23/07/2025 dopo verifica con valgrind
do cnt_el=1,size(dr_pt_out)
   if (associated(dr_pt_out(cnt_el)%inflow)) deallocate(dr_pt_out(cnt_el)%inflow)
end do
deallocate(dr_pt_out)

n_drnet=inet
write(6,*) 'n_drnet, size(dr_net) = ', n_drnet,size(dr_net)


if (n_drnet < size(dr_net)) then   
   write(6,*) ' '
   write(6,*) 'n_drnet, size(dr_net) = ', n_drnet,size(dr_net)
   write(6,*) 'the number of dr_net elements are less then allocated'   
   
   allocate(tmp_net(n_drnet)) ! numero effettivo di elementi in dr_net
   do cnt_qoi=1,n_drnet
      tmp_net(cnt_qoi)%id_ch=dr_net(cnt_qoi)%id_ch
      tmp_net(cnt_qoi)%nel=dr_net(cnt_qoi)%nel
      allocate(tmp_net(cnt_qoi)%id_pnts(tmp_net(cnt_qoi)%nel))
      do cnt_el=1,tmp_net(cnt_qoi)%nel
        tmp_net(cnt_qoi)%id_pnts(cnt_el)%id_pnt => dr_net(cnt_qoi)%id_pnts(cnt_el)%id_pnt
      end do
      deallocate(dr_net(cnt_qoi)%id_pnts)   ! aggiunto il 25/07/2025 dopo verifica con valgrind
      tmp_net(cnt_qoi)%id_start_pt => dr_net(cnt_qoi)%id_start_pt
    end do     ! PERCHé é DIVISO IN DUE CICLI DO?
    do cnt_qoi=1,n_drnet
      tmp_net(cnt_qoi)%id_end_pt => dr_net(cnt_qoi)%id_end_pt
      tmp_net(cnt_qoi)%length=dr_net(cnt_qoi)%length
      tmp_net(cnt_qoi)%id_ch_out => tmp_net( dr_net(cnt_qoi)%id_ch_out )%id_ch
      tmp_net(cnt_qoi)%n_jun=dr_net(cnt_qoi)%n_jun
      allocate(tmp_net(cnt_qoi)%id_in(tmp_net(cnt_qoi)%n_jun))
      do cnt_el=1,tmp_net(cnt_qoi)%n_jun
        tmp_net(cnt_qoi)%id_in(cnt_el)%id_ch => tmp_net( dr_net(cnt_qoi)%id_in(cnt_el)%id_ch )%id_ch
      end do
      if (associated(dr_net(cnt_qoi)%id_in)) deallocate(dr_net(cnt_qoi)%id_in)   ! aggiunto il 25/07/2025 dopo verifica con valgrind
   end do   

   deallocate(dr_net)
   allocate(dr_net(n_drnet))   

   do cnt_qoi=1,n_drnet
      dr_net(cnt_qoi)%id_ch=tmp_net(cnt_qoi)%id_ch
      dr_net(cnt_qoi)%nel=tmp_net(cnt_qoi)%nel   
      allocate(dr_net(cnt_qoi)%id_pnts(dr_net(cnt_qoi)%nel))
      do cnt_el=1,dr_net(cnt_qoi)%nel-1
         dr_net(cnt_qoi)%id_pnts(cnt_el)%id_pnt => tmp_net(cnt_qoi)%id_pnts(cnt_el)%id_pnt
         dr_pt(dr_net(cnt_qoi)%id_pnts(cnt_el)%id_pnt)%id_ch => dr_net(cnt_qoi)%id_ch
      end do
      dr_net(cnt_qoi)%id_pnts( dr_net(cnt_qoi)%nel )%id_pnt => tmp_net(cnt_qoi)%id_pnts( dr_net(cnt_qoi)%nel )%id_pnt
      deallocate(tmp_net(cnt_qoi)%id_pnts)  ! aggiunto il 23/07/2025 dopo verifica con valgrind
    end do
    do cnt_qoi=1,n_drnet
      dr_net(cnt_qoi)%id_start_pt => tmp_net(cnt_qoi)%id_start_pt
      dr_net(cnt_qoi)%id_end_pt => tmp_net(cnt_qoi)%id_end_pt
      dr_net(cnt_qoi)%length=tmp_net(cnt_qoi)%length
      dr_net(cnt_qoi)%id_ch_out => dr_net( tmp_net(cnt_qoi)%id_ch_out )%id_ch
      dr_net(cnt_qoi)%n_jun=tmp_net(cnt_qoi)%n_jun
      allocate(dr_net(cnt_qoi)%id_in(dr_net(cnt_qoi)%n_jun))
      do cnt_el=1,dr_net(cnt_qoi)%n_jun
        dr_net(cnt_qoi)%id_in(cnt_el)%id_ch => dr_net( tmp_net(cnt_qoi)%id_in(cnt_el)%id_ch )%id_ch
      end do
      deallocate(tmp_net(cnt_qoi)%id_in)   ! aggiunto il 23/07/2025 dopo verifica con valgrind
      if (dr_net(cnt_qoi)%id_ch_out == dr_net(cnt_qoi)%id_ch) then
        dr_pt(dr_net(cnt_qoi)%id_pnts(dr_net(cnt_qoi)%nel)%id_pnt)%id_ch => dr_net(cnt_qoi)%id_ch
      end if
      dr_net(inet)%n_path=0
     
   end do 
   deallocate(tmp_net)   
   write(6,*) 'new dr_net size', size(dr_net)
   write(6,*) ' '
end if

n_enpt=ie


if (n_enpt < size(endo_pt)) then 
   write(6,*) ' '
   write(6,*) 'n_enpt, size(endo_pt) = ', n_enpt, size(endo_pt)
   write(6,*) 'the number of endo_pt elements are less then allocated'
   allocate(tmp_endo(n_enpt)) ! numero effettivo di elementi in dr_net
   do ie=1,n_enpt
      tmp_endo(ie)%id_eo => endo_pt(ie)%id_eo
      tmp_endo(ie)%id_pnt => endo_pt(ie)%id_pnt
      tmp_endo(ie)%bas_type=endo_pt(ie)%bas_type
   end do
   deallocate(endo_pt)
   allocate(endo_pt(n_enpt))
   do ie=1,n_enpt
      endo_pt(ie)%id_eo => tmp_endo(ie)%id_eo
      endo_pt(ie)%id_pnt => tmp_endo(ie)%id_pnt
      endo_pt(ie)%bas_type=tmp_endo(ie)%bas_type
      endo_pt(ie)%nsaddle=0_ISP
   end do
   deallocate(tmp_endo)  ! aggiunto il 23/07/2025 dopo analisi di valgrind
   write(6,*) 'new endo_pt size', size(endo_pt)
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

end subroutine slopeline
