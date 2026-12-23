!-----------------------------------------------------------------------------
!
! RIDGE HIERARCHIZATION
!
! The subroutine RIDGE HIERarchization define an ordered ridge network
! where the main rdigelines starts from lower and end to
! higher ridges points
!
!-----------------------------------------------------------------------------

subroutine ridge_hier

use pnt_net

implicit none

integer (kind=ISP) :: cnt_qoi, curr_pt_nen, cnt_rdpt, flag, flag_back
integer (kind=ISP), pointer :: id_nxpt_first, id_nexpt_new

interface
  subroutine qsort_pt(nel,arr,brr)
  use pnt_net
  implicit none
  integer(IEP) nel
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  end subroutine qsort_pt
end interface

interface
  subroutine rdl_trace(id_rd,id_nxpt,flag_new)
  use pnt_net
  implicit none
  integer (kind=ISP) :: cnt_el, cnt_tmp, curr_pt_nen, cnt_taop, cnt_pt   
  integer (kind=ISP) :: i_start, j_start, i_end, j_end
  integer (kind=ISP) :: n_down, n_down1, n_down2, flg_switch
  integer (kind=ISP) :: nrdpt_down, nrdpt_down1, nrdpt_down2
  integer (kind=ISP) :: prev_rdpt, max_Astart, mem_junc
  integer (kind=ISP), intent(in), pointer :: id_rd
  integer (kind=ISP), intent(out), pointer :: id_nxpt
  integer (kind=ISP), intent(out) :: flag_new
  integer (kind=ISP), pointer :: id_mz, id_mrl, id_crl
  real (kind=RSP) :: max_md, cur_md, min_Zstart, Zsum, Zmean_curr
  real (kind=RSP) :: max_Zmean, Zmean_down, Zmean_down1, Zmean_down2
  type(aop_pnt), dimension(:), pointer :: taonp  ! tmporary array of pointer to neighbours
  end subroutine
end interface

call cpu_time(start_time)
call date_and_time(values = dt_start)
cnt_perc=10

write(6,*) ' '
write(6,*) 'n_rdpnt = ',n_rdpnt
allocate(Zarr(n_rdpnt))
write(6,*) 'Zarr allocated'
allocate(qoi(n_rdpnt))
write(6,*) 'qoi allocated'
allocate(rd_net(n_rdpnt))
write(6,*) 'rd_net allocated'

cnt_qoi=0
do cnt_rdpt=1,n_rdpnt
   rd_pt(cnt_rdpt)%n_jun=rd_pt(cnt_rdpt)%nen
   Zarr(cnt_rdpt)%Z => rd_pt(cnt_rdpt)%Z
   qoi(cnt_rdpt)%id_pnt => rd_pt(cnt_rdpt)%id_pnt
   allocate(rd_pt(cnt_rdpt)%id_rdl(4_ISP))   ! PENSARE SE PER RISPARMIARE SI PUò ELIMINARE E ALLOCARE SOLO QUELlO CHE SERVE
end do
write(6,*) 'arrays defined'
call qsort_pt(n_rdpnt,Zarr,qoi)
write(6,*) 'qsort completed'

deallocate(Zarr)
write(6,*) 'Zarr deallocated'

n_rdnet=0  ! id ridgelines in rd_net
do cnt_qoi=1,n_rdpnt
    id_nxpt_first => qoi(cnt_qoi)%id_pnt      
    curr_pt_nen=rd_pt(id_nxpt_first)%nen    
    Zcurr=rd_pt(id_nxpt_first)%Z
    if (curr_pt_nen == 1 .and. rd_pt(id_nxpt_first)%Z <= Zcurr) then
      flag=1_ISP
      do while (flag == 1_ISP)
         flag=0_ISP
         call rdl_trace(id_nxpt_first,id_nexpt_new,flag_back)
         if (flag_back == 1_ISP) then
            id_nxpt_first => id_nexpt_new
            flag=flag_back
         end if
      end do
    end if

    perc=real(cnt_qoi)/real(n_rdpnt)
    if (floor(perc*100) >= cnt_perc) then
       write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
       cnt_perc=cnt_perc+step       
    end if

end do

deallocate(qoi)

call cpu_time(finish_time)
call date_and_time(values = dt_end)

write(6,*) 'number of ridge elements = ',n_rdnet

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

end subroutine ridge_hier

!-----------------------------------------------------------------------------
!
! RiDgeLine TRACEr
!
! The subruotine trace recursively rdgelines. The procedure stop when 
! meet a ridge point with more then 1 neighbour still disconnected or the
! elevation is more then Zcurr
! The recursivity needs to fill ridgelines depressions and saddles
! 
!-----------------------------------------------------------------------------

subroutine rdl_trace(id_rd,id_nxpt,flag_new)

use pnt_net

implicit none

integer (kind=ISP) :: cnt_el, cnt_tmp, curr_pt_nen, cnt_taop, cnt_pt   
integer (kind=ISP) :: i_start, j_start, i_end, j_end
integer (kind=ISP) :: n_down, n_down1, n_down2, flg_switch
integer (kind=ISP) :: nrdpt_down, nrdpt_down1, nrdpt_down2
integer (kind=ISP) :: prev_rdpt, max_Astart, mem_junc
integer (kind=ISP), intent(in), pointer :: id_rd
integer (kind=ISP), intent(out), pointer :: id_nxpt
integer (kind=ISP), intent(out) :: flag_new
integer (kind=ISP), pointer :: id_mz, id_mrl, id_crl
real (kind=RSP) :: max_md, cur_md, min_Zstart, Zsum, Zmean_curr
real (kind=RSP) :: max_Zmean, Zmean_down, Zmean_down1, Zmean_down2, Zmean1, Zmean2
real (kind=RSP) :: min_max_loc_slope, last_slope, curr_length, mean_slope ! new n v3.4
type(aop_pnt), dimension(:), pointer :: taonp  ! tmporary array of pointer to neighbours

flag_new=0_ISP
mem_junc=0_ISP

if (rd_pt(id_rd)%nrdl == 0) then
   ! first point of new ridgeline
   n_rdnet=n_rdnet+1_ISP           
   rd_net(n_rdnet)%id_rdl=n_rdnet
   rd_net(n_rdnet)%nel=1_ISP
   allocate(rd_net(n_rdnet)%id_pnts(2_ISP))
   rd_net(n_rdnet)%id_pnts(1_ISP)%id_pnt => id_rd
   if (rd_pt(id_rd)%junc == 1_ISP) then
      rd_net(n_rdnet)%jun_el=1_ISP
   end if
   id_nxpt => rd_pt(id_rd)%id_neigh(1)%id_pnt ! id next point. The current rd_pnt have to be only one neighbour point
   rd_net(n_rdnet)%n_down=0_ISP
   rd_net(n_rdnet)%Zmean_down=0_RSP
   rd_net(n_rdnet)%nel=2_ISP
   rd_net(n_rdnet)%nrdpt_down=2_ISP
   rd_net(n_rdnet)%id_pnts(2_ISP)%id_pnt => id_nxpt
   
   if (rd_pt(id_nxpt)%junc == 1_ISP .and. rd_net(n_rdnet)%jun_el == 0_ISP) then
      rd_net(n_rdnet)%jun_el=2_ISP
   end if
   
   i_start=rd_pt( rd_net(n_rdnet)%id_pnts(1_ISP)%id_pnt )%i
   j_start=rd_pt( rd_net(n_rdnet)%id_pnts(1_ISP)%id_pnt )%j
   i_end=rd_pt( rd_net(n_rdnet)%id_pnts(2_ISP)%id_pnt )%i
   j_end=rd_pt( rd_net(n_rdnet)%id_pnts(2_ISP)%id_pnt )%j
   rd_net(n_rdnet)%length=delta_x*0.5*((i_start-i_end)**2+(j_start-j_end)**2)**0.5
   rd_net(n_rdnet)%slope=(rd_pt( rd_net(n_rdnet)%id_pnts(2_ISP)%id_pnt )%Z-rd_pt( rd_net(n_rdnet)%id_pnts(1_ISP)%id_pnt )%Z)/rd_net(n_rdnet)%length
   rd_net(n_rdnet)%max_loc_slope=(rd_pt( rd_net(n_rdnet)%id_pnts(2_ISP)%id_pnt )%Z-rd_pt( rd_net(n_rdnet)%id_pnts(1_ISP)%id_pnt )%Z)/rd_net(n_rdnet)%length

! WRITE(6,*) 'rd_net(n_rdnet)%max_loc_slope = ',rd_net(n_rdnet)%max_loc_slope

   rd_pt(id_rd)%nen=0_ISP
   if (rd_pt(id_rd)%md == 1_ISP) then 
     rd_pt(id_rd)%n_ptsa=0_ISP ! splling saddle
   end if
   nullify(rd_pt(id_rd)%id_neigh(1)%id_pnt)
   rd_pt(id_rd)%nrdl=1_ISP
   rd_pt(id_rd)%id_rdl(1)%id_rl => rd_net(n_rdnet)%id_rdl   
   cnt_tmp=0
   allocate(taonp(rd_pt(id_nxpt)%nen-1))
   do cnt_el=1,rd_pt(id_nxpt)%nen
      if (rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt /= id_rd) then
         cnt_tmp=cnt_tmp+1
         taonp(cnt_tmp)%id_pnt => rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt
      end if
   end do
   rd_pt(id_nxpt)%nen=cnt_tmp
   rd_pt(id_nxpt)%n_ptsa=rd_pt(id_nxpt)%n_ptsa+rd_pt(id_rd)%n_ptsa
   deallocate(rd_pt(id_nxpt)%id_neigh)
   allocate(rd_pt(id_nxpt)%id_neigh(cnt_tmp))
   do cnt_el=1,cnt_tmp
         rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt => taonp(cnt_el)%id_pnt
   end do
   deallocate(taonp) 
   rd_pt(id_nxpt)%nrdl=rd_pt(id_nxpt)%nrdl+1  
   rd_pt(id_nxpt)%id_rdl(rd_pt(id_nxpt)%nrdl)%id_rl => rd_net(n_rdnet)%id_rdl    
   curr_pt_nen=rd_pt(id_nxpt)%nen
   if (curr_pt_nen == 1 .and. rd_pt(id_nxpt)%Z <= Zcurr) then
      flag_new=1_ISP
   end if 

else   
   min_Zstart=rd_pt( rd_net( rd_pt(id_rd)%id_rdl(1)%id_rl )%id_pnts(1_ISP)%id_pnt )%Z
   max_Astart=rd_pt( rd_net( rd_pt(id_rd)%id_rdl(1)%id_rl )%id_pnts(1_ISP)%id_pnt )%A_in

   mem_junc=rd_net( rd_pt(id_rd)%id_rdl(1)%id_rl )%jun_el
   id_mrl => rd_pt(id_rd)%id_rdl(1)%id_rl   ! id ridgeline max mutual distance, first assignement
   prev_rdpt=rd_net(id_mrl)%nel-1  ! penultimate ridge point on max ridgeline
   max_md=rd_pt( rd_net(id_mrl)%id_pnts(prev_rdpt)%id_pnt )%md ! max mutual distance first assignement
   min_max_loc_slope=rd_net(id_mrl)%max_loc_slope   ! new in v3.4
   curr_length=rd_net(id_mrl)%length  ! new in v3.4
   mean_slope=rd_net(id_mrl)%slope   ! new in v3.4

   ! ! Calcolo la quota media, vale per le zone di pianura.
   Zsum=0_RSP
   Zmean_down=0_RSP
   n_down=0_ISP
   nrdpt_down=0_ISP
   do cnt_pt=1,rd_net(id_mrl)%nel
      Zsum=Zsum+rd_pt( rd_net(id_mrl)%id_pnts(cnt_pt)%id_pnt )%Z
   end do
   max_Zmean=Zsum/rd_net(id_mrl)%nel
   n_down1=rd_net(id_mrl)%n_down
   Zmean1=(Zsum-rd_pt( rd_net(id_mrl)%id_pnts(rd_net(id_mrl)%nel)%id_pnt )%Z)/(rd_net(id_mrl)%nel-1)
   ! max_Zmean è la media delle quote che costituiscono il ridge corrente
   ! Devo riassumere anche la media delle quote dei ridge afferenti
   ! mi serve però SOLO se il ridge corrente non è quello che prosegue
   ! in questo caso il ridge diventa afferente a quello che prosegue e devo sommare max_Zmean con Zmean_down
   if (n_down1 > 0_ISP)  then  
      Zmean_down1=((rd_net(id_mrl)%Zmean_down*n_down1)+Zmean1)/(n_down1+1)           
      n_down1=n_down1+1_ISP
      nrdpt_down1=rd_net(id_mrl)%nrdpt_down-1_ISP
   else
      Zmean_down1=Zmean1
      n_down1=n_down1+1_ISP
      nrdpt_down1=rd_net(id_mrl)%nrdpt_down-1_ISP
   end if

   if (rd_pt(id_rd)%junc == 1_ISP .and. rd_net(id_mrl)%jun_el == 0_ISP) then
      rd_net(id_mrl)%jun_el= rd_net(id_mrl)%nel   
   end if

   do cnt_el=2,rd_pt(id_rd)%nrdl     
      ! sosituito il criterio del min_Zstart con max_mutual_distance
      id_crl => rd_pt(id_rd)%id_rdl(cnt_el)%id_rl   ! id current ridgeline mutual distance
      prev_rdpt=rd_net(id_crl)%nel-1  ! penultimate ridge point belonging to the current ridgeline
      cur_md=rd_pt( rd_net(id_crl)%id_pnts(prev_rdpt)%id_pnt )%md ! current mutual distance 
      !Calcolo la quota media, vale per le zone di pianura.
      Zsum=0_RSP
      flg_switch=0_ISP
      do cnt_pt=1,rd_net(id_crl)%nel
         Zsum=Zsum+rd_pt( rd_net(id_crl)%id_pnts(cnt_pt)%id_pnt )%Z
      end do
      Zmean_curr=Zsum/rd_net(id_crl)%nel  
      ! Anche qui devo calcolare Zmean_down
      ! che è pronto nel caso mi serva
      ! Tolgo l'ultimo punto alla media
      Zmean2=(Zsum-rd_pt( rd_net(id_crl)%id_pnts(rd_net(id_crl)%nel)%id_pnt )%Z)/(rd_net(id_crl)%nel-1)
      n_down2=rd_net(id_crl)%n_down      
      if (n_down2 > 0_ISP) then         
         Zmean_down2=((rd_net(id_crl)%Zmean_down*n_down2)+Zmean2)/(n_down2+1)           
         n_down2=n_down2+1_ISP
         nrdpt_down2=rd_net(id_crl)%nrdpt_down-1_ISP         
      else
         Zmean_down2=Zmean2
         n_down2=n_down2+1_ISP   
         nrdpt_down2=rd_net(id_crl)%nrdpt_down-1_ISP         
      end if
      if (rd_net( rd_pt(id_rd)%id_rdl(cnt_el)%id_rl )%jun_el > 0_ISP) then            
         mem_junc=rd_net( rd_pt(id_rd)%id_rdl(cnt_el)%id_rl )%jun_el
      end if

      ! Natural basin (zero), Flood Plane (one)
      select case (bas_flp)
      case (0)
      ! -------------------------------------------------------
      ! natural basins code
      if (rd_pt( rd_net( rd_pt(id_rd)%id_rdl(cnt_el)%id_rl )%id_pnts(1_ISP)%id_pnt )%A_in > max_Astart) then
         max_Astart=rd_pt( rd_net( rd_pt(id_rd)%id_rdl(cnt_el)%id_rl )%id_pnts(1_ISP)%id_pnt )%A_in 
         max_Zmean=Zmean_curr
         max_md=cur_md       
         id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
      end if
      ! end natural basins code
      
      ! -------------------------------------------------------
      case (1)    ! new in v3.4
      ! -------------------------------------------------------
      ! flood plane code mean slope ridgeline tracing method
      if (mean_slope <= slope_th .and. rd_net(id_crl)%slope <= slope_th) then
         if (rd_net(id_crl)%length > curr_length) then
            id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
            flg_switch=1_ISP
         end if            
      else ! (mean_slope > slope_th .or. rd_net(id_crl)%slope > slope_th)
         if (mean_slope > rd_net(id_crl)%slope) then                  
            id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
            mean_slope=rd_net(id_crl)%slope
            flg_switch=1_ISP
         end if
      end if 
      
      
      ! -------------------------------------------------------
      case (2)  ! old case 1 in previous versions
      ! -------------------------------------------------------
      ! flood plane code
      if (abs(Zmean_curr-max_Zmean) <= height_th) then
         if (cur_md > max_md) then
           max_Zmean=Zmean_curr
           max_md=cur_md       
           id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
           flg_switch=1_ISP
          end if
      else  ! abs(Zmean_curr-max_Zmean) > Zmean_th
         if (Zmean_curr > max_Zmean) then
            max_Zmean=Zmean_curr
            max_md=cur_md       
            id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
            flg_switch=1_ISP
         end if
      end if
      ! commentato in v3.4     
      ! if (flg_switch == 1_ISP) then        
      !    Zmean_down=((Zmean_down*n_down)+(Zmean_down1*n_down1))/(n_down+n_down1)
      !    n_down=n_down+n_down1
      !    nrdpt_down=nrdpt_down+nrdpt_down1         
      !    n_down1=n_down2
      !    nrdpt_down1=nrdpt_down2
      !    Zmean_down1=Zmean_down2
      ! else
      !    Zmean_down=((Zmean_down*n_down)+(Zmean_down2*n_down2))/(n_down+n_down2)
      !    n_down=n_down+n_down2
      !    nrdpt_down=nrdpt_down+nrdpt_down2        
      ! end if

      ! -------------------------------------------------------
      case (3)    ! new in v3.4
      ! -------------------------------------------------------
      ! flood plane code min slope ridgeline tracing method
      if (min_max_loc_slope <= slope_th .and. rd_net(id_crl)%max_loc_slope <= slope_th) then
         if (rd_net(id_crl)%length > curr_length) then
            id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
            flg_switch=1_ISP
         end if            
      else ! (min_max_loc_slope > slope_th .or. rd_net(id_crl)%max_loc_slope > slope_th)
         if (min_max_loc_slope > rd_net(id_crl)%max_loc_slope) then                  
            id_mrl => id_crl  ! continuo con il ridge che viene dal punto corrente (cnt_el del do)
            min_max_loc_slope=rd_net(id_crl)%max_loc_slope
            flg_switch=1_ISP
         end if
      end if 


      case default
          write(6,*) 'wrong basin-flood plain method identifier selected'
          stop
      end select

! new in v3.4, portato fuori da case(2) per farlo fare anche a case(1) e case(3)
      if (flg_switch == 1_ISP) then        
         Zmean_down=((Zmean_down*n_down)+(Zmean_down1*n_down1))/(n_down+n_down1)
         n_down=n_down+n_down1
         nrdpt_down=nrdpt_down+nrdpt_down1         
         n_down1=n_down2
         nrdpt_down1=nrdpt_down2
         Zmean_down1=Zmean_down2
      else
         Zmean_down=((Zmean_down*n_down)+(Zmean_down2*n_down2))/(n_down+n_down2)
         n_down=n_down+n_down2
         nrdpt_down=nrdpt_down+nrdpt_down2        
      end if

   end do

   id_mz => id_mrl
   ! At this point %id_neigh have to be only one element
   id_nxpt => rd_pt(id_rd)%id_neigh(1)%id_pnt ! id next point. The current rd_pnt have to be only one neighbour point  
   rd_net(id_mz)%Zmean=max_Zmean   ! si aggiorna ogni volta che aggiungo un punto e calcolo nuovamente Zmean
   if (rd_net(id_mz)%n_down+n_down > 0_ISP) then
       rd_net(id_mz)%Zmean_down=((rd_net(id_mz)%Zmean_down*rd_net(id_mz)%n_down)+(Zmean_down*n_down))/ &
          (rd_net(id_mz)%n_down+n_down)  ! si aggiorna ogni volta che aggiungo un punto e calcolo nuovamente Zmean
       rd_net(id_mz)%n_down=rd_net(id_mz)%n_down+n_down   ! numero elementi Zmean_down
       rd_net(id_mz)%nrdpt_down=rd_net(id_mz)%nrdpt_down+nrdpt_down 
   end if
   !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
   allocate(taop(rd_net(id_mz)%nel))
   do cnt_taop=1,rd_net(id_mz)%nel
       taop(cnt_taop)%id_pnt => rd_net(id_mz)%id_pnts(cnt_taop)%id_pnt
   end do
   rd_net(id_mz)%nel=rd_net(id_mz)%nel+1
   rd_net(id_mz)%nrdpt_down=rd_net(id_mz)%nrdpt_down+1
   deallocate(rd_net(id_mz)%id_pnts)
   allocate(rd_net(id_mz)%id_pnts(rd_net(id_mz)%nel))
   do cnt_taop=1,rd_net(id_mz)%nel-1                  
       rd_net(id_mz)%id_pnts(cnt_taop)%id_pnt => taop(cnt_taop)%id_pnt  
   end do           
   deallocate(taop) 
   rd_net(id_mz)%id_pnts(rd_net(id_mz)%nel)%id_pnt => id_nxpt
   if (mem_junc > 0_ISP .and. rd_net(id_mz)%jun_el == 0_ISP) then
      rd_net(id_mz)%jun_el=rd_net(id_mz)%nel-1
   end if
   i_start=rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel-1 )%id_pnt )%i
   j_start=rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel-1 )%id_pnt )%j
   i_end=rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel )%id_pnt )%i
   j_end=rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel )%id_pnt )%j
   rd_net(id_mz)%length=rd_net(id_mz)%length+delta_x*0.5*((i_start-i_end)**2+(j_start-j_end)**2)**0.5     
   last_slope=(rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel )%id_pnt )%Z-rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel-1 )%id_pnt )%Z)/delta_x*0.5*((i_start-i_end)**2+(j_start-j_end)**2)**0.5  ! new v3.4
   rd_net(id_mz)%max_loc_slope=maxval((/rd_net(id_mz)%max_loc_slope, last_slope/))    ! new v3.4
   rd_net(id_mz)%slope=(rd_pt( rd_net(id_mz)%id_pnts( rd_net(id_mz)%nel )%id_pnt )%Z-rd_pt( rd_net(id_mz)%id_pnts(1)%id_pnt )%Z)/rd_net(id_mz)%length  ! new v3.4

   !  IF (id_mz == 79434) then
   !     WRITE(6,*) ' rd_net(id_mz)%max_loc_slope = ', rd_net(id_mz)%max_loc_slope
   !     WRITE(6,*) ' '
   !  END IF

   !WRITE(6,*) 'rd_net(id_mz)%max_loc_slope = ',rd_net(id_mz)%max_loc_slope

   !-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
   rd_pt(id_rd)%nen=0_ISP
   ! rd_pt(id_rd)%n_ptsa=rd_pt(id_rd)%n_ptsa+1_ISP
   nullify(rd_pt(id_rd)%id_neigh(1)%id_pnt)   ! VERIFICARE CHE NON CANCELLI ANCHE LA CONNESSIONE DELLA CONNESSIONE  
   rd_pt(id_rd)%nrdl=rd_pt(id_rd)%nrdl+1_ISP
   rd_pt(id_rd)%id_rdl( rd_pt(id_rd)%nrdl )%id_rl => rd_net(id_mz)%id_rdl
   cnt_tmp=0
   allocate(taonp(rd_pt(id_nxpt)%nen-1))
   do cnt_el=1,rd_pt(id_nxpt)%nen
      if (rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt /= id_rd) then
         cnt_tmp=cnt_tmp+1
         taonp(cnt_tmp)%id_pnt => rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt
      end if
   end do
   rd_pt(id_nxpt)%nen=cnt_tmp
   rd_pt(id_nxpt)%n_ptsa=rd_pt(id_nxpt)%n_ptsa+rd_pt(id_rd)%n_ptsa
   deallocate(rd_pt(id_nxpt)%id_neigh)
   allocate(rd_pt(id_nxpt)%id_neigh(cnt_tmp))
   do cnt_el=1,cnt_tmp
         rd_pt(id_nxpt)%id_neigh(cnt_el)%id_pnt => taonp(cnt_el)%id_pnt
   end do
   deallocate(taonp) 
   rd_pt(id_nxpt)%nrdl=rd_pt(id_nxpt)%nrdl+1
   rd_pt(id_nxpt)%id_rdl(rd_pt(id_nxpt)%nrdl)%id_rl => rd_net(id_mz)%id_rdl
   curr_pt_nen=rd_pt(id_nxpt)%nen  
   if (curr_pt_nen == 1 .and. rd_pt(id_nxpt)%Z <= Zcurr) then   
      flag_new=1_ISP
   end if  
            

end if   

end subroutine rdl_trace