!-----------------------------------------------------------------------------
!
! SADDLE SPILL
!
! This subroutine define the outflow path of each endorheic basin across
! the saddle that connect it with the lower outflow basin.
! The procedure is carried out in saddle point elevation ascending order
!
! questa parte può essere migliorata per ora vengono tracciati solo i
! percorsi principali in uscita di bacini endoreici senza riconettere i
! rami minori e modificare la gerarchia.
!-----------------------------------------------------------------------------
subroutine saddle_spill

use pnt_net

implicit none 

!INTEGER (kind=ISP) :: cnt_el, cnt_pnt, n_pnt

integer (kind=ISP) :: cnt_sdl, id_cis_pt, id_trans_pt, id_endo_curr
integer (kind=ISP) :: cnt_out, cnt_el
integer (kind=ISP), pointer :: id_sdl
integer (kind=ISP) :: id_eo1, id_eo2

interface
subroutine endo_out(curr)
use pnt_net
implicit none
integer (kind=ISP) :: curr
integer (kind=ISP) :: nsdl, cnt_sdl, id_endo_curr
integer (kind=ISP) :: n_el, n_qoi, shift, cnt_curr, cnt_qoi, mem_new, cnt_new, n_el_new
integer (kind=ISP) :: id_cis_pt, id_trans_pt
integer (kind=ISP) :: id_sdl
integer (kind=ISP), dimension(:), allocatable :: qoi_sdl, qoi_stmp, qoi_endo, qoi_etmp
integer (kind=ISP), dimension(:), allocatable :: new_sdl, new_stmp, new_endo, new_etmp
integer (kind=ISP) :: id_eo1, id_eo2
real (kind=RSP) :: zs_cur
end subroutine endo_out
end interface

interface
  subroutine qsort_pt(nel,arr,brr)
  use pnt_net
  implicit none
  integer(IEP) nel
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  end subroutine qsort_pt
end interface

write(6,*)
write(6,*) 'if is not enough, enlarge the size of: allocate(taop(1000000))'
write(6,*) 'in saddle_spill.f90 and the subroutine trace_out'
write(6,*)

call cpu_time(start_time)
call date_and_time(values = dt_start)
cnt_perc=10

allocate(Zarr(n_sdlpt))
allocate(qoi(n_sdlpt))
allocate(out_net(n_drnet))  ! VERIFICARE CHE SIA SUFFICIENTE!!!!!!!
n_outnet=0

do cnt_sdl=1,n_sdlpt
   Zarr(cnt_sdl)%Z => rd_pt(sdl_pt(cnt_sdl)%id_rdpt)%Z
   qoi(cnt_sdl)%id_pnt => sdl_pt(cnt_sdl)%id_pnt 
end do

! Sort saddle points in ascending order
call qsort_pt(n_sdlpt,Zarr,qoi)

write(6,*) 'saddle point sorted in ascending order'

do cnt_sdl=1,n_sdlpt
    id_sdl => qoi(cnt_sdl)%id_pnt
    id_eo1=dr_net(dr_pt(rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt1)%id_ch)%id_endo
    id_eo2=dr_net(dr_pt(rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt2)%id_ch)%id_endo
    if (endo_pt(id_eo1)%bas_type+endo_pt(id_eo2)%bas_type == 1) then
       !This saddle point connect and endorheic basin to an outlet
       max_Zs=rd_pt(sdl_pt(id_sdl)%id_rdpt)%Z
       if (endo_pt(id_eo1)%bas_type == 1) then 
          id_cis_pt=rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt1 ! id cis point of the current endo basin
          id_trans_pt=rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt2 ! id trans point of the current endo basin
          endo_pt(id_eo1)%bas_type=0_ISP
       else  ! that means (endo_pt(id_eo2)%bas_type == 1)
           id_cis_pt=rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt2 ! id cis point of the current endo basin
           id_trans_pt=rd_pt(sdl_pt(id_sdl)%id_rdpt)%id_drpt1 ! id trans point of the current endo basin
           endo_pt(id_eo2)%bas_type=0_ISP
       end if   
       ! Only saddle points that spill out have id_cis_endo and in_trans_endo gt 0
       sdl_pt(id_sdl)%id_cis_endo => dr_pt(id_cis_pt)%id_pnt
       sdl_pt(id_sdl)%id_trans_out => dr_pt(id_trans_pt)%id_pnt
       if (.not.associated(dr_pt(id_cis_pt)%fldir_ss)) then
          dr_pt(id_cis_pt)%fldir_ss => dr_pt(id_trans_pt)%id_pnt
          dr_pt( dr_pt(id_cis_pt)%fldir_ss )%ninf=dr_pt( dr_pt(id_cis_pt)%fldir_ss )%ninf+1
       end if

       n_recurs=0
       call trace_out(id_cis_pt,id_trans_pt,id_endo_curr)  ! trace the path from current endorheic to outlet           
       call endo_out(id_endo_curr)

    end if

   perc=real(cnt_sdl)/real(n_sdlpt)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do
 
deallocate(Zarr)
deallocate(qoi) 


if (n_outnet < size(out_net)) then 
   write(6,*) ' '
   write(6,*) 'n_outnet, size(out_net) = ', n_outnet, size(out_net)
   write(6,*) 'the number of out_net elements are less then allocated'
   allocate(tmp_outnet(n_outnet))
   do cnt_out=1,n_outnet
      tmp_outnet(cnt_out)%nel=out_net(cnt_out)%nel
      allocate(tmp_outnet(cnt_out)%id_pnts(tmp_outnet(cnt_out)%nel))
      do cnt_el=1,tmp_outnet(cnt_out)%nel
         tmp_outnet(cnt_out)%id_pnts(cnt_el)%id_pnt => out_net(cnt_out)%id_pnts(cnt_el)%id_pnt
         nullify(out_net(cnt_out)%id_pnts(cnt_el)%id_pnt)    ! aggiunto il 25/07/2025 dopo verifica con valgrind
      end do
      deallocate(out_net(cnt_out)%id_pnts) ! aggiunto il 25/07/2025 dopo verifica con valgrind
   end do
   deallocate(out_net)
   allocate(out_net(n_outnet))
   do cnt_out=1,n_outnet
      out_net(cnt_out)%nel=tmp_outnet(cnt_out)%nel
      allocate(out_net(cnt_out)%id_pnts(out_net(cnt_out)%nel))
      do cnt_el=1,tmp_outnet(cnt_out)%nel
         out_net(cnt_out)%id_pnts(cnt_el)%id_pnt => tmp_outnet(cnt_out)%id_pnts(cnt_el)%id_pnt         
      end do
      deallocate(tmp_outnet(cnt_out)%id_pnts) ! aggiunto il 23/07/2025 dopo verifica con valgrind
   end do
   deallocate(tmp_outnet)
   write(6,*) 'new out_net size', size(out_net)
   write(6,*) ' '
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

end subroutine saddle_spill

!-----------------------------------------------------------------------------
!
! TRACE OUT
!
! trace path from the low point of the current endorheic basin to the low
! point of the outflow basin 
!-----------------------------------------------------------------------------

subroutine trace_out(id_endopt,id_beypt,id_endo)

use pnt_net

implicit none 

integer (kind=ISP), intent(in) :: id_endopt,id_beypt
integer (kind=ISP), intent(out) :: id_endo
integer (kind=ISP) :: id_lstpt, ip, old_dim, nelpath
integer (kind=ISP) :: npt_curr, cnt_pt, cnt_taop, size_taop
integer (kind=ISP), pointer :: curr_ch


allocate(taop(1000000))   ! DA SISTEMARE!!!!!!!!!!!!!

size_taop=0
curr_ch => dr_pt(id_endopt)%id_ch
do cnt_pt=1,dr_net(curr_ch)%nel
   if (dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt == id_endopt) npt_curr=cnt_pt   
end do
do cnt_pt=npt_curr,dr_net(curr_ch)%nel 
   size_taop=size_taop+1
   taop(cnt_pt-npt_curr+1)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt
end do
nelpath=dr_net(curr_ch)%n_path
id_endo=dr_net(curr_ch)%id_endo
! from the first junction to the endoreich basin lowest point 
do ip=2,nelpath
    id_lstpt=dr_net(curr_ch)%id_end_pt       
    curr_ch => dr_pt(id_lstpt)%id_ch
    do cnt_pt=1,dr_net(curr_ch)%nel
      if (dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt == id_lstpt) npt_curr=cnt_pt   
    end do    
    old_dim=size_taop  
    ! per togliere il doppione del punto che appartiene alla first junction:
    do cnt_pt=npt_curr+1,dr_net(curr_ch)%nel    
      size_taop=size_taop+1
      taop(size_taop)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt
    end do
end do
!reverse previous detected path: from the lowest point to the outflow saddle
n_outnet=n_outnet+1;
allocate(out_net(n_outnet)%id_pnts(size_taop))
out_net(n_outnet)%nel=size_taop

do cnt_taop=size_taop,1,-1
   cnt_pt=size_taop-cnt_taop+1
   out_net(n_outnet)%id_pnts(cnt_pt)%id_pnt => taop(cnt_taop)%id_pnt   
   if (.not.associated(dr_pt( taop(cnt_taop)%id_pnt )%fldir_ss) .and. cnt_taop > 1) then
      dr_pt(taop(cnt_taop)%id_pnt)%fldir_ss => taop(cnt_taop-1)%id_pnt
      dr_pt( dr_pt(taop(cnt_taop)%id_pnt)%fldir_ss )%ninf=dr_pt( dr_pt(taop(cnt_taop)%id_pnt)%fldir_ss )%ninf+1
      dr_pt(taop(cnt_taop)%id_pnt)%ninf=dr_pt(taop(cnt_taop)%id_pnt)%ninf-1
   end if
end do
deallocate(taop)

allocate(taop(1000000))
! Path from the current endorheic saddle point to the free basin outlet point:
size_taop=0
curr_ch => dr_pt(id_beypt)%id_ch
do cnt_pt=1,dr_net(curr_ch)%nel
   if (dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt == id_beypt) npt_curr=cnt_pt   
end do

do cnt_pt=npt_curr,dr_net(curr_ch)%nel 
   size_taop=size_taop+1
   taop(cnt_pt-npt_curr+1)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt
end do
! from the first junction to the outflow point 
do ip=2,nelpath
    id_lstpt=dr_net(curr_ch)%id_end_pt    
    curr_ch => dr_pt(id_lstpt)%id_ch
    do cnt_pt=1,dr_net(curr_ch)%nel
      if (dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt == id_lstpt) npt_curr=cnt_pt   
    end do

    old_dim=size_taop
    do cnt_pt=npt_curr,dr_net(curr_ch)%nel    
      size_taop=size_taop+1
      taop(old_dim+cnt_pt-npt_curr+1)%id_pnt => dr_net(curr_ch)%id_pnts(cnt_pt)%id_pnt
    end do
end do
n_outnet=n_outnet+1;
allocate(out_net(n_outnet)%id_pnts(size_taop))
out_net(n_outnet)%nel=size_taop
do cnt_taop=1,size_taop
   cnt_pt=cnt_taop
   out_net(n_outnet)%id_pnts(cnt_pt)%id_pnt => taop(cnt_taop)%id_pnt
end do

! nullify(taop)
deallocate(taop)


end subroutine trace_out


!-----------------------------------------------------------------------------
!
! ENDOrheic OUTflow
!
! starting from the id of a pnt, the function calculates the id of the 
! belonging stream (idnet) in the dr_net structure and the position of this
! point within the stream (npt).
! 
!-----------------------------------------------------------------------------

subroutine endo_out(curr)

use pnt_net

implicit none

integer (kind=ISP) :: curr
integer (kind=ISP) :: nsdl, cnt_sdl, id_endo_curr
integer (kind=ISP) :: n_el, n_qoi, shift, cnt_curr, cnt_qoi, mem_new, cnt_new, n_el_new
integer (kind=ISP) :: id_cis_pt, id_trans_pt
integer (kind=ISP) :: id_sdl
integer (kind=ISP), dimension(:), allocatable :: qoi_sdl, qoi_stmp, qoi_endo, qoi_etmp
integer (kind=ISP), dimension(:), allocatable :: new_sdl, new_stmp, new_endo, new_etmp
integer (kind=ISP) :: id_eo1, id_eo2
real (kind=RSP) :: zs_cur



nsdl=endo_pt(curr)%nsaddle
n_qoi=nsdl

allocate(qoi_stmp(n_qoi))
allocate(qoi_sdl(n_qoi))
allocate(qoi_etmp(n_qoi))
allocate(qoi_endo(n_qoi))
qoi_sdl(1_ISP)=1_ISP
qoi_stmp(1_ISP)=1_ISP
qoi_endo(1_ISP)=curr
qoi_etmp(1_ISP)=curr
n_el=1_ISP
! considero tutte le selle del bacino endoreico corrente
! current endorheic basin saddles are considered 
do cnt_sdl=2,nsdl ! the first one is already put in the tmp 
   shift=0 
   cnt_curr=0  
   zs_cur=rd_pt(endo_pt(curr)%idms(cnt_sdl))%Z
   if (zs_cur <= max_Zs) then  
      do cnt_qoi=1,n_el         
         if (zs_cur < rd_pt(endo_pt(qoi_etmp(cnt_qoi))%idms(qoi_stmp(cnt_qoi)))%Z .and. shift == 0_ISP) then            
            ! la sella corrente ha una quota inferiore a quella registrata nella posizione corrente
            ! quindi inserisco quella e aggiongo successivamente la quota già registrata che si sposta
            cnt_curr=cnt_curr+1
            qoi_sdl(cnt_curr)=cnt_sdl
            qoi_endo(cnt_curr)=curr
            shift=+1_ISP
            cnt_curr=cnt_curr+1
            qoi_sdl(cnt_curr)=qoi_stmp(cnt_qoi)
            qoi_endo(cnt_curr)=qoi_etmp(cnt_qoi)
         else
            ! la sella corrente ha quota più elevata, rimane la sella che c'era già nella posizione corrente
            cnt_curr=cnt_curr+1
            qoi_sdl(cnt_curr)=qoi_stmp(cnt_qoi)
            qoi_endo(cnt_curr)=qoi_etmp(cnt_qoi)

         end if
      end do
      ! Se shift è nullo vuol dire che la sella che devo inserire non l'ho inserita da nessuna parte perchè evidentemente
      ! la quota è maggiore delle quote delle selle già presenti. La metto quindi per ultima
      if (shift == 0_ISP) then
         shift=+1_ISP
         cnt_curr=cnt_curr+1
         qoi_sdl(cnt_curr)=cnt_sdl
         qoi_endo(cnt_curr)=curr
      end if
   end if
   if (cnt_curr > n_el) then            
      n_el=cnt_curr
   end if
   do cnt_qoi=1,n_el
      qoi_stmp(cnt_qoi)=qoi_sdl(cnt_qoi)
      qoi_etmp(cnt_qoi)=qoi_endo(cnt_qoi)
   end do
end do
n_qoi=n_el

do cnt_qoi=1,n_el      
   qoi_sdl(cnt_qoi)=qoi_stmp(cnt_qoi)
   qoi_endo(cnt_qoi)=qoi_etmp(cnt_qoi)
end do
n_qoi=n_el
deallocate(qoi_stmp)
deallocate(qoi_etmp)

do while (n_qoi > 0)
    cnt_sdl=1_ISP  ! la prima sella è quella che in qoi al momento ha la quota minore
    id_sdl=qoi_sdl(cnt_sdl)
    curr=qoi_endo(cnt_sdl) ! id of the current elemnts in endo
    zs_cur=rd_pt(endo_pt(curr)%idms(id_sdl))%Z 
    nsdl=endo_pt(curr)%nsaddle    
    allocate(qoi_stmp(n_qoi-1+nsdl))
    allocate(qoi_etmp(n_qoi-1+nsdl))
    do cnt_qoi=2,n_qoi
       qoi_stmp(cnt_qoi-1)=qoi_sdl(cnt_qoi) 
       qoi_etmp(cnt_qoi-1)=qoi_endo(cnt_qoi) 
    end do
    n_el=n_qoi-1
    if (zs_cur <= max_Zs) then   
       id_eo1=curr
       id_eo2=endo_pt(curr)%beyo_sad(id_sdl)       
       if (endo_pt(id_eo1)%bas_type+endo_pt(id_eo2)%bas_type == 1_ISP) then                     
          if (endo_pt(id_eo1)%bas_type == 1) then
            endo_pt(id_eo1)%bas_type=0_ISP 
            if ( dr_net( dr_pt( rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 )%id_ch )%id_endo == id_eo1 ) then
               id_cis_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 ! id cis point of the current endo basin
               id_trans_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt2 ! id trans point of the current endo basin                                 
            else
               id_cis_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt2 ! id cis point of the current endo basin
               id_trans_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 ! id trans point of the current endo basin
            end if
          else  ! that means (endo_pt(id_eo2)%bas_type == 1)
            endo_pt(id_eo2)%bas_type=0_ISP 
            if ( dr_net( dr_pt( rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 )%id_ch )%id_endo == id_eo2 ) then
               id_cis_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 ! id cis point of the current endo basin
               id_trans_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt2 ! id trans point of the current endo basin                  
            else
               id_cis_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt2 ! id cis point of the current endo basin
               id_trans_pt=rd_pt(endo_pt(curr)%idms(id_sdl))%id_drpt1 ! id trans point of the current endo basin               
            end if
          end if 
          ! Only saddle points that spill out have id_cis_endo and in_trans_endo gt 0
          sdl_pt(rd_pt(endo_pt(curr)%idms(id_sdl))%id_sdl)%id_cis_endo => dr_pt(id_cis_pt)%id_pnt
          sdl_pt(rd_pt(endo_pt(curr)%idms(id_sdl))%id_sdl)%id_trans_out => dr_pt(id_trans_pt)%id_pnt 
          if (.not.associated(dr_pt(id_cis_pt)%fldir_ss)) then
             dr_pt(id_cis_pt)%fldir_ss => dr_pt(id_trans_pt)%id_pnt
             dr_pt( dr_pt(id_cis_pt)%fldir_ss )%ninf=dr_pt( dr_pt(id_cis_pt)%fldir_ss )%ninf+1
          end if
          call trace_out(id_cis_pt,id_trans_pt,id_endo_curr)  ! trace the path from curent endorheic to outlet
          curr=id_endo_curr
          nsdl=endo_pt(curr)%nsaddle
          cnt_new=0
          allocate(new_stmp(nsdl))
          allocate(new_sdl(nsdl))
          allocate(new_etmp(nsdl))
          allocate(new_endo(nsdl))
         new_sdl(1_ISP)=1_ISP
         new_stmp(1_ISP)=1_ISP
         new_endo(1_ISP)=curr
         new_etmp(1_ISP)=curr
         n_el_new=1_ISP
! considero tutte le selle del bacino endoreico corrente 
         do cnt_sdl=2,nsdl ! perchè la prima l'ho già messa dentro il tmp
            shift=0 
            cnt_curr=0  
            zs_cur=rd_pt(endo_pt(curr)%idms(cnt_sdl))%Z
           if (zs_cur <= max_Zs) then  
            do cnt_qoi=1,n_el_new           
               if (zs_cur < rd_pt(endo_pt(new_etmp(cnt_qoi))%idms(new_stmp(cnt_qoi)))%Z .and. shift == 0_ISP) then            
            ! la sella corrente ha una quota inferiore a quella registrata nella posizione corrente
            ! quindi inserisco quella e aggiongo successivamente la quota già registrata che si sposta
                  cnt_curr=cnt_curr+1
                  new_sdl(cnt_curr)=cnt_sdl
                  new_endo(cnt_curr)=curr
                  shift=+1_ISP
                  cnt_curr=cnt_curr+1
                  new_sdl(cnt_curr)=new_stmp(cnt_qoi)
                  new_endo(cnt_curr)=new_etmp(cnt_qoi)
               else
            ! la sella corrente ha quota più elevata, rimane la sella che c'era già nella posizione corrente
            !cnt_curr=cnt_qoi+shift
                  cnt_curr=cnt_curr+1
                  new_sdl(cnt_curr)=new_stmp(cnt_qoi)
                  new_endo(cnt_curr)=new_etmp(cnt_qoi)
               end if
            end do
      ! Se shift è nullo vuol dire che la sella che devo inserire non l'ho inserita da nessuna parte perchè evidentemente
      ! la quota è maggiore delle quote delle selle già presenti. La metto quindi per ultima
            if (shift == 0_ISP) then
              shift=+1_ISP
              cnt_curr=cnt_curr+1
              new_sdl(cnt_curr)=cnt_sdl
              new_endo(cnt_curr)=curr
            end if
          end if
          if (cnt_curr > n_el_new ) then            
              n_el_new=cnt_curr
          end if
          do cnt_qoi=1,n_el_new
            new_stmp(cnt_qoi)=new_sdl(cnt_qoi)
            new_etmp(cnt_qoi)=new_endo(cnt_qoi)
         end do
        end do
         cnt_new=n_el_new
         do cnt_qoi=1,cnt_new
          new_sdl(cnt_qoi)=new_stmp(cnt_qoi)
          new_endo(cnt_qoi)=new_etmp(cnt_qoi)
         end do
          deallocate(qoi_sdl)
          deallocate(qoi_endo)
          allocate(qoi_sdl(n_el+cnt_new))
          allocate(qoi_endo(n_el+cnt_new))
          cnt_curr=0
          mem_new=0
         do cnt_qoi=1,n_el   ! ciclo sugli elementi del vettore principale
            do cnt_sdl=mem_new+1,cnt_new   ! ciclo su quelli da aggiungere
               zs_cur=rd_pt(endo_pt(new_endo(cnt_sdl))%idms(new_sdl(cnt_sdl)))%Z
               if (zs_cur < rd_pt(endo_pt(qoi_etmp(cnt_qoi))%idms(qoi_stmp(cnt_qoi)))%Z) then
                  cnt_curr=cnt_curr+1
                  qoi_sdl(cnt_curr)=new_sdl(cnt_sdl)
                  qoi_endo(cnt_curr)=new_endo(cnt_sdl) 
                  mem_new=mem_new+1   ! conto quanti ne ho già scritti       
               end if
            end do               
            cnt_curr=cnt_curr+1            
            qoi_sdl(cnt_curr)=qoi_stmp(cnt_qoi)
            qoi_endo(cnt_curr)=qoi_etmp(cnt_qoi)
         end do
          if (mem_new < cnt_new) then
             do cnt_sdl=mem_new+1,cnt_new
               cnt_curr=cnt_curr+1
               qoi_sdl(cnt_curr)=new_sdl(cnt_sdl)
               qoi_endo(cnt_curr)=new_endo(cnt_sdl) 
             end do
          end if
          
         n_el=cnt_curr

          deallocate(new_stmp)
          deallocate(new_sdl)
          deallocate(new_etmp)
          deallocate(new_endo)

          deallocate(qoi_stmp)
          deallocate(qoi_etmp)
          allocate(qoi_stmp(n_el))
          allocate(qoi_etmp(n_el))
            do cnt_qoi=1,n_el
               qoi_stmp(cnt_qoi)=qoi_sdl(cnt_qoi)
               qoi_etmp(cnt_qoi)=qoi_endo(cnt_qoi)
            end do
         n_qoi=n_el

       end if
    end if

    do cnt_qoi=1,n_el      
      qoi_sdl(cnt_qoi)=qoi_stmp(cnt_qoi)
      qoi_endo(cnt_qoi)=qoi_etmp(cnt_qoi)
   end do
   n_qoi=n_el
   deallocate(qoi_stmp)
   deallocate(qoi_etmp)

end do ! do while (n_qoi > 0)


end subroutine endo_out