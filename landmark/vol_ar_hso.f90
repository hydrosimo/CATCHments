!-----------------------------------------------------------------------------
!
! VOL_AR_HSO
!
! The subroutine VOLume and ARea allow to calculate for all the elements
! of the thalweg network ordered with the Horton Stream Order,
! the upslope area and the volume eventually added with the depression
! filling procedure.
!
!-----------------------------------------------------------------------------

subroutine vol_ar_hso

use pnt_net

implicit none


integer(kind=ISP) ::  ic, id_i, id_j, ninf
integer(kind=ISP) :: i, j, n_path, n_path_curr, id_main_rs, i_rs, j_rs
integer (kind=ISP) :: cnt_hso, cnt_pt, cnt_path, cnt_ch, cnt_hso_mis
integer (kind=ISP) :: cnt_row, cnt_col, i_mat, j_mat
integer (kind=ISP) :: i_curr, j_curr, i_out, j_out 
integer (kind=ISP) :: cnt_el, id_ch_rs, cnt_hso_pos
integer (kind=ISP) :: n_hso, curr_hso, flag_path
integer (kind=IEP) :: A_out, A_in_rs, A_in_curr
integer (kind=ISP), pointer :: id_dr
integer (kind=ISP), dimension(:), allocatable :: cnt_ci, cnt_mis
integer (kind=IEP), dimension(:), allocatable :: A_arr,hso_arr
integer (kind=IEP), dimension(:,:), allocatable :: n_omega
real (kind=RSP) :: diff_Z   ! difference between Z and Z filled
real (kind=REP) :: el_fv
real (kind=REP), dimension(:), allocatable :: ch_fv
real (kind=REP), dimension(:), allocatable :: V_arr
real (kind=REP), dimension(:,:), allocatable :: V_mat
real (kind=RSP), dimension(:), allocatable :: mean_A_arr, mean_V_arr
real (kind=RSP), dimension(:,:), allocatable :: Z_org   ! elevation obtained with depression filling procedure
real (kind=RSP), dimension(:,:), allocatable :: ufv   ! upslope filled volume
real (kind=RSP), dimension(:), allocatable :: rwa
character(len=50) :: fstr, istr

interface
  subroutine qsort_pt(nel,arr,brr)
  use pnt_net
  implicit none
  integer(ISP) nel
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  end subroutine qsort_pt
end interface

! array dimension is the maximum Horton Stream Order
select case (n_rs)
case (:-1)
   write (6,*) 'Unespected case, number of river section < 0'
   stop
case (0) 
   ! No river section defined, all thalweg network conisdered
   write (6,*) ' No river section defined, all thalweg network considered'
   id_ch_rs=dr_net(1)%id_path(dr_net(1)%n_path)
   n_hso=dr_net(id_ch_rs)%hso 
   ! n_hso=dr_net(dr_net(1)%id_path(dr_net(1)%n_path))%hso 
case (1)
   i=nint(yllcorner-rs_y(n_rs)+N*delta_y+delta_y/2)/delta_y
   j=nint((rs_x(n_rs)-xllcorner+delta_x/2)/delta_x)
   i_rs=i*2-1
   j_rs=j*2-1
   n_path=dr_net( dr_pt( mat_id(i_rs,j_rs)%id_pnt )%id_ch )%n_path  
   !id_ch_rs=dr_net( dr_pt( mat_id(i,j)%id_pnt )%id_ch )%id_path(n_path)
   id_ch_rs=dr_pt( mat_id(i_rs,j_rs)%id_pnt )%id_ch
   A_in_rs=dr_pt( mat_id(i_rs,j_rs)%id_pnt )%A_in
   n_hso=dr_net(id_ch_rs)%hso 
   do cnt_ch=1,n_drnet
       n_path_curr=dr_net(cnt_ch)%n_path
      flag_path=0_ISP
      do cnt_path=1,n_path_curr
        if (dr_net(cnt_ch)%id_path(cnt_path) == id_ch_rs) then
            if (cnt_path > 1_ISP) then                              
               A_in_curr=dr_pt( dr_net( dr_net(cnt_ch)%id_path(cnt_path-1) )%id_end_pt )%A_in
               if (A_in_curr <= A_in_rs) then               
                  flag_path=1_ISP
               end if
            end if
        end if      
      end do
      if (flag_path == 0_ISP .and. cnt_ch /= id_ch_rs) then
         ! all channel drained by the main channel beyond the river section cosedered
         ! are not considered in the analysis
         dr_net(cnt_ch)%hso=0_ISP
      end if
   end do
case default
   write (6,*) 'number of river section > 1'
   write (6,*) 'only one river section allowed for vol_ar_hso calculation'
   stop
end select

write (6,*) 'main channel basin considered = ',id_ch_rs
write (6,*) 'maximum Horton Stream Order = ',n_hso
if (n_rs > 0_ISP) write (6,*) 'i_rs,j_rs',i_rs,j_rs

allocate(Z_org(N,M))
allocate(A_arr(n_hso))
allocate(hso_arr(n_hso))
allocate(V_arr(n_hso))
!allocate(V_mat(n_hso,n_hso))
allocate(V_mat(20,20))  !temporaneo, allocato come sopra da pb
!allocate(n_omega(n_hso,n_hso))
allocate(n_omega(20,20)) !temporaneo, allocato come sopra da pb
allocate(mean_A_arr(n_hso))
allocate(mean_V_arr(n_hso))
allocate(cnt_ci(n_hso)) ! channel 
allocate(cnt_mis(n_hso)) ! channel 
allocate(ch_fv(n_drnet))
allocate(rwa(M))

do cnt_hso=1,n_hso
   hso_arr(cnt_hso)=cnt_hso
   cnt_ci(cnt_hso)=0_ISP 
   cnt_mis(cnt_hso)=0_ISP   
   A_arr(cnt_hso)=0_IEP   
   V_arr(cnt_hso)=0_REP
   do cnt_col=1,n_hso
      V_mat(cnt_hso,cnt_col)=0_REP
      n_omega(cnt_hso,cnt_col)=0_ISP
   end do
end do


open(50,file='dtm_noDF.dat',status='old')

! loading the original DTM for the Upsolope Filled Volume calculation

rewind 50
do id_i=1,N
   read(50,*,iostat=ic) (rwa(id_j),id_j=1,M)
   select case(ic)
   case(:-1)
      write(6,*) "error when reading the file dtm_org.dat"
      stop
   case(0)
      do id_j=1,M
         if (rwa(id_j) > nodata) then
            Z_org(id_i,id_j)=rwa(id_j)
         end if
      end do
   case(1:)
      write(6,*) "insufficient data in the file Z_org.dat"        
      stop
   end select
end do
close (50)
deallocate(rwa)

do cnt_el=1,n_drnet 
   ch_fv(cnt_el)=0_REP
end do

cnt_hso_mis=0_ISP
! Cumulative values calculation
do curr_hso=1,n_hso
do cnt_el=1,n_drnet   
  if (dr_net(cnt_el)%hso == curr_hso) then
   el_fv=0_REP
   ! Horton stream order consistency check
   dr_net(cnt_el)%id_ch_out => dr_pt( dr_net(cnt_el)%id_end_pt )%id_ch
   if (dr_net(cnt_el)%hso == dr_net( dr_net(cnt_el)%id_ch_out )%hso) then
      if (dr_net(cnt_el)%hso > 0_ISP) then
         cnt_hso_mis=cnt_hso_mis+1_ISP
         cnt_mis(curr_hso)=cnt_mis(curr_hso)+1_ISP
         if (curr_hso < n_hso) then
         write(6,*) '----------------------------'
         write(6,*) 'Horton stream order mismatch'         
         write(6,*) 'channel numbers = ',cnt_el,dr_net(cnt_el)%id_ch_out
         write(6,*) 'hso = ',dr_net(cnt_el)%hso
         end if
      end if
   end if

   select case (n_rs)
   case (0)
      A_arr(curr_hso)=A_arr(curr_hso)+dr_pt( dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt )%A_in+1_IEP
      i_curr=dr_pt(dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt)%i
      j_curr=dr_pt(dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt)%j      
      cnt_ci(curr_hso)=cnt_ci(curr_hso)+1_ISP
      do cnt_pt=1,dr_net(cnt_el)%nel-1_ISP
         id_dr => dr_net(cnt_el)%id_pnts(cnt_pt)%id_pnt
         i_curr=dr_pt(id_dr)%i
         j_curr=dr_pt(id_dr)%j
         diff_Z=dr_pt(id_dr)%Z-Z_org(i_curr,j_curr)                
         el_fv=el_fv+real((diff_Z*delta_x*delta_y),REP) 
      end do
      ch_fv(cnt_el)=ch_fv(cnt_el)+el_fv
      V_arr(curr_hso)=V_arr(curr_hso)+ch_fv(cnt_el)      
      V_mat(curr_hso,curr_hso)=V_mat(curr_hso,curr_hso)+el_fv      
      n_omega(curr_hso,curr_hso)=n_omega(curr_hso,curr_hso)+1_ISP
      if (dr_net(cnt_el)%id_ch_out /= cnt_el) then      
         ch_fv(dr_net(cnt_el)%id_ch_out)=ch_fv(dr_net(cnt_el)%id_ch_out)+ch_fv(cnt_el)
         i_mat=curr_hso
         j_mat=dr_net(dr_net(cnt_el)%id_ch_out)%hso
         V_mat(i_mat,j_mat)=V_mat(i_mat,j_mat)+ch_fv(cnt_el)         
         n_omega(i_mat,j_mat)=n_omega(i_mat,j_mat)+1_ISP
      end if       
   case (1) 
      if  (dr_net(cnt_el)%hso > 0_ISP) then
        A_arr(curr_hso)=A_arr(curr_hso)+dr_pt( dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt )%A_in+1_IEP
        i_curr=dr_pt(dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt)%i
        j_curr=dr_pt(dr_net(cnt_el)%id_pnts(dr_net(cnt_el)%nel-1_ISP)%id_pnt)%j       
        cnt_ci(curr_hso)=cnt_ci(curr_hso)+1_ISP
        do cnt_pt=1,dr_net(cnt_el)%nel-1_ISP
         id_dr => dr_net(cnt_el)%id_pnts(cnt_pt)%id_pnt
         i_curr=dr_pt(id_dr)%i
         j_curr=dr_pt(id_dr)%j
         diff_Z=dr_pt(id_dr)%Z-Z_org(i_curr,j_curr)
         el_fv=el_fv+real((diff_Z*delta_x*delta_y),REP)                            
        end do   
        ch_fv(cnt_el)=ch_fv(cnt_el)+el_fv     
        V_arr(curr_hso)=V_arr(curr_hso)+ch_fv(cnt_el)        
        V_mat(curr_hso,curr_hso)=V_mat(curr_hso,curr_hso)+el_fv        
        n_omega(curr_hso,curr_hso)=n_omega(curr_hso,curr_hso)+1_ISP
        if (dr_net(cnt_el)%id_ch_out /= cnt_el) then      
           ch_fv(dr_net(cnt_el)%id_ch_out)=ch_fv(dr_net(cnt_el)%id_ch_out)+ch_fv(cnt_el)
           i_mat=curr_hso
           j_mat=dr_net(dr_net(cnt_el)%id_ch_out)%hso
           V_mat(i_mat,j_mat)=V_mat(i_mat,j_mat)+ch_fv(cnt_el)           
           n_omega(i_mat,j_mat)=n_omega(i_mat,j_mat)+1_ISP
        end if  
      end if
   end select

  end if
end do
end do

i_curr=dr_pt(dr_net(id_ch_rs)%id_pnts(dr_net(id_ch_rs)%nel-1_ISP)%id_pnt)%i
j_curr=dr_pt(dr_net(id_ch_rs)%id_pnts(dr_net(id_ch_rs)%nel-1_ISP)%id_pnt)%j
if (n_rs == 1_ISP) then
   A_arr(n_hso)=A_in_rs+1_IEP   
end if


cnt_hso_pos=0_ISP
! Mean calculation
do cnt_hso=1,n_hso
   if (cnt_ci(cnt_hso) > 0) then
      cnt_hso_pos=cnt_hso_pos+1_ISP      
      mean_A_arr(cnt_hso)=real(A_arr(cnt_hso),RSP)*(delta_x*delta_y)/real(cnt_ci(cnt_hso),RSP)      
      mean_V_arr(cnt_hso)=V_arr(cnt_hso)/real(cnt_ci(cnt_hso),RSP)
   else
      mean_A_arr(cnt_hso)=0_RSP      
      mean_V_arr(cnt_hso)=0_RSP
   end if
end do

! If a River Section is considered, the main channel could be an Horton order grater then
! the value that can obtained considering the basin closed to the Section considered.
! This is due to junction upslope the River section. 
if (n_rs  > 0_ISP .and. cnt_hso_pos < n_hso) then
   write(6,*) 'Max Horton Order greater than the max order of the river at the section considered'
   cnt_hso_pos=0_ISP
   do cnt_hso=1,n_hso
      if (cnt_ci(cnt_hso) > 0) then   
         cnt_hso_pos=cnt_hso_pos+1_ISP
         hso_arr(cnt_hso_pos)=cnt_hso_pos             
         cnt_ci(cnt_hso_pos)=cnt_ci(cnt_hso)
         A_arr(cnt_hso_pos)=A_arr(cnt_hso)
         mean_A_arr(cnt_hso_pos)=mean_A_arr(cnt_hso)
         V_arr(cnt_hso_pos)=V_arr(cnt_hso)
         mean_V_arr(cnt_hso_pos)=mean_V_arr(cnt_hso)
         cnt_mis(cnt_hso_pos)=cnt_mis(cnt_hso)
         do cnt_row=1,n_hso
            V_mat(cnt_row,cnt_hso_pos)=V_mat(cnt_row,cnt_hso)
            n_omega(cnt_row,cnt_hso_pos)=n_omega(cnt_row,cnt_hso)
         end do
      end if 
   end do
   dr_net(id_ch_rs)%hso=cnt_hso_pos   
   n_hso=cnt_hso_pos  
end if

write(fstr,'(i10)')n_hso
fstr='('//trim(adjustl(fstr))//'f20.2'//')'

write(istr,'(i10)')n_hso
istr='('//trim(adjustl(istr))//'i20'//')'


if (al ==  0_ISP) then
   open(49,file='vol_ar_hso_A.dat',status='unknown')
   open(50,file='vol_cont_hso_A.dat',status='unknown')
   open(51,file='n_omega_hso_A.dat',status='unknown')
else
   open(49,file='vol_ar_hso_L.dat',status='unknown')
   open(50,file='vol_cont_hso_L.dat',status='unknown')
   open(51,file='n_omega_hso_L.dat',status='unknown')
end if


write(49,*) '% Horton Stream Order'
write(49,*) '% Number of elements'
write(49,*) '% Total Upslope Area (m^2)'
write(49,*) '% Mean Upslope Area (m^2)'
write(49,*) '% Total Upslope Filled Volume (m^3)'
write(49,*) '% Mean Upslope Filled Volume (m^3)'
write(49,*) '% Number of mismatch'
write(49,istr) (hso_arr(cnt_hso),cnt_hso=1,n_hso)
write(49,istr) (cnt_ci(cnt_hso),cnt_hso=1,n_hso)
write(49,fstr) (real(A_arr(cnt_hso),RSP)*(delta_x*delta_y),cnt_hso=1,n_hso)
write(49,fstr) (mean_A_arr(cnt_hso),cnt_hso=1,n_hso)
write(49,fstr) (V_arr(cnt_hso),cnt_hso=1,n_hso)
write(49,fstr) (mean_V_arr(cnt_hso),cnt_hso=1,n_hso)
write(49,istr) (cnt_mis(cnt_hso),cnt_hso=1,n_hso)

do curr_hso=1,n_hso
   write(50,fstr) (V_mat(curr_hso,cnt_hso),cnt_hso=1,n_hso)
   write(51,istr) (n_omega(curr_hso,cnt_hso),cnt_hso=1,n_hso)
end do


close(49)
close(50)

write(6,*) 'Number of Horton order mismatch', cnt_hso_mis


deallocate(Z_org)
deallocate(A_arr)
deallocate(hso_arr)
deallocate(V_arr)
deallocate(V_mat)
deallocate(n_omega)
deallocate(mean_A_arr)
deallocate(mean_V_arr)
deallocate(cnt_ci) ! channel 
deallocate(cnt_mis) ! channel 
deallocate(ch_fv)

end subroutine vol_ar_hso