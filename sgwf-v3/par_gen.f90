!-----------------------------------------------------------------------------
!
! PARameter GENereation
!
! The subroutine loads parameters data and generate an input binary file
! for rg.f90
!
!-----------------------------------------------------------------------------

program par_gen

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: ic

character(len=512) :: row, filename

real(real64), dimension(:), allocatable :: rk_Storage_uu, rk_theta_up_uu, &     
     &  rk_theta_low_uu, h_uu, rl_min_uu, LAI_uu, Cc_uu, rn_uu, rm_uu, &
     &  psi_1_uu, rk_1_uu, Z_low_uu, Z_up_uu, theta_r_uu, rl_max_uu

real(real64), dimension(:), allocatable :: v_sf_uu, v_gwf_uu, &
     &  eQ_sf_outflow_uu, W_R0_sn_c_uu, P_R0_sn_c_uu, b1_sn_c_uu, d1_sn_c_uu, &
     &  b2_sn_c_uu, d2_sn_c_uu, Q_sf_outlet_i_uu, rkS_sf_c_uu


! write(6,*) ' '
! write(6,*) ''//achar(27)//'[38;2;123;160;93mParameters assignment...'//achar(27)//'[0m'
! write(6,*) ' '

call load_input()
call load_gmu()

! --------------------------------------------------------------------------------
! For each variable the chunk of code has the present structure:
!
! case 1 - Space and Time constant
! same constant value in SPACE and TIME
! 
! case 2 - Space varying and Time constant
! an ASC file matrix is loaded with values varying in SPACE. Same matrix for each 
! TIME step
!
! case 3 - Space constant and Time varying
! a DAT file array is loaded with values varying in TIME. 
!
! case 4 - Space and Time varying
! an ASC file matrix is loaded with values varying in SPACE. For each TIME step 
! a different ASC matrix is loaded
! --------------------------------------------------------------------------------


! --------------------------------------------------------------------------------
! RUNOFF GENERATION Parameters
! --------------------------------------------------------------------------------

! parameter: rk_Storage 
select case(input_rk_Storage)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_Storage assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_Storage(1)=rk_Storage_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_Storage(1)=rk_Storage_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_Storage assigned space varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_Storage/i_basin_rk_Storage.asc')
      call load_dtm('parameters/rk_Storage/rk_Storage.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_Storage(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_Storage(1))
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying 
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_Storage assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rk_Storage_uu(k_db))      
      open(203,file='parameters/rk_Storage/rk_Storage.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rk_Storage_uu(k)
         if (ic/=0) then
            stop "error when reading rk_Storage.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_Storage=rk_Storage_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_Storage=rk_Storage_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_Storage assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_Storage/i_basin_rk_Storage.asc')   
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rk_Storage/rk_Storage_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_Storage(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_Storage(k))
         end do
      end do          
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rk_theta_up
select case(input_rk_theta_up)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_up assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_theta_up(1)=rk_theta_up_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_theta_up(1)=rk_theta_up_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_up assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_theta_up/i_basin_rk_theta_up.asc')
      call load_dtm('parameters/rk_theta_up/rk_theta_up.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_theta_up(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_theta_up(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_up assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rk_theta_up_uu(k_db))      
      open(203,file='parameters/rk_theta_up/rk_theta_up.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rk_theta_up_uu(k)
         if (ic/=0) then
            stop "error when reading rk_theta_up.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_theta_up=rk_theta_up_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_theta_up=rk_theta_up_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_up assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_theta_up/i_basin_rk_theta_up.asc')   
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rk_theta_up/rk_theta_up_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_theta_up(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_theta_up(k))
         end do
      end do 
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rk_theta_low 
select case(input_rk_theta_low)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_low assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_theta_low(1)=rk_theta_low_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_theta_low(1)=rk_theta_low_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_low assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_theta_low/i_basin_rk_theta_low.asc')
      call load_dtm('parameters/rk_theta_low/rk_theta_low.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_theta_low(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_theta_low(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_low assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rk_theta_low_uu(k_db))      
      open(203,file='parameters/rk_theta_low/rk_theta_low.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rk_theta_low_uu(k)
         if (ic/=0) then
            stop "error when reading rk_theta_low.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_theta_low=rk_theta_low_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_theta_low=rk_theta_low_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_theta_low assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_theta_low/i_basin_rk_theta_low.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rk_theta_low/rk_theta_low_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_theta_low(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_theta_low(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: h
select case(input_h)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m h assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%h(1)=h_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%h(1)=h_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m h assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/h/i_basin_h.asc')
      call load_dtm('parameters/h/h.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%h(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%h(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m h assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(h_uu(k_db))      
      open(203,file='parameters/h/h.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) h_uu(k)
         if (ic/=0) then
            stop "error when reading h.dat"
         end if
      end do
      close(203)        
      do cnt_nd=1,n_node
         node(cnt_nd)%h=h_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%h=h_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m h assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/h/i_basin_h.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/h/h_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%h(k))
         end do
         do cnt_lk=1,n_link
             call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%h(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop                
end select       
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rl_min
select case(input_rl_min)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_min assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%rl_min(1)=rl_min_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rl_min(1)=rl_min_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_min assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rl_min/i_basin_rl_min.asc')
      call load_dtm('parameters/rl_min/rl_min.asc')               
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rl_min(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rl_min(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_min assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rl_min_uu(k_db))      
      open(203,file='parameters/rl_min/rl_min.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rl_min_uu(k)
         if (ic/=0) then
            stop "error when reading rl_min.dat"
         end if
      end do
      close(203)        
      do cnt_nd=1,n_node
         node(cnt_nd)%rl_min=rl_min_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rl_min=rl_min_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_min assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rl_min/i_basin_rl_min.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rl_min/rl_min_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rl_min(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rl_min(k))
         end do
      end do        
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop                 
end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: LAI
select case(input_LAI)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m LAI assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%LAI(1)=LAI_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%LAI(1)=LAI_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m LAI assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/LAI/i_basin_LAI.asc')
      call load_dtm('parameters/LAI/LAI.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%LAI(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%LAI(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m LAI assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(LAI_uu(k_db))      
      open(203,file='parameters/LAI/LAI.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) LAI_uu(k)
         if (ic/=0) then
            stop "error when reading LAI.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%LAI=LAI_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%LAI=LAI_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m LAI assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/LAI/i_basin_LAI.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/LAI/LAI_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if         
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%LAI(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%LAI(k))
         end do
      end do         
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop                
end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: Cc
select case(input_Cc)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Cc assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%Cc(1)=Cc_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Cc(1)=Cc_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Cc assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Cc/i_basin_Cc.asc')
      call load_dtm('parameters/Cc/Cc.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Cc(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Cc(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''


   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Cc assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(Cc_uu(k_db))      
      open(203,file='parameters/Cc/Cc.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) Cc_uu(k)
         if (ic/=0) then
            stop "error when reading Cc.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%Cc=Cc_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Cc=Cc_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Cc assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Cc/i_basin_Cc.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/Cc/Cc_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Cc(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Cc(k))
         end do
      end do  
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop                 
end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rn
select case(input_rn)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rn assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%rn(1)=rn_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rn(1)=rn_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rn assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rn/i_basin_rn.asc')
      call load_dtm('parameters/rn/rn.asc')              
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rn(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rn(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rn assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rn_uu(k_db))      
      open(203,file='parameters/rn/rn.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rn_uu(k)
         if (ic/=0) then
            stop "error when reading rn.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%rn=rn_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rn=rn_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rn assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rn/i_basin_rn.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rn/rn_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rn(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rn(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop                
end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rm
select case(input_rm)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rm assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%rm(1)=rm_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rm(1)=rm_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rm assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rm/i_basin_rm.asc')
      call load_dtm('parameters/rm/rm.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rm(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rm(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rm assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rm_uu(k_db))      
      open(203,file='parameters/rm/rm.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rm_uu(k)
         if (ic/=0) then
            stop "error when reading rm.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%rm=rm_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rm=rm_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rm assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rm/i_basin_rm.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rm/rm_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rm(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rm(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: psi_1
select case(input_psi_1)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m psi_1 assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%psi_1(1)=psi_1_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%psi_1(1)=psi_1_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m psi_1 assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/psi_1/i_basin_psi_1.asc')
      call load_dtm('parameters/psi_1/psi_1.asc')              
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%psi_1(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%psi_1(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m psi_1 assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(psi_1_uu(k_db))      
      open(203,file='parameters/psi_1/psi_1.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) psi_1_uu(k)
         if (ic/=0) then
            stop "error when reading psi_1.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%psi_1=psi_1_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%psi_1=psi_1_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m psi_1 assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/psi_1/i_basin_psi_1.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/psi_1/psi_1_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if           
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%psi_1(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%psi_1(k))
         end do
      end do         
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rK_1 
select case(input_rk_1)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_1 assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_1(1)=rk_1_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_1(1)=rk_1_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_1 assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_1/i_basin_rk_1.asc')
      call load_dtm('parameters/rk_1/rk_1.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_1(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_1(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_1 assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rk_1_uu(k_db))      
      open(203,file='parameters/rk_1/rk_1.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rk_1_uu(k)
         if (ic/=0) then
            stop "error when reading rk_1.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%rk_1=rk_1_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rk_1=rk_1_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rk_1 assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rk_1/i_basin_rk_1.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rk_1/rk_1_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rk_1(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rk_1(k))
         end do
      end do         
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: Z_low
select case(input_Z_low)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_low assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%Z_low(1)=Z_low_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Z_low(1)=Z_low_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_low assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Z_low/i_basin_Z_low.asc')
      call load_dtm('parameters/Z_low/Z_low.asc')              
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Z_low(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Z_low(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_low assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(Z_low_uu(k_db))      
      open(203,file='parameters/Z_low/Z_low.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) Z_low_uu(k)
         if (ic/=0) then
            stop "error when reading Z_low.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%Z_low=Z_low_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Z_low=Z_low_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_low assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Z_low/i_basin_Z_low.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/Z_low/Z_low_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Z_low(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Z_low(k))
         end do
      end do          
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: Z_up
select case(input_Z_up)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_up assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%Z_up(1)=Z_up_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Z_up(1)=Z_up_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_up assigned space-varying and time constant...'//achar(27)//'[0m'  
      call load_i_basin('parameters/Z_up/i_basin_Z_up.asc')
      call load_dtm('parameters/Z_up/Z_up.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Z_up(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Z_up(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_up assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(Z_up_uu(k_db))      
      open(203,file='parameters/Z_up/Z_up.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) Z_up_uu(k)
         if (ic/=0) then
            stop "error when reading Z_up.dat"
         end if
      end do
      close(203)       
      do cnt_nd=1,n_node
         node(cnt_nd)%Z_up=Z_up_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Z_up=Z_up_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Z_up assigned space and time varying...'//achar(27)//'[0m'            
      call load_i_basin('parameters/Z_up/i_basin_Z_up.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/Z_up/Z_up_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Z_up(k))
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Z_up(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: theta_r
select case(input_theta_r)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m theta_r assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%theta_r(1)=theta_r_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%theta_r(1)=theta_r_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m theta_r assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/theta_r/i_basin_theta_r.asc')
      call load_dtm('parameters/theta_r/theta_r.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%theta_r(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%theta_r(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m theta_r assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(theta_r_uu(k_db))      
      open(203,file='parameters/theta_r/theta_r.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) theta_r_uu(k)
         if (ic/=0) then
            stop "error when reading theta_r.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%theta_r=theta_r_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%theta_r=theta_r_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m theta_r assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/theta_r/i_basin_theta_r.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/theta_r/theta_r_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%theta_r(k))
         end do
         do cnt_lk=1,n_link
           call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%theta_r(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rl_max
select case(input_rl_max)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_max assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_nd=1,n_node
         node(cnt_nd)%rl_max(1)=rl_max_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rl_max(1)=rl_max_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_max assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rl_max/i_basin_rl_max.asc')
      call load_dtm('parameters/rl_max/rl_max.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rl_max(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rl_max(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_max assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rl_max_uu(k_db))      
      open(203,file='parameters/rl_max/rl_max.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) rl_max_uu(k)
         if (ic/=0) then
            stop "error when reading rl_max.dat"
         end if
      end do
      close(203)        
      do cnt_nd=1,n_node
         node(cnt_nd)%rl_max=rl_max_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rl_max=rl_max_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rl_max assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rl_max/i_basin_rl_max.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rl_max/rl_max_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if   
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rl_max)
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rl_max)
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
  
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select  
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! --------------------------------------------------------------------------------
! IUH Parameters
! --------------------------------------------------------------------------------

! parameter: v_sf
select case(input_v_sf)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_sf assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%v_sf(1)=v_sf_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%v_sf(1)=v_sf_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_sf assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/v_sf/i_basin_v_sf.asc')
      call load_dtm('parameters/v_sf/v_sf.asc')              
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%v_sf(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%v_sf(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_sf assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(v_sf_uu(k_db))      
      open(203,file='parameters/v_sf/v_sf.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) v_sf_uu(k)
         if (ic/=0) then
            stop "error when reading v_sf.dat"
         end if
      end do
      close(203)        
      do cnt_nd=1,n_node
         node(cnt_nd)%v_sf=v_sf_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%v_sf=v_sf_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_sf assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/v_sf/i_basin_v_sf.asc')   
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/v_sf/v_sf_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if       
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%v_sf(k))
         end do
         do cnt_lk=1,n_link
           call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%v_sf(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select 
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: v_gwf
select case(input_v_gwf)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_gwf assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%v_gwf(1)=v_gwf_su       
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%v_gwf(1)=v_gwf_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_gwf assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/v_gwf/i_basin_v_gwf.asc')
      call load_dtm('parameters/v_gwf/v_gwf.asc')             
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%v_gwf(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%v_gwf(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_gwf assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(v_gwf_uu(k_db))      
      open(203,file='parameters/v_gwf/v_gwf.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) v_gwf_uu(k)
         if (ic/=0) then
            stop "error when reading v_gwf.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%v_gwf=v_gwf_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%v_gwf=v_gwf_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m v_gwf assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/v_gwf/i_basin_v_gwf.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/v_gwf/v_gwf_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if       
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%v_gwf(k))
         end do
         do cnt_lk=1,n_link
           call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%v_gwf(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! --------------------------------------------------------------------------------
! SURFACE FLOW Parameters
! --------------------------------------------------------------------------------

! parameter: eQ_sf_outflow
select case(input_eQ_sf_outflow)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m eQ_sf_outflow assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_lk=1,n_link
         link(cnt_lk)%eQ_sf_outflow(1)=eQ_sf_outflow_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m eQ_sf_outflow assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/eQ_sf_outflow/i_basin_eQ_sf_outflow.asc')
      call load_dtm('parameters/eQ_sf_outflow/eQ_sf_outflow.asc')              
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%eQ_sf_outflow(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m eQ_sf_outflow assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(eQ_sf_outflow_uu(k_db))      
      open(203,file='parameters/eQ_sf_outflow/eQ_sf_outflow.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) eQ_sf_outflow_uu(k)
         if (ic/=0) then
            stop "error when reading eQ_sf_outflow.dat"
         end if
      end do
      close(203)      
      allocate(link(cnt_lk)%eQ_sf_outflow(k_isim:k_fsim))  
      do cnt_lk=1,n_link
         link(cnt_lk)%eQ_sf_outflow=eQ_sf_outflow_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m eQ_sf_outflow assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/eQ_sf_outflow/i_basin_eQ_sf_outflow.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/eQ_sf_outflow/eQ_sf_outflow_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if       
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%eQ_sf_outflow(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop               
end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: W_R0_sn_c
select case(input_W_R0_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m W_R0_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%W_R0_sn_c(1)=W_R0_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m W_R0_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/W_R0_sn_c/i_basin_W_R0_sn_c.asc')
      call load_dtm('parameters/W_R0_sn_c/W_R0_sn_c.asc')              
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%W_R0_sn_c(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m W_R0_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(W_R0_sn_c_uu(k_db))      
      open(203,file='parameters/W_R0_sn_c/W_R0_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) W_R0_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading W_R0_sn_c.dat"
         end if
      end do
      close(203)      
      do cnt_lk=1,n_link
         link(cnt_lk)%W_R0_sn_c=W_R0_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m W_R0_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/W_R0_sn_c/i_basin_W_R0_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/W_R0_sn_c/W_R0_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%W_R0_sn_c(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: P_R0_sn_c
select case(input_P_R0_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m P_R0_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%P_R0_sn_c(1)=P_R0_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m P_R0_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/P_R0_sn_c/i_basin_P_R0_sn_c.asc')
      call load_dtm('parameters/P_R0_sn_c/P_R0_sn_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%P_R0_sn_c(k))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m P_R0_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(P_R0_sn_c_uu(k_db))      
      open(203,file='parameters/P_R0_sn_c/P_R0_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) P_R0_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading P_R0_sn_c.dat"
         end if
      end do
      close(203)       
      do cnt_lk=1,n_link
         link(cnt_lk)%P_R0_sn_c=P_R0_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m P_R0_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/P_R0_sn_c/i_basin_P_R0_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/P_R0_sn_c/P_R0_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if      
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%P_R0_sn_c(k))
         end do
      end do 
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: b1_sn_c
select case(input_b1_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b1_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%b1_sn_c(1)=b1_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b1_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/b1_sn_c/i_basin_b1_sn_c.asc')
      call load_dtm('parameters/b1_sn_c/b1_sn_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%b1_sn_c(k))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b1_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(b2_sn_c_uu(k_db))      
      open(203,file='parameters/b1_sn_c/b1_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) b1_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading b1_sn_c.dat"
         end if
      end do
      close(203)       
      do cnt_lk=1,n_link
         link(cnt_lk)%b2_sn_c=b1_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b1_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/b1_sn_c/i_basin_b1_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/b1_sn_c/b1_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if       
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%b1_sn_c(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: d1_sn_c
select case(input_d1_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d1_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%d1_sn_c(1)=d1_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d1_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/d1_sn_c/i_basin_d1_sn_c.asc')
      call load_dtm('parameters/d1_sn_c/d1_sn_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%d1_sn_c(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d1_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(d1_sn_c_uu(k_db))      
      open(203,file='parameters/d1_sn_c/d1_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) d1_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading d1_sn_c.dat"
         end if
      end do
      close(203)      
      do cnt_lk=1,n_link
         link(cnt_lk)%d1_sn_c=d1_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d1_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/d1_sn_c/i_basin_d1_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/d1_sn_c/d1_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%d1_sn_c(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: b2_sn_c
select case(input_b2_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b2_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%b2_sn_c(1)=b2_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b2_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/b2_sn_c/i_basin_b2_sn_c.asc')
      call load_dtm('parameters/b2_sn_c/b2_sn_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%b2_sn_c(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b2_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(b2_sn_c_uu(k_db))      
      open(203,file='parameters/b2_sn_c/b2_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) b2_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading b2_sn_c.dat"
         end if
      end do
      close(203)       
      do cnt_lk=1,n_link
         link(cnt_lk)%b2_sn_c=b2_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m b2_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/b2_sn_c/i_basin_b2_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/b2_sn_c/b2_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if        
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%b2_sn_c(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: d2_sn_c
select case(input_d2_sn_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d2_sn_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%d2_sn_c(1)=d2_sn_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d2_sn_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/d2_sn_c/i_basin_d2_sn_c.asc')
      call load_dtm('parameters/d2_sn_c/d2_sn_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%d2_sn_c(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d2_sn_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(d2_sn_c_uu(k_db))      
      open(203,file='parameters/d2_sn_c/d2_sn_c.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) d2_sn_c_uu(k)
         if (ic/=0) then
            stop "error when reading d2_sn_c.dat"
         end if
      end do
      close(203)        
      do cnt_lk=1,n_link
         link(cnt_lk)%d2_sn_c=d2_sn_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m d2_sn_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/d2_sn_c/i_basin_d2_sn_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/d2_sn_c/d2_sn_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%d2_sn_c(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: Q_sf_outlet_i
select case(input_Q_sf_outlet_i)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Q_sf_outlet_i assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%Q_sf_outlet_i(1)=Q_sf_outlet_i_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Q_sf_outlet_i assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Q_sf_outlet_i/i_basin_Q_sf_outlet_i.asc')
      call load_dtm('parameters/Q_sf_outlet_i/Q_sf_outlet_i.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Q_sf_outlet_i(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Q_sf_outlet_i assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(Q_sf_outlet_i_uu(k_db))      
      open(203,file='parameters/Q_sf_outlet_i/Q_sf_outlet_i.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) Q_sf_outlet_i_uu(k)
         if (ic/=0) then
            stop "error when reading Q_sf_outlet_i.dat"
         end if
      end do
      close(203)      
      do cnt_lk=1,n_link
         link(cnt_lk)%Q_sf_outlet_i=Q_sf_outlet_i_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Q_sf_outlet_i assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/Q_sf_outlet_i/i_basin_Q_sf_outlet_i.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db      
         write (filename, "(A33,I0,A4)") "parameters/Q_sf_outlet_i/Q_sf_outlet_i_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if  
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Q_sf_outlet_i(k))
         end do
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! parameter: rkS_sf_c
select case(input_rkS_sf_c)
   case(:-1)
      write(6,'(a)') "input_par Parameters flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,'(a)') "Parameters not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rkS_sf_c assigned space and time constant...'//achar(27)//'[0m'          
      do cnt_lk=1,n_link
         link(cnt_lk)%rkS_sf_c(1)=rkS_sf_c_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rkS_sf_c assigned space-varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rkS_sf_c/i_basin_rkS_sf_c.asc')
      call load_dtm('parameters/rkS_sf_c/rkS_sf_c.asc')             
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rkS_sf_c(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying  
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rkS_sf_c assigned space constant and time-varying...'//achar(27)//'[0m'        
      allocate(rkS_sf_c_uu(k_db))      
      open(203,file='parameters/rkS_sf_c/rkS_sf_c.dat',status='old')
      rewind 203
      do k=1,k_db
            read(203,*,iostat=ic) rkS_sf_c_uu(k)
         if (ic/=0) then
            stop "error when reading rkS_sf_c.dat"
         end if
      end do
      close(203)      
      do cnt_lk=1,n_link
         link(cnt_lk)%rkS_sf_c=rkS_sf_c_uu
      end do   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m rkS_sf_c assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('parameters/rkS_sf_c/i_basin_rkS_sf_c.asc')   
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A33,I0,A4)") "parameters/rkS_sf_c/rkS_sf_c_",k,".asc"          
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if        
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rkS_sf_c(k))
         end do
      end do 
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
   
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 0, 1, 2, 3, 4"
      stop 

end select
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

call save_par()


write(6,*) ''//achar(27)//'[38;2;123;160;93mpar_gen terminated'//achar(27)//'[0m'

end program par_gen


