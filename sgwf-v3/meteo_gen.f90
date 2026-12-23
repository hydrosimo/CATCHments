!-----------------------------------------------------------------------------
!
! METEO GENereation
!
! The subroutine Load Meteorological data and generate an input binary file
! for rg.f90
!
!-----------------------------------------------------------------------------

program meteo_gen

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: ic
! real(real64) :: num
character(len=512) :: row, filename

! _uu: Unsteady Uniform; temporary variable used to load data stored in DAT file for assignement
real(real64), dimension(:), allocatable :: p_uu, p_a_uu, T_z1_uu, T_z2_uu, u_z2_uu, rh_z2_uu, Qn_uu

! write(6,*) ' '
! write(6,*) ''//achar(27)//'[38;2;123;160;93mMeteorological Varibales assignment...'//achar(27)//'[0m'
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
! METEOROLOGICAL Data
! --------------------------------------------------------------------------------

! Precipitation data
select case(input_p)
   case(:0)
      write(6,'(a)') "input_p flag must be 1, 2, 3, 4"
      stop

   case(1) ! Space and Time constant         
      write(6,*) ''//achar(27)//'[38;2;179;245;103mPrecipitation p assigned space and time constant...'//achar(27)//'[0m'
      do cnt_nd=1,n_node
         node(cnt_nd)%p(1)=p_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%p(1)=p_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103mPrecipitation p assigned space varying and time constant...'//achar(27)//'[0m'        
      allocate(dtm_i_basin(N,M))
      call load_i_basin("meteo\p\input_dhm\i_basin_p.asc")
      call load_dtm("meteo\p\input_dhm\p.asc")             
      ! call hmu_mean 
      do cnt_nd=1,n_node
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p(1))
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%p(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3)  ! Space constant and Time varying 
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Precipitation p assigned space constant and time varying...'//achar(27)//'[0m'              
      allocate(p_uu(k_db))      
      open(203,file='meteo\p\input_dhm\p.dat',status='old')   
      rewind 203
      do k=1,k_db         
         read(203,*,iostat=ic) p_uu(k)
         if (ic/=0) then
            stop "error when reading p.dat"
         end if
      end do
      close(203)     
      do cnt_nd=1,n_node
         node(cnt_nd)%p=p_uu
      end do
      do cnt_lk=1,n_link
        link(cnt_lk)%p=p_uu
      end do         
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
    
   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Precipitation p assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\p\input_dhm\i_basin_p.asc') 
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A20,I0,A4)") "meteo\p\input_dhm\p_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if    
         ! call hmu_mean 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p(k))         
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%p(k))
         end do
      end do
      deallocate(dtm_i_basin)      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
WRITE(6,*) 'NODE(20)_calcolo_p', node(20)%p(k_isim:k_fsim)
      
   case(5:)
      write(6,'(a)') "input_par parameters flag must be 1, 2, 3, 4"
      stop

end select  
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.

! Atmospheric Pressure
select case(input_p_a)
   case(:-1)
      write(6,'(a)') "input_p_a flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Atmospheric Pressure p_a not assigned"      
   
   case(1) ! Space and Time constant      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Atmospheric Pressure p_a assigned space and time constant...'//achar(27)//'[0m' 
      do cnt_nd=1,n_node
         node(cnt_nd)%p_a(1)=p_a_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%p_a(1)=p_a_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Atmospheric Pressure p_a assigned space varying and time constant...'//achar(27)//'[0m'    
      allocate(dtm_i_basin(N,M))
      call load_i_basin("meteo\p_a\input_dhm\i_basin_p_a.asc")
      call load_dtm('meteo\p_a\input_dhm\p_a.asc')             
      ! call hmu_mean 
      do cnt_nd=1,n_node
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p_a(1))         
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%p_a(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''     
  
   case(3) ! Space constant and Time varying   
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Atmospheric Pressure p_a assigned space constant and time varying...'//achar(27)//'[0m'      
      allocate(p_a_uu(k_db))      
      open(203,file='meteo\p_a\input_dhm\p_a.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) p_a_uu(k)
         if (ic/=0) then
            stop "error when reading p_a.dat"
         end if
      end do
      close(203)     
      do cnt_nd=1,n_node
         node(cnt_nd)%p_a=p_a_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%p_a=p_a_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Atmospheric Pressure p_a assigned space and time varying...'//achar(27)//'[0m'           
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\p_a\input_dhm\i_basin_p_a.asc') 
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A24,I0,A4)") "meteo\p_a\input_dhm\p_a_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         ! call hmu_mean 
         do cnt_nd=1,n_node         
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p_a(k))         
         end do
         do cnt_lk=1,n_link
             call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%p_a(k))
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

! Temperature z1
select case(input_T_z1)
   case(:-1)
      write(6,'(a)') "input_T_z1 flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Temperature z1 not assigned"      
   
   case(1) ! Space and Time constant      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z1 assigned space and time constant...'//achar(27)//'[0m'           
      do cnt_nd=1,n_node
         node(cnt_nd)%T_z1(1)=T_z1_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%T_z1(1)=T_z1_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z1 assigned space varying and time constant...'//achar(27)//'[0m'  
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\T_z1\input_dhm\i_basin_T_z1.asc')
      call load_dtm('meteo\T_z1\input_dhm\T_z1.asc')             
      ! call hmu_mean 
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%T_z1(1))         
      end do
      do cnt_lk=1,n_link
          call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%T_z1(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''     
  
   case(3) ! Space constant and Time varying      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z1 assigned space constant and time varying...'//achar(27)//'[0m'       
      allocate(T_z1_uu(k_db))      
      open(203,file='meteo\T_z1\input_dhm\T_z1.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) T_z1_uu(k)
         if (ic/=0) then
            stop "error when reading T_z1.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%T_z1=T_z1_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%T_z1=T_z1_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) '' 

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z1 assigned space and time varying...'//achar(27)//'[0m'           
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\T_z1\input_dhm\i_basin_T_z1.asc') 
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A26,I0,A4)") "meteo\T_z1\input_dhm\T_z1_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         ! call hmu_mean 
         do cnt_nd=1,n_node        
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%T_z1(k))         
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%T_z1(k))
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

! Temperature z2
select case(input_T_z2)
   case(:-1)
      write(6,'(a)') "input_T_z2 flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Temperature z2 not assigned"      
   
   case(1) ! Space and Time constant      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z2 assigned space and time constant...'//achar(27)//'[0m' 
      do cnt_nd=1,n_node
         node(cnt_nd)%T_z2(1)=T_z2_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%T_z2(1)=T_z2_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z2 assigned space varying and time constant...'//achar(27)//'[0m'   
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\T_z2\input_dhm\i_basin_T_z2.asc')
      call load_dtm('meteo\T_z2\input_dhm\T_z2.asc')             
      ! call hmu_mean 
      do cnt_nd=1,n_node
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%T_z2(1))
      end do
      do cnt_lk=1,n_link
         call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%T_z2(1))
      end do
      deallocate(dtm_i_basin)     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(3) ! Space constant and Time varying      
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z2 assigned space constant and time varying...'//achar(27)//'[0m'                
      allocate(T_z2_uu(k_db))      
      open(203,file='meteo\T_z2\input_dhm\T_z2.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) T_z2_uu(k)
         if (ic/=0) then
            stop "error when reading T_z2.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%T_z2=T_z2_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%T_z2=T_z2_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Temperature z2 assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\T_z2\input_dhm\i_basin_T_z2.asc') 
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A26,I0,A4)") "meteo\T_z2\input_dhm\T_z2_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if       
         ! call hmu_mean 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%T_z2(k))         
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%T_z2(k))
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

! Wind speed u_z2
select case(input_u_z2)
   case(:-1)
      write(6,'(a)') "input_u_z2 flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Wind speed u_z2 not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed u_z2 assigned space and time constant...'//achar(27)//'[0m'              
      do cnt_nd=1,n_node
         node(cnt_nd)%u_z2(1)=u_z2_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%u_z2(1)=u_z2_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed u_z2 assigned space varying and time constant...'//achar(27)//'[0m'   
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\u_z2\input_dhm\i_basin_u_z2.asc')
      call load_dtm('meteo\u_z2\input_dhm\u_z2.asc')      
      ! call hmu_mean 
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%u_z2(1))         
      end do
      do cnt_lk=1,n_link
          call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%u_z2(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''     
  
   case(3) ! Space constant and Time varying
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed u_z2 assigned space constant and time varying...'//achar(27)//'[0m'     
      allocate(u_z2_uu(k_db))      
      open(203,file='meteo\u_z2\input_dhm\u_z2.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) u_z2_uu(k)
         if (ic/=0) then
            stop "error when reading u_z2.dat"
         end if
      end do
      close(203)     
      do cnt_nd=1,n_node
         node(cnt_nd)%u_z2=u_z2_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%u_z2=u_z2_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed u_z2 assigned space and time varying...'//achar(27)//'[0m'           
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\u_z2\input_dhm\i_basin_u_z2.asc') 
      cnt_perc=10
      step=10
      do k=1,k_db
         write (filename, "(A26,I0,A4)") "meteo\u_z2\input_dhm\u_z2_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if
         ! call hmu_mean 
         do cnt_nd=1,n_node         
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%u_z2(k))         
         end do
         do cnt_lk=1,n_link
             call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%u_z2(k))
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

! Realtive Humidity rh_z2
select case(input_rh_z2)
   case(:-1)
      write(6,'(a)') "input_rh_z2 flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Realtive Humidity rh_z2 not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Realtive Humidity rh_z2 assigned space and time constant...'//achar(27)//'[0m'         
      do cnt_nd=1,n_node
         node(cnt_nd)%rh_z2(1)=rh_z2_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rh_z2(1)=rh_z2_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Realtive Humidity rh_z2 assigned space varying and time constant...'//achar(27)//'[0m'
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\rh_z2\input_dhm\i_basin_rh_z2.asc')
      call load_dtm('meteo\rh_z2\input_dhm\rh_z2.asc')            
      ! call hmu_mean 
      do cnt_nd=1,n_node         
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rh_z2(1))         
      end do
      do cnt_lk=1,n_link
          call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rh_z2(1))
      end do
      deallocate(dtm_i_basin)     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''
  
   case(3) ! Space constant and Time varying
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Realtive Humidity rh_z2 assigned space constant and time varying...'//achar(27)//'[0m'   
      allocate(rh_z2_uu(k_db))      
      open(203,file='meteo\rh_z2\input_dhm\rh_z2.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) rh_z2_uu(k)
         if (ic/=0) then
            stop "error when reading rh_z2.dat"
         end if
      end do
      close(203)   
      do cnt_nd=1,n_node
         node(cnt_nd)%rh_z2=rh_z2_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%rh_z2=rh_z2_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Realtive Humidity rh_z2 assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\rh_z2\input_dhm\i_basin_rh_z2.asc')
      cnt_perc=10
      step=10      
      do k=1,k_db
         write (filename, "(A28,I0,A4)") "meteo\rh_z2\input_dhm\rh_z2_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db) 
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if 
         ! call hmu_mean 
         do cnt_nd=1,n_node         
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%rh_z2(k))         
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%rh_z2(k))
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

! Net Radiation Qn
select case(input_Qn)
   case(:-1)
      write(6,'(a)') "input_Qn flag must be 0, 1, 2, 3, 4"
      stop
   
   case(0)
      write(6,*) "Net Radiation Qn not assigned"      
   
   case(1) ! Space and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed Qn assigned space and time constant...'//achar(27)//'[0m'             
      do cnt_nd=1,n_node
         node(cnt_nd)%Qn(1)=Qn_su    
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Qn(1)=Qn_su
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(2)  ! Space varying and Time constant
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Wind speed Qn assigned space-varying and time constant...'//achar(27)//'[0m'   
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\Qn\input_dhm\i_basin_Qn.asc')
      call load_dtm('meteo\Qn\input_dhm\Qn.asc')            
      ! call hmu_mean 
      do cnt_nd=1,n_node      
         call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Qn(1))         
      end do
      do cnt_lk=1,n_link
          call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Qn(1))
      end do
      deallocate(dtm_i_basin)
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''     
  
   case(3) ! Space constant and Time varying
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Net radiation Qn assigned space constant and time varying...'//achar(27)//'[0m'       
      allocate(Qn_uu(k_db))      
      open(203,file='meteo\Qn\input_dhm\Qn.dat',status='old')
      rewind 203
      do k=1,k_db
         read(203,*,iostat=ic) Qn_uu(k)
         if (ic/=0) then
            stop "error when reading Qn.dat"
         end if
      end do
      close(203)      
      do cnt_nd=1,n_node
         node(cnt_nd)%Qn=Qn_uu
      end do
      do cnt_lk=1,n_link
         link(cnt_lk)%Qn=Qn_uu
      end do
      write(6,*) ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
      write(6,*) ''

   case(4)  ! Space and Time varying     
      write(6,*) ''//achar(27)//'[38;2;179;245;103m Net radiation Qn assigned space and time varying...'//achar(27)//'[0m'            
      allocate(dtm_i_basin(N,M))
      call load_i_basin('meteo\Qn\input_dhm\i_basin_Qn.asc')
      cnt_perc=10
      step=10 
      do k=1,k_db
         write (filename, "(A22,I0,A4)") "meteo\Qn\input_dhm\Qn_",k,".asc"
         call load_dtm(filename)
         perc=real(k)/real(k_db)
         if (floor(perc*100) >= cnt_perc) then   
            write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
            cnt_perc=cnt_perc+step       
         end if      
         ! call hmu_mean 
         do cnt_nd=1,n_node
            call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%Qn(k))         
         end do
         do cnt_lk=1,n_link
            call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%Qn(k))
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

call save_met()


write(6,*) ''//achar(27)//'[38;2;123;160;93mmeteo_gen terminated'//achar(27)//'[0m'

end program meteo_gen


