!-----------------------------------------------------------------------------
!
! Spatial p
!
!-----------------------------------------------------------------------------

subroutine spatial_p

use iso_fortran_env
use sgwf_mod

implicit none          

interface
   subroutine hmu_nd_mean(id_ptstart,mean_var)
   use iso_fortran_env
   use sgwf_mod
   implicit none 
   integer(int64), intent(IN) :: id_ptstart
   real(real64), intent(OUT) :: mean_var
   end subroutine
end interface

character(len=32) filename          

integer(int64) :: i, j, ic, id_tmp, s2l_link, n_pt_link
!integer(int64) :: i_metpar,j_metpar,ic
!real(int64) :: x_curr,y_curr

call load_mph('meteo/p/header_p.dat')
write (6, *) ''

cnt_perc=10
step=10

! In questa fase carichiamo sempre tutti gli istanti della simulazione.
do k=1,k_db
   write (filename, "(A14,I0,A4)") "meteo/p/p_",k,".dat"
   !write (filename, "(A14,I0,A4)") "meteo/p/p_",k,".asc"

   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      if (dtm_in(i_metpar,j_metpar) > 0.0D0) then
         tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
      else
         tw_pt(cnt_el)%var=0.0D0
      end if
   end do

!WRITE(6,*) 'CIAO1'


   deallocate(dtm_in)

   do cnt_nd=1,n_node
!WRITE(6,*) 'spatial_p'
!WRITE(6,*) 'cnt_nd,node(cnt_nd)%id_twpt', cnt_nd,node(cnt_nd)%id_twpt
      call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p(k))
! IF (k >= 37 .and. cnt_nd == 1) then
! WRITE(6,*) 'cnt_nd', cnt_nd
! WRITE(6,*) 'node(cnt_nd)%p(k)', node(cnt_nd)%p(k)
! end if
   end do

!WRITE(6,*) 'CIAO2'
!PAUSE

   do cnt_lk=1,n_link
      n_pt_link = link(cnt_lk)%n_pt
      s2l_link = link(cnt_lk)%id_pt(n_pt_link-1)
      call hmu_lk_mean(s2l_link, link(cnt_lk)%p(k))
      ! call hmu_lk_mean(link(cnt_lk)%id_pt(n_pt-1), link(cnt_lk)%p(k))
   end do

!WRITE(6,*) 'CIAO3'

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_p


!-----------------------------------------------------------------------------
!
! Spatial p Geographic Coordinates
!
!-----------------------------------------------------------------------------

subroutine spatial_p_gc

use iso_fortran_env
use sgwf_mod

implicit none          

! interface
!    subroutine hmu_nd_mean2(id_ptstart,mean_var)
!    use iso_fortran_env
!    use sgwf_mod
!    implicit none 
!    integer(int64), intent(IN) :: id_ptstart
!    real(real64), intent(OUT) :: mean_var
!    end subroutine
! end interface

character(len=512) :: row  
character(len=32) filename          

integer(int64) :: i,j,ic, ir, i_basin, id_tmp, s2l_link, n_pt_link
!integer(int64) :: i_metpar,j_metpar,ic
!real(int64) :: x_curr,y_curr

call load_mph('meteo/p/header_p.dat')
write (6, *) ''

cnt_perc=10
step=10

filename='meteo/p/i_basin.asc'
! filename='meteo/p/i_basin.dat'
open(203,file=filename,status='old')
rewind 203
allocate(dtm_i_basin(N,M))

read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"


do i=1,N
   read(203,*,iostat=ic) (dtm_i_basin(i,j),j=1,M)
   select case(ic)
   case(:-1)
      write(6,*) "error when reading the file ",filename
      stop
   case(0)

   case(1:)
      write(6,*) "insufficient data in the file ",filename
      stop
   end select
end do

close(203)

! WRITE(6,*) 'QUI'


! In questa fase carichiamo sempre tutti gli istanti della simulazione.
do k=1,k_db
!WRITE(6, *), 'k, k_db = ', k, k_db
   write (filename, "(A14,I0,A4)") "meteo/p/p_",k,".asc"

   ! write (filename, "(A14,I0,A4)") "meteo/p/p_",k,".dat"

   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))

read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(203,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

if (delta_x_metpar /= delta_y_metpar) then
   read(203,"(a)",iostat=ic) row ! read a comment line
   if (ic/=0) stop "error when reading the parameter file"
end if

   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
! IF (k == 1 .and. i_metpar == 17) then
! IF (k == 1) then
!     WRITE(6, *), 'dtm_in(i_metpar,1:M_metpar)', dtm_in(i_metpar,1:M_metpar)
! END IF
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

! WRITE(6,*) 'QUO'

   do cnt_el=1,n_pt

     i_basin=dtm_i_basin(tw_pt(cnt_el)%i,tw_pt(cnt_el)%j)
     ir=mod(i_basin,N_metpar)
      if (ir.ne.0) then
          i=ir
          j=(i_basin-i)/N_metpar+1
      else
          i=N_metpar
          j=i_basin/N_metpar
      end if

      i_metpar=i
      j_metpar=j

! WRITE(6,*) ' '
! WRITE(6,*) 'tw_pt(cnt_el)%i,tw_pt(cnt_el)%j',tw_pt(cnt_el)%i,tw_pt(cnt_el)%j
! WRITE(6,*) 'N_metpar,M_metpar',N_metpar,M_metpar
! WRITE(6,*) 'i_basin',i_basin
! WRITE(6,*) 'i_metpar,j_metpar',i_metpar,j_metpar
     !if (i_basin > 0.0) then
     if (i_metpar > 0 .and. j_metpar > 0) then

      if (dtm_in(i_metpar,j_metpar) > 0.0D0) then
         tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
      else
         tw_pt(cnt_el)%var=0.0D0
      end if
     else
         ! WRITE(6,*) 'i_basin < 0 '
         ! WRITE(6,*) 'i_basin',i_basin

         ! WRITE(6,*) ' '
         ! WRITE(6,*) 'tw_pt(cnt_el)%i,tw_pt(cnt_el)%j',tw_pt(cnt_el)%i,tw_pt(cnt_el)%j
         ! WRITE(6,*) 'N_metpar,M_metpar',N_metpar,M_metpar
         ! WRITE(6,*) 'i_basin',i_basin
         ! WRITE(6,*) 'i_metpar,j_metpar',i_metpar,j_metpar
     end if 


      
! IF (k == 1 .and. i_basin == 1259) then
!    WRITE(6,*), 'i_metpar, j_metpar', i_metpar, j_metpar
!    WRITE(6,*), 'tw_pt(cnt_el)%var', tw_pt(cnt_el)%var
! END IF
! IF (k >= 37 .and. cnt_el==20938570) WRITE(6,*) 'tw_pt(cnt_el)%var', tw_pt(20938570)%var
   end do

! WRITE(6,*) 'CIAO1'

   deallocate(dtm_in)


!WRITE(6,*) 'k',k
 !node(1)%p(k)=10.0

! WRITE(6,*) 'QUA'

   do cnt_nd=1,n_node
! WRITE(6,*) ''
! WRITE(6,*) 'cnt_nd,node(cnt_nd)%id_twpt', cnt_nd,node(cnt_nd)%id_twpt
!WRITE(6,*) 'node(cnt_nd)%A(node(cnt_nd)%dim_dac) = ',node(cnt_nd)%A(node(cnt_nd)%dim_dac)
      call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p(k))
      ! call hmu_nd_mean_cg(node(cnt_nd)%p(k))
! IF (k >= 37 .and. cnt_nd == 1) then
! WRITE(6,*) 'cnt_nd', cnt_nd
 !node(cnt_nd)%p(k)=10.0
!WRITE(6,*) 'node(cnt_nd)%p(k)', node(cnt_nd)%p(k)
! end if
   end do

! WRITE(6,*) 'cnt_nd',cnt_nd

   do cnt_lk=1,n_link
      n_pt_link = link(cnt_lk)%n_pt
      s2l_link = link(cnt_lk)%id_pt(n_pt_link-1)
      call hmu_lk_mean(s2l_link, link(cnt_lk)%p(k))
      ! call hmu_lk_mean(link(cnt_lk)%id_pt(n_pt-1), link(cnt_lk)%p(k))
   end do

! WRITE(6,*) 'cnt_lk',cnt_lk

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_p_gc



!-----------------------------------------------------------------------------
!
! Spatial p_a
!
!-----------------------------------------------------------------------------

subroutine spatial_p_a

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic, id_tmp
!integer(int64) :: i_metpar,j_metpar,ic
!real(int64) :: x_curr,y_curr

call load_mph('meteo/p_a/header_p_a.dat')
write (6, *) ''

cnt_perc=10
step=10

! In questa fase carichiamo sempre tutti gli istanti della simulazione.
do k=1,k_db
   write (filename, "(A14,I0,A4)") "meteo/p_a/p_a_",k,".dat"

   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do
         
   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt, node(cnt_nd)%p_a(k))
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1), link(cnt_lk)%p_a(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_p_a


!-----------------------------------------------------------------------------
!
! Spatial T_z1
!
!-----------------------------------------------------------------------------

subroutine spatial_T_z1

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic

call load_mph('meteo/T_z1/header_T_z1.dat')

cnt_perc=10
step=10

do k=1,k_db
   write (filename, "(A16,I0,A4)") "meteo/T_z1/T_z1_",k,".dat"
   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do

   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt,node(cnt_nd)%T_z1(k))
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1),link(cnt_lk)%T_z1(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_T_z1


!-----------------------------------------------------------------------------
!
! Spatial T_z2
!
!-----------------------------------------------------------------------------

subroutine spatial_T_z2

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic

call load_mph('meteo/T_z2/header_T_z2.dat')

cnt_perc=10
step=10

do k=1,k_db
   write (filename, "(A16,I0,A4)") "meteo/T_z2/T_z2_",k,".dat"
   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do

   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt,node(cnt_nd)%T_z2(k))
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1),link(cnt_lk)%T_z2(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_T_z2


!-----------------------------------------------------------------------------
!
! Spatial u_z1
!
!-----------------------------------------------------------------------------

subroutine spatial_u_z2

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic


call load_mph('meteo/u_z2/header_u_z2.dat')

cnt_perc=10
step=10

do k=1,k_db
   write (filename, "(A16,I0,A4)") "meteo/u_z2/u_z2_",k,".dat"
   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do

   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt,node(cnt_nd)%u_z2(k))  
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1),link(cnt_lk)%u_z2(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_u_z2


!-----------------------------------------------------------------------------
!
! Spatial e_z1
!
!-----------------------------------------------------------------------------

subroutine spatial_rh_z2

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic

call load_mph('meteo/rh_z2/header_rh_z2.dat')

cnt_perc=10
step=10

do k=1,k_db
   write (filename, "(A16,I0,A4)") "meteo/rh_z2/rh_z2_",k,".dat"
   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do

   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt,node(cnt_nd)%rh_z2(k)) 
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1),link(cnt_lk)%rh_z2(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_rh_z2


!-----------------------------------------------------------------------------
!
! Spatial Qn
!
!-----------------------------------------------------------------------------

subroutine spatial_Qn

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=32) filename          

integer(int64) :: i,j,ic

call load_mph('meteo/Qn/header_Qn.dat')

cnt_perc=10
step=10

do k=1,k_db
   write (filename, "(A12,I0,A4)") "meteo/Qn/Qn_",k,".dat"
   open(203,file=filename,status='old')
   rewind 203
   allocate(dtm_in(N_metpar,M_metpar))
   do i_metpar=1,N_metpar
      read(203,*,iostat=ic) (dtm_in(i_metpar,j_metpar),j_metpar=1,M_metpar)
      select case(ic)
      case(:-1)
         write(6,*) "error when reading the file ",filename
         stop
      case(0)

      case(1:)
         write(6,*) "insufficient data in the file ",filename
         stop
      end select
   end do

   close(203)

   do cnt_el=1,n_pt
      x_curr=xllcorner+real(tw_pt(cnt_el)%j)*delta_x-(delta_x/2)
      y_curr=yllcorner+real((N-tw_pt(cnt_el)%i))*delta_y+((delta_y/2))
      i_metpar=ceiling((yllcorner_metpar+N_metpar*delta_y_metpar-y_curr)/delta_y_metpar)
      j_metpar=ceiling((x_curr-xllcorner_metpar)/delta_x_metpar)
      tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
   end do

   deallocate(dtm_in)

   do cnt_nd=1,n_node
      call hmu_nd_mean(node(cnt_nd)%id_twpt,node(cnt_nd)%Qn(k))
   end do


   do cnt_lk=1,n_link
      call hmu_lk_mean(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt-1),link(cnt_lk)%Qn(k))
   end do

   perc=real(k)/real(k_db)
   if (floor(perc*100) >= cnt_perc) then   
      write(6,'(a,i6,a)') ''//achar(27)//'[38;2;253;252;187m ',int(cnt_perc),'% completed'//achar(27)//'[0m'
      cnt_perc=cnt_perc+step       
   end if

end do

end subroutine spatial_Qn


