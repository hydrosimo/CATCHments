!-----------------------------------------------------------------------------
!
! load meteo and parameter i_basin
!
! The subroutine reads i_basin rster of metereological and parameter variables
!
!-----------------------------------------------------------------------------
subroutine load_i_basin(filename)

use iso_fortran_env
use sgwf_mod

implicit none   

character(len=32) :: stringa
character(len=*) filename

integer(int64) :: i, j, ic

open(203,file=filename,status='old')
rewind 203

! L'header del raster dtm_i_basin dvorebbe essere uguale a quello del dtm 
! ad alta risoluzione
! si allocano le variabili in metpar solo temporaneamente 
! In questo caso M_metpar = M e N_metpar = N
! poi si usa i, j, N, M


! write(6,*) ''
! write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file i_basin...'//achar(27)//'[0m'
! write(6,*) ''


read(203,"(A5,I)",iostat=ic) stringa,M_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A5,I)",iostat=ic) stringa,N_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A9,F)",iostat=ic) stringa,xllcorner_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A9,F)",iostat=ic) stringa,yllcorner_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A8,F)",iostat=ic) stringa,delta_x_metpar
if (ic/=0) stop "error when reading the parameter file"
! read(203,"(A8,F)",iostat=ic) stringa,delta_y_metpar
! if (ic/=0) stop "error when reading the parameter file"
! read(203,"(A12,f10.2)",iostat=ic) stringa,nodata_metpar
read(203,"(A12,F)",iostat=ic) stringa,nodata_metpar
if (ic/=0) stop "error when reading the parameter file"

! write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m---------------------------------------------------------------------------'
! write(6,'(a,2x,i8)') 'Number of column, DEM size along the x-direction =  ', M_metpar
! write(6,'(a,i8)') 'Number of row, DEM size along the y-direction = ',N_metpar
! write(6,'(a,21x,f20.12)') 'X low left corner coordinate = ', xllcorner_metpar
! write(6,'(a,21x,f20.12)') 'Y low left corner coordinate = ', yllcorner_metpar
! write(6,'(a,13x,f10.2)') 'Grid spacing along the x-direction =   ', delta_x_metpar
! write(6,'(a,43x,f10.2)') 'NoData = ', nodata_metpar
! write(6,'(a)') '---------------------------------------------------------------------------'//achar(27)//'[0m'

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

! write(6,*) ''
! write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
! write(6,*) ''

end subroutine load_i_basin


!-----------------------------------------------------------------------------
!
! load meteo and parameter dtm
!
! The subroutine reads dtm raster of metereological and parameter variables
!
!-----------------------------------------------------------------------------
subroutine load_dtm(filename)

use iso_fortran_env
use sgwf_mod

implicit none   

character(len=32) :: stringa
character(len=*) filename

integer(int64) :: i, j, ic, ir, i_basin

open(203,file=filename,status='old')
rewind 203

read(203,"(A5,I)",iostat=ic) stringa,M_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A5,I)",iostat=ic) stringa,N_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A9,F)",iostat=ic) stringa,xllcorner_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A9,F)",iostat=ic) stringa,yllcorner_metpar
if (ic/=0) stop "error when reading the parameter file"
read(203,"(A8,F)",iostat=ic) stringa,delta_x_metpar
if (ic/=0) stop "error when reading the parameter file"
! read(203,"(A8,F)",iostat=ic) stringa,delta_y_metpar
! if (ic/=0) stop "error when reading the parameter file"
read(203,"(A12,f10.2)",iostat=ic) stringa,nodata_metpar
if (ic/=0) stop "error when reading the parameter file"

! write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m---------------------------------------------------------------------------'
! write(6,'(a,2x,i8)') 'Number of column M, DEM size along the x-direction =  ', M_metpar
! write(6,'(a,i8)') 'Number of row N, DEM size along the y-direction = ',N_metpar
! write(6,'(a,21x,f20.12)') 'X low left corner coordinate = ', xllcorner_metpar
! write(6,'(a,21x,f20.12)') 'Y low left corner coordinate = ', yllcorner_metpar
! write(6,'(a,13x,f10.2)') 'Grid spacing along the x-direction =   ', delta_x_metpar
! write(6,'(a,43x,f10.2)') 'NoData = ', nodata_metpar
! write(6,'(a)') '---------------------------------------------------------------------------'//achar(27)//'[0m'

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
     i_basin=dtm_i_basin(tw_pt(cnt_el)%i,tw_pt(cnt_el)%j)
     ir=mod(i_basin,N_metpar)
      if (ir.ne.0) then
          i=ir
          j=(i_basin-i)/N_metpar+1
      else
          i=N_metpar
          j=i_basin/N_metpar
      end if
! WRITE(6,*) 'i_basin, N_metpar, i, j: ',i_basin,N_metpar,i,j

      i_metpar=i
      j_metpar=j
           if (i_metpar > 0 .and. j_metpar > 0) then

      if (dtm_in(i_metpar,j_metpar) > 0.0D0) then
         tw_pt(cnt_el)%var=dtm_in(i_metpar,j_metpar)
      else
         tw_pt(cnt_el)%var=0.0D0
      end if
     else
         WRITE(6,*) 'i_metpar <= 0 .or. j_metpar <= 0 ',i_metpar,j_metpar
         stop
     end if
end do

deallocate(dtm_in)
!deallocate(dtm_i_basin)


end subroutine load_dtm



! Questa subroutine forse non serve più, la lascio per sicurezza e testimonianza 
! del fatto che questo file prima era load_mph.f90

!-----------------------------------------------------------------------------
!
! load meteo and parameter input file header
!
! The subroutine reads header of metereological and parameter variables
!
!-----------------------------------------------------------------------------
subroutine load_mph(filename)

use iso_fortran_env
use sgwf_mod

implicit none          

character(len=*) filename
character(len=512) :: row  

integer(real64) n_file, ic

n_file=244
open(n_file,file=filename,status='old')

read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m--------------------------------------------------------------'
write(6,'(a)') '! HEADER'
write(6,'(a)') '--------------------------------------------------------------'

write(6,*) ' '
call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_x"
read(row,*,iostat=ic) delta_x_metpar
if (ic/=0) then
   stop "error when reading the parameter file, delta_x"
end if
write(6,'(a,13x,f10.2)') 'Grid spacing along the x-direction =   ', delta_x_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_y"
read(row,*,iostat=ic) delta_y_metpar
if (ic/=0) then
   stop "error when reading the parameter file, delta_y"
end if
write(6,'(a,15x,f10.2)') 'Grid spacing along the y-direction = ', delta_y_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, N"
read(row,*,iostat=ic) N_metpar
if (ic/=0) then
   stop "error when reading the parameter file, N"
end if
write(6,'(a,2x,i8)') 'Number of row, DEM size along the y-direction =  ', N_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, M"
read(row,*,iostat=ic) M_metpar
if (ic/=0) then
   stop "error when reading the parameter file, M"
end if
write(6,'(a,i8)') 'Number of column, DEM size along the x-direction = ',M_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, xllcorner"
read(row,*,iostat=ic) xllcorner_metpar
if (ic/=0) then
   stop "error when reading the parameter file, xllcorner"
end if
write(6,'(a,21x,f20.12)') 'X low left corner coordinate = ', xllcorner_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, yllcorner"
read(row,*,iostat=ic) yllcorner_metpar
if (ic/=0) then
   stop "error when reading the parameter file, yllcorner"
end if
write(6,'(a,21x,f20.12)') 'Y low left corner coordinate = ', yllcorner_metpar

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, NoData"
read(row,*,iostat=ic) nodata_metpar
if (ic/=0) then
   stop "error when reading the parameter file, NoData"
end if
write(6,'(a,43x,f10.2)') 'NoData = ', nodata_metpar

close(n_file)

end subroutine load_mph