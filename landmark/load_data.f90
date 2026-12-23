!-----------------------------------------------------------------------------
!
! LOAD_DATA
!
! The subroutine Load Data loads dtm data and header.
! It sorts also elevations in ascending order.
!
!-----------------------------------------------------------------------------

subroutine load_data

use pnt_net

implicit none

character(len=512) :: row
character(len=32) demfile
integer(kind=ISP) :: cnt_drpt, ir, ic, id_i, id_j, j, cnt_rs
real(kind=RSP), dimension(:), allocatable :: rwa

interface
  subroutine qsort_pt(nel,arr,brr)
  use pnt_net
  implicit none
  integer(IEP) nel
  type(Z_type), intent(inout), dimension(:) :: arr
  type(qoi_type), intent(inout), dimension(:) :: brr
  end subroutine qsort_pt
end interface


demfile='dtm.dat'

open(51,file='input_lm.dat',form="formatted",action="read")
open(203,file=demfile,status='old')


!-----------------------------------------------------------------------------
! Load Header data

read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m--------------------------------------------------------------'
write(6,'(a)') '! HEADER'
write(6,'(a)') '--------------------------------------------------------------'

write(6,*) ' '
call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_x"
read(row,*,iostat=ic) delta_x
if (ic/=0) then
   stop "error when reading the parameter file, delta_x"
end if
write(6,'(a,13x,f10.2)') 'Grid spacing along the x-direction =   ', delta_x

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_y"
read(row,*,iostat=ic) delta_y
if (ic/=0) then
   stop "error when reading the parameter file, delta_y"
end if
write(6,'(a,15x,f10.2)') 'Grid spacing along the y-direction = ', delta_y

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, N"
read(row,*,iostat=ic) N
if (ic/=0) then
   stop "error when reading the parameter file, N"
end if
write(6,'(a,2x,i8)') 'Number of row, DEM size along the y-direction =  ', N

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, M"
read(row,*,iostat=ic) M
if (ic/=0) then
   stop "error when reading the parameter file, M"
end if
write(6,'(a,i8)') 'Number of column, DEM size along the x-direction = ',M

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, xllcorner"
read(row,*,iostat=ic) xllcorner
if (ic/=0) then
   stop "error when reading the parameter file, xllcorner"
end if
write(6,'(a,21x,f10.2)') 'X low left corner coordinate = ', xllcorner

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, yllcorner"
read(row,*,iostat=ic) yllcorner
if (ic/=0) then
   stop "error when reading the parameter file, yllcorner"
end if
write(6,'(a,21x,f10.2)') 'Y low left corner coordinate = ', yllcorner

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, NoData"
read(row,*,iostat=ic) nodata
if (ic/=0) then
   stop "error when reading the parameter file, NoData"
end if
write(6,'(a,43x,f10.2)') 'NoData = ', nodata

read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"


write(6,'(a)') '--------------------------------------------------------------'
write(6,'(a)') '! LANDMARKS options'
write(6,'(a)') '--------------------------------------------------------------'

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, bas_flp"
read(row,*,iostat=ic) bas_flp
if (ic/=0) then
   stop "error when reading the parameter file, bas_flp"
end if
write(6,'(a,3x,i4)') 'Natural basin:0, Flood Plane:1 = ', bas_flp

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, length_th"
read(row,*,iostat=ic) length_th
if (ic/=0) then
   stop "error when reading the parameter file, length_th"
end if
write(6,'(a,21x,f10.2)') 'length_th = ', length_th

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, height_th"
read(row,*,iostat=ic) height_th
if (ic/=0) then
   stop "error when reading the parameter file, height_th"
end if
write(6,'(a,21x,f10.2)') 'height_th = ', height_th
!write(6,*) ' '

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, slope_th"
read(row,*,iostat=ic) slope_th
if (ic/=0) then
   stop "error when reading the parameter file, slope_th"
end if
write(6,'(a,22x,f10.2)') 'slope_th = ', slope_th

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, A_th"
read(row,*,iostat=ic) A_th
if (ic/=0) then
   stop "error when reading the parameter file, A_th"
end if
write(6,'(a,26x,f10.2)') 'A_th = ', A_th
ncell_th=A_th/delta_x/delta_y
write(6,'(a,22x,f10.2)') 'ncell_th = ', ncell_th

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, hso_th"
read(row,*,iostat=ic) hso_th
if (ic/=0) then
   stop "error when reading the parameter file, hso_th"
end if
write(6,'(a,21x,i10)') 'hso_th = ', hso_th

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, rn_tj"
read(row,*,iostat=ic) rn_tj
if (ic/=0) then
   stop "error when reading the parameter file, rn_tj"
end if
write(6,'(a,23x,i10)') 'rn_tj = ', rn_tj

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, n_rs"
read(row,*,iostat=ic) n_rs
if (ic/=0) then
   stop "error when reading the parameter file, n_rs"
end if
write(6,'(a,23x,i10)') 'n_rs = ', n_rs

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, al"
read(row,*,iostat=ic) al
if (ic/=0) then
   stop "error when reading the parameter file, al"
end if
write(6,'(a,25x,i10)') 'al = ', al


read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(51,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------'
write(6,'(a)') '! Saving options (NO: 0 | SHP only: 1 | BIN only: 2 | BIN and SHP: 3)'
write(6,'(a)') '---------------------------------------------------------------------'

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, drpt_save"
read(row,*,iostat=ic) drpt_save
if (ic/=0) then
   stop "error when reading the parameter file, drpt_save"
end if
write(6,'(a,5x,i8)') 'drpt_save = ', drpt_save

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, drnet_save"
read(row,*,iostat=ic) drnet_save
if (ic/=0) then
   stop "error when reading the parameter file, drnet_save"
end if
write(6,'(a,4x,i8)') 'drnet_save = ', drnet_save

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, endo_save"
read(row,*,iostat=ic) endo_save
if (ic/=0) then
   stop "error when reading the parameter file, endo_save"
end if
write(6,'(a,5x,i8)') 'endo_save = ', endo_save

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, saddle_save"
read(row,*,iostat=ic) saddle_save
if (ic/=0) then
   stop "error when reading the parameter file, saddle_save"
end if
write(6,'(a,3x,i8)') 'saddle_save = ', saddle_save

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, spill_save"
read(row,*,iostat=ic) spill_save
if (ic/=0) then
   stop "error when reading the parameter file, spill_save"
end if
write(6,'(a,4x,i8)') 'spill_save = ', spill_save

call rrow(row,ic)
!WRITE(6,*) 'row,ic',row,ic
if (ic/=0) stop "error when reading the parameter file, rdpt_save"
read(row,*,iostat=ic) rdpt_save
if (ic/=0) then
   write(6,*) 'ic = ', ic
   stop "error when reading the parameter file, rdpt_save, ic ="
end if
write(6,'(a,5x,i8)') 'rdpt_save = ', rdpt_save

call rrow(row,ic)
!WRITE(6,*) 'row,ic',row,ic
if (ic/=0) stop "error when reading the parameter file, rdnet_save"
read(row,*,iostat=ic) rdnet_save
if (ic/=0) then
   stop "error when reading the parameter file, rdnet_save"
end if
write(6,'(a,4x,i8)') 'rdnet_save = ', rdnet_save
write(6,*) ' '

write(6,'(a)') '--------------------------------------------------------------'//achar(27)//'[0m'

!-----------------------------------------------------------------------------

close (51)

if (n_rs > 0) then

   allocate(rs_x(n_rs))
   allocate(rs_y(n_rs))

   open(61,file='rs.dat',form="formatted",action="read")

   read(61,"(a)",iostat=ic) row ! read a comment line
   if (ic/=0) stop "error when reading the parameter file"
   read(61,"(a)",iostat=ic) row ! read a comment line
   if (ic/=0) stop "error when reading the parameter file"
   read(61,"(a)",iostat=ic) row ! read a comment line
   if (ic/=0) stop "error when reading the parameter file"
   
   do cnt_rs=1,n_rs
      write(6,*) ' '
      read(61,*,iostat=ic) rs_x(cnt_rs), rs_y(cnt_rs)
      if (ic/=0) then
          stop "error when reading river section coordinates"
      end if
      write(6,*) ''//achar(27)//'[38;2;160;73;80mRiver section coordinates =   ', rs_x(cnt_rs),rs_y(cnt_rs)
   end do


end if

close (61)

!-----------------------------------------------------------------------------
! Load DTM

allocate(mat_id(N*2-1,M*2-1)) ! double DTM resolution
allocate(dr_pt(N*M))
allocate(dr_pt_out(N*M))
allocate(rwa(M))
allocate(Zarr(N*M))
allocate(qoi(N*M))

write(6,*) ' '
write(6,'(a,16x,i10)') 'mat_id rows = ', size(mat_id,1)
write(6,'(a,13x,i10)') 'mat_id columns = ', size(mat_id,2)
write(6,'(a,7x,i10)') 'dr_pt size allocated = ', size(dr_pt)
write(6,*) ' '

call cpu_time(start_time)
call date_and_time(values = dt_start)

DO ir=1,size(mat_id,1)
   DO ic=1,size(mat_id,2)
      nullify(mat_id(ir,ic)%id_pnt)
   END DO
END DO

cnt_drpt=0
rewind 203
do id_i=1,N
   read(203,*,iostat=ic) (rwa(j),j=1,M)
   select case(ic)
   case(:-1)
      write(6,*) "error when reading the file ",demfile
      stop
   case(0)
      do id_j=1,M
         if (rwa(id_j) > nodata) then
            cnt_drpt=cnt_drpt+1           
            dr_pt(cnt_drpt)%i=id_i   ! DTM row
            dr_pt(cnt_drpt)%j=id_j   ! DTM column
            dr_pt(cnt_drpt)%Z=rwa(id_j) 
            dr_pt(cnt_drpt)%id_pnt=cnt_drpt  
            mat_id(id_i*2-1,id_j*2-1)%id_pnt => dr_pt(cnt_drpt)%id_pnt ! matrix of pointers
            dr_pt(cnt_drpt)%fldir => fldir_null;
            dr_pt(cnt_drpt)%A_in=0;
            dr_pt(cnt_drpt)%upl=0;
            dr_pt(cnt_drpt)%dpl=0;  
            dr_pt(cnt_drpt)%id_endo=0
            ! next to assigment are to have a qoi array where id_pnt are sorted in ascending elevations            
            Zarr(cnt_drpt)%Z => dr_pt(cnt_drpt)%Z
            qoi(cnt_drpt)%id_pnt => dr_pt(cnt_drpt)%id_pnt                   
            dr_pt_out(cnt_drpt)%Linflow=0 
            dr_pt_out(cnt_drpt)%Sinflow=0
            dr_pt_out(cnt_drpt)%sumdev=0
        end if
      end do
   case(1:)
      write(6,*) "insufficient data in the file ",demfile
      stop
   end select
end do
n_drpt=cnt_drpt  ! number of drainage points
write(6,'(a,3x,i10)') 'number of processed cells =',cnt_drpt
write(6,*)

close (203)
deallocate(rwa)
  
call qsort_pt(n_drpt,Zarr,qoi)

deallocate(Zarr)

call cpu_time(finish_time)
call date_and_time(values = dt_end)

elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m cpu time :', int(hours),'h',int(minutes),'m', & 
    seconds,'s'//achar(27)//'[0m'

start_time=real(dt_start(7))+real(dt_start(8))/1000_RSP+real(dt_start(6))*ms+real(dt_start(5))*sph
finish_time=real(dt_end(7))+real(dt_end(8))/1000_RSP+real(dt_end(6))*ms+real(dt_end(5))*sph
elapsed_time=finish_time-start_time
hours=elapsed_time/sph
minutes=mod(elapsed_time, sph)/ms
seconds=mod(minutes*ms, ms)
write(6,'(a,i4,a1,i3,a1,f6.2,a)') ''//achar(27)//'[38;2;10;156;253m wall-clock time :', int(hours),'h',int(minutes), &
    'm',seconds,'s'//achar(27)//'[0m'

end subroutine load_data




