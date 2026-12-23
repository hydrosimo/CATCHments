! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Subroutine load: allow us to load the 
! header and variables from LANDMARK.
!
! --------------------------------------------

subroutine load

use iso_fortran_env
use kinds
use ShapeFile
use tools
use dbf
use GestoreCampi

implicit none

character(len = 512) :: row, row_lm
integer(i32) :: ic, ic_lm
integer(i32) :: fldir
integer(i32) :: n_ptin
integer(i32) :: tmp_i32
integer(ISP), dimension(:), allocatable :: tmp_in
real(r32) :: tmp_r32

! Load LANDMARK Header data
write(output_unit, '(a)')      ''
write(output_unit, '(a)')      ' ------------------  HEADER  -----------------'

open(317, file='input_dhm.dat',form="formatted",action="read")

read(317, "(a)",iostat = ic) row  ! read a comment line
if (ic /= 0) stop "error when reading the parameter file"
read(317, "(a)",iostat = ic) row  ! read a comment line
if (ic /= 0) stop "error when reading the parameter file"
read(317, "(a)",iostat = ic) row  ! read a comment line
if (ic /= 0) stop "error when reading the parameter file"

call rrow(row, ic)
if (ic /= 0) stop "error when reading the parameter file, dx"
read(row, *,iostat = ic) dx
if (ic /= 0) then
   stop "error when reading the parameter file, dx"
end if
write(output_unit, '(a, 38x, f6.2, a)'), ' Grid resolution  =', dx, ' m'

call rrow(row, ic)
if (ic /= 0) stop "error when reading the parameter file, dy"
read(row, *,iostat = ic) dy
if (ic /= 0) then
   stop "error when reading the parameter file, dy"
end if
write(output_unit, '(a, 38x, f6.2, a)'), ' Grid resolution  =', dy, ' m'

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, N"
read(row,*,iostat=ic) N
if (ic/=0) then
   stop "error when reading the parameter file, N"
end if
write(output_unit,'(a, 2x, i8)') ' Number of row, DEM size along the y-direction =  ', N

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, M"
read(row,*,iostat=ic) M
if (ic/=0) then
   stop "error when reading the parameter file, M"
end if
write(output_unit,'(a, i8)') ' Number of column, DEM size along the x-direction = ', M

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, xllcorner"
read(row,*,iostat=ic) xllcorner
if (ic/=0) then
   stop "error when reading the parameter file, xllcorner"
end if
write(output_unit,'(a, 19x, f20.10)') ' X low left corner coordinate = ', xllcorner

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, yllcorner"
read(row,*,iostat=ic) yllcorner
if (ic/=0) then
   stop "error when reading the parameter file, yllcorner"
end if
write(output_unit,'(a, 19x,f20.10)') ' Y low left corner coordinate = ', yllcorner

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, nodata"
read(row,*,iostat=ic) nodata
if (ic/=0) then
   stop "error when reading the parameter file, nodata"
end if
write(output_unit,'(a, 41x,f20.10)') ' Nodata = ', nodata

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, ID main channel"
read(row,*,iostat=ic) ch_main
if (ic/=0) then
   stop "error when reading the parameter file, ID main channel"
end if
write(output_unit,'(a, 33x, i8)') ' ID main channel = ', ch_main

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, rs_x"
read(row,*,iostat=ic) rs_x
if (ic/=0) then
   stop "error when reading the parameter file, rs_x"
end if
write(output_unit,'(a, 16x, f20.10)') ' River section x-coordinate rs_x = ', rs_x

call rrow(row,ic)
if (ic/=0) stop "error when reading the parameter file, rs_y"
read(row,*,iostat=ic) rs_y
if (ic/=0) then
   stop "error when reading the parameter file, rs_y"
end if
write(output_unit,'(a, 16x, f20.10)') ' River section y-coordinate rs_y = ', rs_y


close(317)


! ----------------------------  LOADING DATA  -----------------------------------
! Load thalweg points binary file from LANDMARK
open(72,file='thalweg_pnt.bin',access='stream',status='old',form='unformatted')
read(72) n_pt
	
write(output_unit, '(a)')      ''
write(output_unit, '(a)')      ' --------------  THALWEG POINTS  -------------'
write(output_unit, '(a, i12)'), ' - number of elements:', n_pt

allocate(tw_pt(n_pt))

do cnt_el = 1, n_pt
   read(72) tw_pt(cnt_el)%id_pt
   read(72) tw_pt(cnt_el)%i
   read(72) tw_pt(cnt_el)%j
   read(72) tw_pt(cnt_el)%z
   read(72) tw_pt(cnt_el)%fldir
   read(72) tw_pt(cnt_el)%fldir_ss
   read(72) tw_pt(cnt_el)%a_in
   read(72) tw_pt(cnt_el)%upl
   read(72) tw_pt(cnt_el)%dpl
   ! read(72) tw_pt(cnt_el)%id_ch 
   read(72) tmp_i32
   read(72) tw_pt(cnt_el)%n_ptin
	! forse se viene da landmark n_ptin == 0 e quindi non legge
	! se n_ptin > 0 legge. In questo modo si possono rileggere i file
	! prodotti da questo programma in cui sono stati aggiunti id_ptin
	if (tw_pt(cnt_el)%n_ptin > 0) then
		allocate(tmp_in(tw_pt(cnt_el)%n_ptin))
		read(72) tmp_in(1:tw_pt(cnt_el)%n_ptin)
		deallocate(tmp_in)
	end if

   allocate(tw_pt(cnt_el)%id_ptin(tw_pt(cnt_el)%n_ptin))
   tw_pt(cnt_el)%n_ptin=0
	tw_pt(cnt_el)%id_ptin=0
	tw_pt(cnt_el)%dpl=anint(tw_pt(cnt_el)%dpl*1.0E4)/1.0E4
end do


! cnt_el=14843444
! WRITE(6,*) 'tw_pt(cnt_el)%id_pt',tw_pt(cnt_el)%id_pt
! WRITE(6,*) 'tw_pt(cnt_el)%i',tw_pt(cnt_el)%i
! WRITE(6,*) 'tw_pt(cnt_el)%j',tw_pt(cnt_el)%j
! WRITE(6,*) 'tw_pt(cnt_el)%z',tw_pt(cnt_el)%z
! WRITE(6,*) 'tw_pt(cnt_el)%fldir',tw_pt(cnt_el)%fldir
! WRITE(6,*) 'tw_pt(cnt_el)%fldir_ss',tw_pt(cnt_el)%fldir_ss
! WRITE(6,*) 'tw_pt(cnt_el)%a_in',tw_pt(cnt_el)%a_in
! WRITE(6,*) 'tw_pt(cnt_el)%upl',tw_pt(cnt_el)%upl
! WRITE(6,*) 'tw_pt(cnt_el)%dpl',tw_pt(cnt_el)%dpl
! WRITE(6,*) 'tw_pt(cnt_el)%pos_node',tw_pt(cnt_el)%pos_node
! WRITE(6,*) 'tw_pt(cnt_el)%n_ptin',tw_pt(cnt_el)%n_ptin
! WRITE(6,*) 'tw_pt(cnt_el)%id_ptin = ',tw_pt(cnt_el)%id_ptin


close(72)

do cnt_el = 1, n_pt
   fldir = tw_pt(cnt_el)%fldir_ss
	if (fldir > 0) then
!      tw_pt_no_wr=1
		n_ptin = tw_pt(fldir)%n_ptin+1
		tw_pt(fldir)%id_ptin(n_ptin) = tw_pt(cnt_el)%id_pt  
		tw_pt(fldir)%n_ptin = n_ptin							
	end if
end do

! Load thalweg network binary file from LANDMARK
open(37,file='thalweg_net.bin',access='stream',status='old',form='unformatted')
read(37) n_net

write(output_unit, '(a)')      ''
write(output_unit, '(a)')      ' -------------  THALWEG NETWORK  -------------'
write(output_unit, '(a, i12)'), ' - number of elements:', n_net

allocate(tw_net(n_net))

do cnt_el = 1, n_net
	read(37) tw_net(cnt_el)%id_ch    
	read(37) tw_net(cnt_el)%n_pt      
	read(37) tw_net(cnt_el)%id_start  
	read(37) tw_net(cnt_el)%id_end    
	read(37) tmp_r32  ! lunghezza 
	read(37) tw_net(cnt_el)%id_ch_out 
	read(37) tw_net(cnt_el)%id_ch_main
	tw_net(cnt_el)%id_ch_main=0
   read(37) tmp_r32  ! area
	tw_net(cnt_el)%n_jun = 0
end do  

close(37)

end subroutine load
