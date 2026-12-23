! --------------------------------------------
!
! HYDROcell (cell-RAS)
!
! Subroutine sort: allow us to create the
! sort an array in a descending order. There
! are 2 cycle: the first keep the first position 
! with the biggest value of array, the second (j)
! will move along the array to seek the value
! that is bigger than the first (i).
!
! --------------------------------------------

subroutine sort

use iso_fortran_env
use kinds
use ShapeFile
use tools
use dbf
use GestoreCampi

implicit none

integer(int32):: n, i, p
integer(int32), dimension(:), allocatable:: arr_id
real(real32), dimension(:), allocatable:: arr_z

n = size(node(:)%z)
arr_z = node(:)%z
arr_id = node(:)%id_node

! Sorting (1 = ascending order; -1 = descending order):
write(output_unit, '(a)') ''
call sorting(-1, n, arr_z, arr_id)
do i = 1, n
  write(output_unit, '(f8.3, i8)'), arr_z(i), arr_id(i)
end do

! FINAL UPDATE: 26/04/2024:
! abbiamo ordinato tutte le celle (z e id) avendo la possibilità di scegliere il verso di ordinamento (1, -1).
! Ora capire come andare avanti, se proseguire con la propagazione con muskingum direttamente o no.
! Sembra andare tutto per bene per ora... Sia struct, che tac, che sort.

end subroutine sort
