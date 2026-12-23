! --------------------------------------------
!
! GU - Geomorphic Units
! 
! Module
!
! --------------------------------------------

module tools

use kinds
use ShapeFile
use iso_fortran_env
implicit none

integer,parameter :: RSP = selected_real_kind(6,20)  ! Real Single (binary32) Precision 
integer,parameter :: REP = selected_real_kind(14,27) ! Real Extended (binary64) Precision 
integer,parameter :: ISP = selected_int_kind(9)  ! Integer Single (binary32) Precision 
integer,parameter :: IEP = selected_int_kind(12) ! Integer Extendend (binary64) Precision

! Header variables:
integer(i32)                                    :: N, M, cnt_perc, step, cnt_el
!integer(i32)                                    :: tw_pt_no_wr=0
integer(i32)                                    :: ch_main   ! questa varabile è da assegnare leggendo un header esterno (142821 per misa intero)
real(r32)                                       :: dx, dy, xllcorner, yllcorner, nodata
real(r32)                                       :: rs_x, rs_y
real(r32)                                       :: perc
real(r32)                                       :: min_slope=0.001   ! negativi 0.0001
integer(i32)                                    :: cnt_fifo, pos_fifo
integer(i64)                                    :: n_pt, n_net, n_node, n_link
integer(i64)                                    :: out_link
integer(i32), dimension(:),allocatable          :: fifo

type thalweg_point
    integer(i32)                                :: id_pt
    integer(i32)                                :: id_gu=0
    integer(i32)                                :: pos_node=0 ! posizione del punto diventato nodo in node 
    integer(i32)                                :: i
    integer(i32)                                :: j 
    real(r32)                                   :: z
    integer(i32)                                :: fldir
    integer(i32)                                :: fldir_ss
    integer(i32)                                :: A_in 
    real(r32)                                   :: upl
    real(r32)                                   :: dpl
    integer(i32)                                :: id_ch
    integer(i32)                                :: n_ptin 
    integer(i32), dimension(:), allocatable     :: id_ptin    ! id of the entry points linked
end type

type thalweg_net
    integer(i32)                                :: id_ch
    integer(i32)                                :: n_pt
    integer(i32)                                :: id_start
    integer(i32)                                :: id_end
    integer(i32)                                :: id_ch_out
    integer(i32)                                :: id_ch_main
    integer(i32)                                :: n_jun
    integer(i32)                                :: rs_upl=0
    integer(i32), dimension(:), allocatable     :: id_jun_el
end type

type nodes
    integer(i32)			                    :: id_node    
    integer(i32)			                    :: id_twpt    ! id coincidente con id di tw_pt
    integer(i32)			                    :: n_lkin=0
    integer(i32), dimension(:), allocatable	    :: id_lkin 
    integer(i32)			                    :: id_lkout=0
    real(r32)                                   :: Z          ! elevation of the node
    ! real(r32)                                 :: dpl        ! downslope path lngth
    integer(i32)                                :: dim_dac
    integer(i32), dimension(:), allocatable	    :: A 
    integer(i32), dimension(:), allocatable	    :: d 
    INTEGER(i32)                         	    :: ncell=0    !  GM 24/11/25 per risolvere baco curva dA
end type

type links
    integer(i32)                                :: id_link
    integer(i32)                                :: n_pt
    integer(i32), dimension(:), allocatable     :: id_pt     
    integer(i32)                                :: id_start   ! id riferiti agli elementi puntuali immagazzinati in node
    integer(i32)                                :: id_end     ! id riferiti agli elementi puntuali immagazzinati in node
    real(r32)                                   :: length
    real(r32)                                   :: slope
    integer(i32)                                :: dim_dac 
    integer(i32)                                :: rs_upl=0   ! river section upslope links
    integer(i32), dimension(:), allocatable	    :: A 
    integer(i32), dimension(:), allocatable	    :: d
    INTEGER(i32)                         	    :: ncell=0     !  GM 24/11/25 per risolvere baco curva dA
end type 

type(thalweg_point), dimension(:), allocatable  :: tw_pt
type(thalweg_net), dimension(:), allocatable    :: tw_net
type(nodes), dimension(:), allocatable          :: node
type(links), dimension(:), allocatable          :: link

contains

! Subroutine to read the LANDMARK Header Data:
subroutine rrow(row, ic)

character(len=*), intent(out)       :: row
integer(kind = i32), intent(out)    :: ic
integer(kind = i32)                 :: i

do
    read(317, "(a)",iostat = ic) row
    if (ic /= 0) return
    i = index(row, "=")
    if (i > 0) exit
end do
row = row(i+1:)

end subroutine rrow


! Subroutine for sorting:
subroutine sorting(p, n, arr_z, arr_id)

integer(int32), intent(in)                                  :: n, p
real(real32), intent(inout), dimension(:), allocatable      :: arr_z
integer(int32), intent(inout), dimension(:), allocatable    :: arr_id
real(real32)                                                :: temp_z
integer                                                     :: i, j, temp_id

! p = 1 ascending order
if (p == 1) then
    do i = 1, n-1
        do j = i+1, n
            if (arr_z(i) > arr_z(j)) then
                temp_z = arr_z(i)
                temp_id = arr_id(i)
                arr_z(i) = arr_z(j)
                arr_id(i) = arr_id(j)
                arr_z(j) = temp_z
                arr_id(j) = temp_id
            end if
        end do
    end do    
! p = -1 descending order
elseif (p == -1) then
    do i = 1, n-1
        do j = i+1, n
            if (arr_z(i) < arr_z(j)) then
                temp_z = arr_z(i)
                temp_id = arr_id(i)
                arr_z(i) = arr_z(j)
                arr_id(i) = arr_id(j)
                arr_z(j) = temp_z
                arr_id(j) = temp_id
            end if
        end do
    end do
endif

end subroutine sorting


! Subroutine for linear interpolation:
subroutine interplin(x_input, y_input, n_input, x_interpolati, y_interpolati, m_interpolati)

implicit none
real, dimension(:), intent(in)      :: x_input
integer, dimension(:), intent(in)   :: y_input 
integer, intent(in)                 :: n_input           ! Numero di punti dati
integer, dimension(:), intent(in)   :: x_interpolati     ! Punti x su cui interpolare
real, dimension(:), intent(out)     :: y_interpolati     ! Valori interpolati di y
integer, intent(in)                 :: m_interpolati     ! Numero di punti su cui interpolare
real                                :: slope, intercept
integer                             :: i, j

do j = 1, m_interpolati
    if (x_interpolati(j) < x_input(1)) then
        y_interpolati(j) = 0.00  
    elseif (x_interpolati(j) > x_input(n_input)) then
        y_interpolati(j) = y_input(n_input)
    cycle  
    end if
    do i = 1, n_input
        if (x_input(i) < x_interpolati(j) .and. x_interpolati(j) < x_input(i+1)) then
            slope = (y_input(i+1) - y_input(i)) / (x_input(i+1) - x_input(i))
            intercept = y_input(i) - slope*x_input(i)
            y_interpolati(j) = slope*x_interpolati(j) + intercept
            exit  
        elseif (x_interpolati(j) == x_input(i)) then
            y_interpolati(j) = y_input(i)
        end if
    end do
end do

end subroutine interplin


end module
