!-----------------------------------------------------------------------------
!
! PNT_NET
!
! module PoiNT and NETwork
!
! In the module are defined the common varibales and derived data types 
! used in the RIDGLINE main program and its subroutines
!
!-----------------------------------------------------------------------------

module pnt_net   ! point and network

implicit none

!private

! Variables declaration

integer,parameter :: RSP = selected_real_kind(6,20) ! Real Single (binary32) Precision 
integer,parameter :: REP = selected_real_kind(14,27) ! Real Extended (binary64) Precision 
integer,parameter :: ISP = selected_int_kind(9)  ! Integer Single (binary32) Precision 
integer,parameter :: IEP = selected_int_kind(12) ! Integer Extendend (binary64) Precision 


integer(kind=ISP) :: N, M, i_shift, j_shift
integer(kind=IEP) :: n_drpt, n_drnet, n_enpt, n_rdpnt, n_sdlpt, n_outnet, n_rdnet, rn_tj
integer(kind=ISP) :: ffss, drpt_save, drnet_save, rdpt_save, rdnet_save
integer(kind=ISP) :: endo_save, saddle_save, spill_save 
integer(kind=ISP) :: endo_save_curr, saddle_save_curr, spill_save_curr
integer(kind=ISP), target :: fldir_null=0, id_end_null=0, id_out_null=0
integer(kind=ISP) :: n_recurs, cnt_fifo, pos_fifo, cnt_rd, cnt_rdel
integer(kind=ISP) :: bas_flp, hso_th
integer(kind=ISP) :: al  ! area length main channel choice
integer(kind=ISP) :: n_rs  ! number of gauge sections, if > 0 will read rs.dat
integer(kind=ISP), dimension(:), allocatable :: fifo_q
integer(kind=ISP) :: dt_start(8), dt_end(8), dt_start_tot(8), dt_end_tot(8)
real (kind=RSP) :: cnt_perc, step=10
real(kind=RSP) :: delta_x, delta_y, xllcorner, yllcorner, nodata
real(kind=RSP), parameter :: infin=10e10
real (kind=RSP) :: max_Zs, Zcurr, max_Z
real (kind=RSP) :: start_time, finish_time, elapsed_time, hours, minutes, seconds
real (kind=RSP) :: start_time_tot, finish_time_tot, elapsed_time_tot
real (kind=RSP) :: sph=3600, ms=60
real (kind=RSP) :: perc
real (kind=RSP) :: length_th, slope_th, height_th, A_th, ncell_th, max_loc_slope_th
real (kind=RSP), dimension(:), allocatable :: rs_x, rs_y


! Derived data types


type aop_pnt   ! array of pointer
     integer (ISP), pointer :: id_pnt
end type

type aop_ch   ! array of pointer
     integer (ISP), pointer :: id_ch
end type

type aop_rl   ! array of pointer
     integer (ISP), pointer :: id_rl
end type

type qoi_type
    integer (ISP), pointer :: id_pnt
end type

type Z_type
    real (RSP), pointer :: Z
end type

type mat_type
    integer (ISP), pointer :: id_pnt
end type


!!!! dr_pt: drainage points

type dr_pt_type
    integer (ISP) :: i                 ! target di vettori di pointer di dr_net
    integer (ISP) :: j                 ! target di vettori di pointer di dr_net
    !real (RSP), pointer :: Z           ! una volta riempito dealloco DTM
    real (RSP) :: Z                    ! una volta riempito dealloco DTM
    integer (ISP) :: id_pnt            ! mat_id => dr_pt()%id_pnt
    integer (ISP), pointer :: fldir    ! flow direction, index of outflow point
    integer (ISP), pointer :: fldir_ss ! flow direction endorheic saddle spill, index of outflow point
    integer (ISP) :: A_in              ! inflow area expressed in cells number;  verificare se serve effettivamente
    real (RSP) :: upl                  ! upslope path lenght;
    real (RSP) :: dpl                  ! downslope path lenght;
    integer (ISP), pointer :: id_ch    ! id of the channel to which it belongs;   ! EX id_net
    integer (ISP) ::  id_endo ! id in the endo_pt ;  => endo_pt%id_eo
    integer (ISP) :: ninf=0_ISP        ! number of inflow points;  L'ho spostato da dr_pt_outflow_type perchè mi serve per saddle spill
    !integer (ISP) :: junc=0_ISP        ! = 0 no junction point; = 1 junction point. Needed to define ridgelines 
! vedere se servono pi� avanti, anche se alcuni serviranno sicuramente

! .nrdpt     : number of cardinal infinity ridgeline points
! .id_rdpt   : id infinity ridgeline points   
end type

!variables needed only in drainage network construction then deallocated to empty memory space
type dr_pt_outflow_type
    !integer (ISP) :: ninf=0_ISP      ! number of inflow points;
    type(aop_pnt),dimension(:), pointer :: inflow    ! array max dim 8, indexes of inflow points ORIGINALE    
    !integer (ISP), dimension(8) ::  Ainflow=0_ISP   ! array area expressed in number of cells of each path inflow current cell
    real (RSP), dimension(8) ::  Linflow=0_RSP   ! array upl of each path inflow current cell
    real (RSP), dimension(8) ::  Sinflow=0_RSP   ! sum deviation of each path inflow current cell
    real (RSP) :: sumdev=0_RSP    ! sum of upslope deviations for D8-LTD
  !  integer (ISP) :: Ainflow   
end type

!variables needed only in drainage network saddle spill construction then deallocated to empty memory space
type dr_pt_inflow_type
    integer (ISP) :: ninf=0_ISP    
    !type(aop_ch),dimension(:), pointer :: inflow    ! array max dim 8, indexes of inflow channels
    integer (ISP), dimension(:), allocatable :: inflow    ! array max dim 8, indexes of inflow channels
end type

!!!!! dr_net: drainage network

type dr_net_type
    integer (ISP) :: id_ch=0_ISP     ! id of the element (channel), actually is a target   
    integer (ISP) :: nel                ! number of points of of the channel
    type(aop_pnt), dimension(:), pointer :: id_pnts  ! array of pointer, each points to the point in the dr_pt     
    integer (ISP), pointer :: id_start_pt  ! it points to the start point 
    integer (ISP), pointer :: id_end_pt    ! it points to the end point 
    real (RSP) :: length                ! length of the polyline
    integer (ISP), pointer :: id_ch_out    ! id of the main stream channel
    integer (ISP) :: n_jun              ! number of tributaries
    type(aop_ch), dimension(:), pointer :: id_in    ! id of tribuatiries channels
    integer (ISP) :: n_path             ! number of downslope streams
    integer (ISP), dimension(:), allocatable :: id_path   ! id of the downslope channel path
    integer (ISP), pointer ::  id_endo  ! id of endorheic basin that the current channel belongs 
    integer (ISP) :: sso ! Strhaler Stream Order for hso calculation, at the end sso=hso
    integer (ISP) :: hso ! Horton Stream Order 
end type



!!!! end_pt: end/endorheic points 
! outflow or low points of edorheic basins

type endo_pt_type
    integer (ISP), pointer :: id_eo       ! id of the endoreich/outflow point ! SE SERVE LO SI INTRODUCE
    integer (ISP), pointer :: id_pnt             ! id of the point in dr_pnt;
    integer (ISP) :: bas_type        ! basin type: '0', outflow; '1', endorheic;
    integer (ISP) :: nsaddle   ! number of outflow saddle
    integer (ISP), dimension(:), allocatable :: beyo_sad  ! id endo of other side of the saddle
    integer (ISP), dimension(:), allocatable :: idms    ! id min saddle
end type


!!!! rd_pt: ridge points

type rd_pt_type
    integer (ISP) :: i                 ! target di vettori di pointer di dr_net
    integer (ISP) :: j                 ! target di vettori di pointer di dr_net
    real (RSP) :: Z      ! elevation 
    integer (ISP) :: id_pnt             ! mat_id => rd_pt()%id_pnt   and pointed by sdl_pnt%id_rdpt   
    real (RSP) :: md                    ! mutual distance ;
    ! .md2       : mutual distance 2;
    integer (ISP), pointer :: id_drpt1  ! id drainage point 1,  => dr_pt%id_pnt
    integer (ISP), pointer :: id_drpt2  ! id drainage point 2,  => dr_pt%id_pnt
    integer (ISP) :: A_in               ! max inflow area between the two neigbhor drainage points
    integer (ISP) :: A_in_min               ! min inflow area of the two neigbhor drainage points
    ! .id_enpt1  : id endo basin of point 1;
    ! .id_enpt2  : id endo basin of point 2;
    integer (ISP) :: nen       ! neighborhood number 
    integer (ISP) :: n_jun       ! n_junction equal to nen 
    type(aop_pnt), dimension(:), pointer :: id_neigh  ! neighborhood id
    !integer (ISP) :: id_sdl   ! id of the corresponding saddle point coincident with the rd_pt point
    integer (ISP), pointer :: id_sdl   ! id of the corresponding saddle point coincident with the rd_pt point
    integer (ISP) :: nrdl=0_ISP   ! number of ridge line 
    type(aop_rl), dimension(:), pointer :: id_rdl     ! ridgelines number, it points to the ridgeline to whom belong
    integer (ISP) :: junc=0_ISP        ! = 0 no junction point; = 1 junction point. Needed to define ridgelines 
    ! .id_rl     : id ridgelines
    integer (ISP) :: n_ptsa=1_ISP  ! number of ridge points defining the spread area. Each point is equal to half of DEM cell 
end type

type sdl_pt_type
     integer (ISP) :: id_pnt      
     integer (ISP), pointer :: id_rdpt  ! id of corresponding ridge point  => rd_pt%id_pnt
     integer (ISP) :: id_rdpt2=0  ! id of corresponding splitted ridge point  => rd_pt%id_pnt
     !integer (ISP), pointer :: id_rdpt2  ! id of corresponding splitted ridge point  => rd_pt%id_pnt
     integer (ISP), pointer :: id_cis_endo
     integer (ISP), pointer :: id_trans_out
     integer (ISP) :: A_endo  ! Area of the endorheic spilled by the saddle
end type     

type out_net_type
    integer (ISP) :: nel                ! number of points of of the channel
    type(aop_pnt), dimension(:), pointer :: id_pnts  ! array of pointer, each points to the point in the dr_pt
end type
     

!!!! rd_net: ridgeline network

type rd_net_type
    integer (ISP) :: id_rdl    ! element id
    real (RSP) :: length=0_RSP   ! element length
    integer (ISP) :: nel=0_ISP              ! number of points of of the ridgeline
    type(aop_pnt), dimension(:), pointer :: id_pnts  ! array of pointer, each points to the point in the rd_pt
    real (RSP) :: Zmean                 ! mean elevation of the current ridge
    real (RSP) :: max_loc_slope           ! maximum local slope, slope of the steepest part of the ridgeline
    real (RSP) :: slope                   ! mean slope
    integer (ISP) :: nrdpt_down=0_ISP       ! number of ridge points of ridges connected including the current
    integer (ISP) :: n_down=0_ISP             ! number of ridges connected to the current
    real (RSP) :: Zmean_down=0_RSP            ! mean elevation of the ridges connected to the current
    integer (ISP) :: jun_el=0_ISP            ! element of the ridge that is a junction 
    ! integer (ISP), pointer :: id_start_pt  ! it points to the start point 
    ! integer (ISP), pointer :: id_end_pt    ! it points to the end point 
end type


type(dr_pt_type), dimension(:), target, allocatable :: dr_pt,tmp_pnt
type(dr_pt_outflow_type), dimension(:), target, allocatable :: dr_pt_out
type(dr_pt_inflow_type), dimension(:), target, allocatable :: dr_pt_in
type(dr_net_type), dimension(:), target, allocatable :: dr_net,tmp_net
type(aop_pnt), dimension(:), pointer :: taop  ! tmporary array of pointer 
type(qoi_type), dimension(:), pointer :: qoi,tmp_qoi !,fifo_q
type(Z_type), dimension(:), allocatable :: Zarr,tmp_Zarr
type(endo_pt_type), dimension(:), target, allocatable :: endo_pt,tmp_endo
type(aop_ch), dimension(:), pointer :: taop_ch  ! tmporary array of pointer
type(rd_pt_type), dimension(:), target, allocatable :: rd_pt,tmp_rd
type(sdl_pt_type), dimension(:), target, allocatable :: sdl_pt,tmp_sdl
type(out_net_type), dimension(:), target, allocatable :: out_net,tmp_outnet
type(rd_net_type), dimension(:), target, allocatable :: rd_net
type(mat_type), dimension(:,:), pointer :: mat_id

contains

!-----------------------------------------------------------------------------
!
! RROW
!
!-----------------------------------------------------------------------------

subroutine rrow(row,ic)


character(len=*),intent(out) :: row
integer(kind=ISP),intent(out) :: ic
integer(kind=ISP) i

do
   read(51,"(a)",iostat=ic) row
   if (ic/=0) return
   i=index(row,"=")
   if (i>0) exit
end do
row=row(i+1:)

end subroutine rrow


end module pnt_net
