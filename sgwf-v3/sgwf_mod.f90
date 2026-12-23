!-----------------------------------------------------------------------------
!
! SGWF_MOD
!
! Surface Ground Water Flow MODule
!
! In the module are defined the common varibales and derived data types 
! used in the Runoff Generation main program and subroutines
!
!-----------------------------------------------------------------------------

module sgwf_mod   ! point and network

use iso_fortran_env

implicit none

public :: node_rk_Storage, node_rk_theta_up, node_rk_theta_low, node_h, node_rl_min
public :: node_LAI, node_rn, node_rm, node_psi_1, node_rK_1, node_Z_low, node_Z_up
public :: node_theta_r, node_rl_max
public :: node_p, node_p_a, node_T_z1, node_T_z2,  node_u_z2, node_rh_z2, node_Qn
public :: node_v_sf, node_v_gwf
public :: link_rk_Storage, link_rk_theta_up, link_rk_theta_low, link_h, link_rl_min
public :: link_LAI, link_rn, link_rm, link_psi_1, link_rK_1, link_Z_low, link_Z_up
public :: link_theta_r, link_rl_max
public :: link_p, link_p_a, link_T_z1, link_T_z2,  link_u_z2, link_rh_z2, link_Qn
public :: link_v_sf, link_v_gwf
public :: link_eQ_sf_outflow, link_W_R0_sn_c, link_P_R0_sn_c, link_b1_sn_c
public :: link_d1_sn_c, link_b2_sn_c, link_d2_sn_c, link_Q_sf_outlet_i, link_rkS_sf_c



!integer (int32) :: no_tw_pt  ! no_tw_pt=0, tw_pt is allocated and uploaded; no_tw_pt=1, tw_pt is not conidered
integer (int32) :: tmp_i32
integer (int32), dimension(:), allocatable :: tmp_in
integer (int64) :: cnt_nd_w=1, cnt_lk_w=1
integer (int64) :: curr_lk
integer (int64) :: N, M, N_metpar, M_metpar, id_ch_main
integer (int64) :: par_def, rain_def
integer (int64) :: cnt_nd, cnt_lk, cnt_el
integer (int64) :: k, kk, k_isim, k_fsim, k_db
integer (int64) :: n_twpt
integer (int64) :: i_metpar, j_metpar
! integer (int64) :: input_par
integer (int64) :: input_p, input_p_a, input_T_z1, input_T_z2, input_u_z2, input_rh_z2, input_Qn
integer (int64) :: input_rk_Storage, input_rk_theta_up, input_rk_theta_low
integer (int64) :: input_h, input_rl_min, input_LAI, input_Cc, input_rn, input_rm, input_psi_1, input_rK_1
integer (int64) :: input_Z_low, input_Z_up, input_theta_r, input_rl_max
integer (int64) :: n_pt, n_node, n_link
integer (int64) :: max_it_mc

integer (int64) :: input_v_sf, input_v_gwf
integer (int64) :: input_max_it_mc
integer (int64) :: input_eQ_sf_outflow
integer (int64) :: input_W_R0_sn_c, input_P_R0_sn_c
integer (int64) :: input_b1_sn_c, input_d1_sn_c
integer (int64) :: input_b2_sn_c, input_d2_sn_c
integer (int64) :: input_Q_sf_outlet_i
integer (int64) :: input_rkS_sf_c


integer (int64) :: nr_ist, nr_st

integer (int64) :: dt_start(8), dt_end(8), dt_start_tot(8), dt_end_tot(8)
integer (int64), dimension(:,:), allocatable :: dtm_i_basin
real (real64) :: cnt_perc, step=10, min_slope=0.002D0

real (real64) :: p_SI, p_a_SI, T_z1_SI, T_z2_SI, u_z2_SI, rh_z2_SI, Qn_SI

!real (real64) :: nr_ist, nr_st

real (real64) :: delta_t ,delta_tt
real (real64) :: delta_x, delta_y, xllcorner, yllcorner, nodata
real (real64) :: rs_x, rs_y
real (real64) :: delta_x_metpar, delta_y_metpar, xllcorner_metpar, yllcorner_metpar, nodata_metpar
real (real64) :: x_curr, y_curr

integer(int64)  :: nr_sf

! _su: Steady Uniform; temporary variable to assign values
real (real64) :: p_su, p_a_su, T_z1_su, T_z2_su, u_z2_su, rh_z2_su, Qn_su

real (real64) :: rk_Storage_su, rk_theta_up_su, rk_theta_low_su
real (real64) :: h_su, rl_min_su, LAI_su, Cc_su, rn_su, rm_su, psi_1_su, rK_1_su
real (real64) :: Z_low_su, Z_up_su, theta_r_su, rl_max_su

real (real64) :: v_sf_su, v_gwf_su
real (real64) :: eQ_sf_outflow_su
real (real64) :: W_R0_sn_c_su, P_R0_sn_c_su
real (real64) :: b1_sn_c_su, d1_sn_c_su
real (real64) :: b2_sn_c_su, d2_sn_c_su    
real (real64) :: Q_sf_outlet_i_su
real (real64) :: rkS_sf_c_su

real (real64) :: start_time, finish_time, elapsed_time, hours, minutes, seconds
real (real64) :: start_time_tot, finish_time_tot, elapsed_time_tot
real (real64) :: sph=3600, ms=60
real (real64) :: perc
real (real64), dimension(:,:), allocatable :: dtm_in

type thalweg_point
    integer(int32)                                :: id_pt
    integer(int32)                                :: id_gu  ! aggiunto 24/10/2025
    integer(int32)                                :: i
    integer(int32)                                :: j 
    real(real32)                                  :: z
    integer(int32)                                :: fldir
    integer(int32)                                :: fldir_ss
    integer(int32)                                :: A_in 
    real(real32)                                  :: upl
    real(real32)                                  :: dpl
    integer(int32)                                :: pos_node ! posizione del punto diventato nodo in node 
    integer(int32)                                :: n_ptin 
    integer(int32), dimension(:), allocatable     :: id_ptin    ! id of the entry points linked
    real(real64)                                  :: var   ! meteorological variables used to calculates averages
end type

type nodes
! GMU
    integer(int64)			                    :: id_node    
    integer(int64)			                    :: id_twpt    ! id coincidente con id di tw_pt
    integer(int64)			                    :: n_lkin
    integer(int64), dimension(:), allocatable	:: id_lkin 
    integer(int64)			                    :: id_lkout
    real(real64)                                :: Z          ! elevation of the node
    ! real(real64)                                :: dpl        ! downslope path lngth
    integer(int64)                              :: dim_dac
    integer(int64), dimension(:), allocatable	:: d
    integer(int64), dimension(:), allocatable	:: A
    real(real64)                                  :: var   ! meteorological variables used to calculates averages
    ! integer(real64), dimension(:), allocatable	:: IUH  ! bisgonerebbe salvare sia _sf che _gwf
! PAR
    ! integer(int64) :: nr_sf       Mi sembra che non abbiano proprio senso attribuiti a ciascun elemento da cancellare     
    ! integer(int64) :: nr_gwf         
    real(real64), dimension(:), allocatable :: rk_Storage       
    real(real64), dimension(:), allocatable :: rk_theta_up
    real(real64), dimension(:), allocatable :: rk_theta_low
    real(real64), dimension(:), allocatable :: h
    real(real64), dimension(:), allocatable :: rl_min
    real(real64), dimension(:), allocatable :: LAI
    real(real64), dimension(:), allocatable :: Cc
    real(real64), dimension(:), allocatable :: rn
    real(real64), dimension(:), allocatable :: rm
    real(real64), dimension(:), allocatable :: psi_1
    real(real64), dimension(:), allocatable :: rK_1
    real(real64), dimension(:), allocatable :: Z_low
    real(real64), dimension(:), allocatable :: Z_up
    real(real64), dimension(:), allocatable :: theta_r
    real(real64), dimension(:), allocatable :: rl_max
! MET 
    real(real64), dimension(:), allocatable :: p        ! precipitazione osservata  ( m3/(m2 s) )
    real(real64), dimension(:), allocatable :: p_a      ! pressione atmosferica  (Pa)
    real(real64), dimension(:), allocatable :: T_z1     ! temperatura (K)
    real(real64), dimension(:), allocatable :: T_z2     ! temperatura (K)
    real(real64), dimension(:), allocatable :: u_z2     ! velocità del vento (m/s)
    real(real64), dimension(:), allocatable :: rh_z2    ! umidità relativa (-)
    real(real64), dimension(:), allocatable :: Qn       ! radiazione netta (W/m2)
! IUH PAR
    real (real64), dimension(:), allocatable :: v_sf
    real (real64), dimension(:), allocatable :: v_gwf
! RUNOFF
    real(real64), dimension(:), allocatable :: Storage
    real(real64), dimension(:), allocatable :: theta_up
    real(real64), dimension(:), allocatable :: theta_low    
    real(real64), dimension(:), allocatable :: e_ip     !evaporazione potenziale
    real(real64), dimension(:), allocatable :: e_r
    real(real64), dimension(:), allocatable :: e_i      ! evaporazione 
    real(real64), dimension(:), allocatable :: p_n      ! pioggia netta
    real(real64), dimension(:), allocatable :: f_e      ! exfiltrazione
    real(real64), dimension(:), allocatable :: f_i      ! infiltrazione
    real(real64), dimension(:), allocatable :: dfd
    real(real64), dimension(:), allocatable :: evaporazione     ! = e_i+f_e (ist)  = e_i  (st)
    real(real64), dimension(:), allocatable :: wd
    real(real64), dimension(:), allocatable :: surface_water    ! = p_n-f_i
    real(real64), dimension(:), allocatable :: subsurface_water  
    real(real64), dimension(:), allocatable :: delta
    real(real64), dimension(:), allocatable :: gamma
    real(real64), dimension(:), allocatable :: r_a
! IUH
    real(real64), dimension(:), allocatable	:: A_H_sf    ! Ha dimensione k_db+1
    real(real64), dimension(:), allocatable	:: IUH_sf    ! Ha dimensione k_db
    real(real64), dimension(:), allocatable	:: A_H_gwf    ! Ha dimensione k_db+1
    real(real64), dimension(:), allocatable	:: IUH_gwf    ! Ha dimensione k_db
! FLOW
    real(real64), dimension(:), allocatable	:: Q_hm_sf   ! hydrologic model overland flow.     Ha dimensione k_db
    real(real64), dimension(:), allocatable	:: Q_hm_gwf  ! hydrologic model overland flow.     Ha dimensione k_db 
    real(real64), dimension(:), allocatable	:: Q_sf      ! Muskingum Cunge flow.               Ha dimensione 0:(k_fsim-(k_isim-1))*nr_sf    
end type

type links
! GMU
    integer(int64)                                :: id_link
    integer(int64)                                :: n_pt
    integer(int64), dimension(:), allocatable     :: id_pt     
    integer(int64)                                :: id_start   ! id riferiti agli elementi puntuali immagazzinati in node
    integer(int64)                                :: id_end     ! id riferiti agli elementi puntuali immagazzinati in node
    real(real64)                                  :: length
    real(real64)                                  :: slope 
    integer(int64)                                :: dim_dac
    integer(int64), dimension(:), allocatable	  :: A 
    integer(int64), dimension(:), allocatable	  :: d
    real(real64)                                  :: var   ! meteorological variables used to calculates averages 
! PAR    
    ! integer(int64) :: nr_sf     Mi sembra che non abbiano proprio senso attribuiti a ciascun elemento da cancellare          
    ! integer(int64) :: nr_gwf         
    real(real64), dimension(:), allocatable :: rk_Storage       
    real(real64), dimension(:), allocatable :: rk_theta_up
    real(real64), dimension(:), allocatable :: rk_theta_low         
    real(real64), dimension(:), allocatable :: h
    real(real64), dimension(:), allocatable :: rl_min
    real(real64), dimension(:), allocatable :: LAI
    real(real64), dimension(:), allocatable :: Cc
    real(real64), dimension(:), allocatable :: rn
    real(real64), dimension(:), allocatable :: rm
    real(real64), dimension(:), allocatable :: psi_1
    real(real64), dimension(:), allocatable :: rK_1
    real(real64), dimension(:), allocatable :: Z_low
    real(real64), dimension(:), allocatable :: Z_up
    real(real64), dimension(:), allocatable :: theta_r
    real(real64), dimension(:), allocatable :: rl_max
! MET    
    real(real64), dimension(:), allocatable :: p
    real(real64), dimension(:), allocatable :: p_a
    real(real64), dimension(:), allocatable :: T_z1
    real(real64), dimension(:), allocatable :: T_z2
    real(real64), dimension(:), allocatable :: u_z2
    real(real64), dimension(:), allocatable :: rh_z2
    real(real64), dimension(:), allocatable :: Qn
! IUH PAR
    real (real64), dimension(:), allocatable :: v_sf
    real (real64), dimension(:), allocatable :: v_gwf
! FLOW PAR    
    real (real64), dimension(:), allocatable :: eQ_sf_outflow
    real (real64), dimension(:), allocatable :: W_R0_sn_c
    real (real64), dimension(:), allocatable :: P_R0_sn_c
    real (real64), dimension(:), allocatable :: b1_sn_c
    real (real64), dimension(:), allocatable :: d1_sn_c
    real (real64), dimension(:), allocatable :: b2_sn_c
    real (real64), dimension(:), allocatable :: d2_sn_c    
    real (real64), dimension(:), allocatable :: Q_sf_outlet_i   ! serve ?
    real (real64), dimension(:), allocatable :: rkS_sf_c
! RUNOFF  
    real(real64), dimension(:), allocatable :: Storage    ! (m3/m2)
    real(real64), dimension(:), allocatable :: theta_up
    real(real64), dimension(:), allocatable :: theta_low  
    real(real64), dimension(:), allocatable :: e_ip  ! evaporazione potenziale
    real(real64), dimension(:), allocatable :: e_r   ! evaporazione delle radici, non è calcolata
    real(real64), dimension(:), allocatable :: e_i   ! evaporation from the wetted canopy (m/s)
    real(real64), dimension(:), allocatable :: p_n   ! net precipitation (m/s)
    real(real64), dimension(:), allocatable :: f_e   ! exfiltration capacity (m/s)
    real(real64), dimension(:), allocatable :: f_i   ! infiltration capacity  (m/s)
    real(real64), dimension(:), allocatable :: dfd
    real(real64), dimension(:), allocatable :: evaporazione ! evaporazione effettiva (m/s) st: e_i ; ist: e_i+f_e
    real(real64), dimension(:), allocatable :: wd
    real(real64), dimension(:), allocatable :: surface_water      ! (m/s) 
    real(real64), dimension(:), allocatable :: subsurface_water   ! (m/s)
    real(real64), dimension(:), allocatable :: delta
    real(real64), dimension(:), allocatable :: gamma
    real(real64), dimension(:), allocatable :: r_a
! IUH
    real(real64), dimension(:), allocatable	:: A_H_sf    ! Ha dimensione k_db+1
    real(real64), dimension(:), allocatable	:: IUH_sf    ! Ha dimensione k_db
    real(real64), dimension(:), allocatable	:: A_H_gwf    ! Ha dimensione k_db+1
    real(real64), dimension(:), allocatable	:: IUH_gwf    ! Ha dimensione k_db
! FLOW
    real(real64), dimension(:), allocatable	:: Q_hm_sf   ! hydrologic model overland flow.      Ha dimensione k_db
    real(real64), dimension(:), allocatable	:: Q_hm_gwf  ! hydrologic model subland flow.       Ha dimensione k_db
    real(real64), dimension(:), allocatable	:: Q_out_sf     ! hydrologic model overland flow   Ha dimensione 0:(k_fsim-(k_isim-1))*nr_sf
    real(real64), dimension(:), allocatable	:: qq_overland   ! hydrologic model overland flow   Ha dimensione 0:(k_fsim-(k_isim-1))*nr_sf
end type

type(thalweg_point), dimension(:), allocatable  :: tw_pt
type(nodes), dimension(:), allocatable :: node
type(links), dimension(:), allocatable :: link

contains


!-----------------------------------------------------------------------------
!
! RROW
!
!-----------------------------------------------------------------------------

!subroutine rrow(row,ic)
subroutine rrow(n_file,row,ic)

implicit none

integer(int64),intent(in) :: n_file
character(len=*),intent(out) :: row
integer(int64),intent(out) :: ic
integer(int64) i

do
   read(n_file,"(a)",iostat=ic) row
   if (ic/=0) return
   i=index(row,"=")
   if (i>0) exit
end do
row=row(i+1:)

end subroutine rrow


! PAR       
!-----------------------------------------------------------------------------
!
! node_rk_Storage
!
!-----------------------------------------------------------------------------

function node_rk_Storage(cnt,kt)
implicit none
real(real64) :: node_rk_Storage
integer(int64) :: cnt,kt
select case(input_rk_Storage)
   case(1:2) ! time-constant      
        node_rk_Storage=node(cnt)%rk_Storage(1)               
   case(3:4) ! time-varying      
        node_rk_Storage=node(cnt)%rk_Storage(kt)               
end select 
end function node_rk_Storage    

!-----------------------------------------------------------------------------
!
! node_rk_theta_up
!
!-----------------------------------------------------------------------------

function node_rk_theta_up(cnt,kt)
implicit none
real(real64) :: node_rk_theta_up
integer(int64) :: cnt,kt
select case(input_rk_theta_up)
   case(1:2) ! time-constant      
        node_rk_theta_up=node(cnt)%rk_theta_up(1)               
   case(3:4) ! time-varying      
        node_rk_theta_up=node(cnt)%rk_theta_up(kt)               
end select 
end function node_rk_theta_up  
    
!-----------------------------------------------------------------------------
!
! node_rk_theta_low
!
!-----------------------------------------------------------------------------

function node_rk_theta_low(cnt,kt)
implicit none
real(real64) :: node_rk_theta_low
integer(int64) :: cnt,kt
select case(input_rk_theta_low)
   case(1:2) ! time-constant      
        node_rk_theta_low=node(cnt)%rk_theta_low(1)               
   case(3:4) ! time-varying      
        node_rk_theta_low=node(cnt)%rk_theta_low(kt)               
end select 
end function node_rk_theta_low 


!-----------------------------------------------------------------------------
!
! node_h
!
!-----------------------------------------------------------------------------

function node_h(cnt,kt)
implicit none
real(real64) :: node_h
integer(int64) :: cnt,kt

select case(input_h)
   case(1:2) ! time-constant      
        node_h=node(cnt)%h(1)               
   case(3:4) ! time-varying      
        node_h=node(cnt)%h(kt) 
end select 
end function node_h

!-----------------------------------------------------------------------------
!
! node_rl_min
!
!-----------------------------------------------------------------------------

function node_rl_min(cnt,kt)
implicit none
real(real64) :: node_rl_min
integer(int64) :: cnt,kt
select case(input_rl_min)
   case(1:2) ! time-constant      
        node_rl_min=node(cnt)%rl_min(1)               
   case(3:4) ! time-varying      
        node_rl_min=node(cnt)%rl_min(kt)               
end select 
end function node_rl_min

!-----------------------------------------------------------------------------
!
! node_LAI
!
!-----------------------------------------------------------------------------

function node_LAI(cnt,kt)
implicit none
real(real64) :: node_LAI
integer(int64) :: cnt,kt
select case(input_LAI)
   case(1:2) ! time-constant      
        node_LAI=node(cnt)%LAI(1)               
   case(3:4) ! time-varying      
        node_LAI=node(cnt)%LAI(kt)               
end select 
end function node_LAI

!-----------------------------------------------------------------------------
!
! node_Cc
!
!-----------------------------------------------------------------------------

function node_Cc(cnt,kt)
implicit none
real(real64) :: node_Cc
integer(int64) :: cnt,kt
select case(input_Cc)
   case(1:2) ! time-constant      
        node_Cc=node(cnt)%Cc(1)               
   case(3:4) ! time-varying      
        node_Cc=node(cnt)%Cc(kt)               
end select 
end function node_Cc

!-----------------------------------------------------------------------------
!
! node_rn
!
!-----------------------------------------------------------------------------

function node_rn(cnt,kt)
implicit none
real(real64) :: node_rn
integer(int64) :: cnt,kt
select case(input_rn)
   case(1:2) ! time-constant      
        node_rn=node(cnt)%rn(1)               
   case(3:4) ! time-varying      
        node_rn=node(cnt)%rn(kt)               
end select 
end function node_rn

!-----------------------------------------------------------------------------
!
! node_rm
!
!-----------------------------------------------------------------------------

function node_rm(cnt,kt)
implicit none
real(real64) :: node_rm
integer(int64) :: cnt,kt
select case(input_rm)
   case(1:2) ! time-constant      
        node_rm=node(cnt)%rm(1)               
   case(3:4) ! time-varying      
        node_rm=node(cnt)%rm(kt)               
end select 
end function node_rm

!-----------------------------------------------------------------------------
!
! node_psi_1
!
!-----------------------------------------------------------------------------

function node_psi_1(cnt,kt)
implicit none
real(real64) :: node_psi_1
integer(int64) :: cnt,kt
select case(input_psi_1)
   case(1:2) ! time-constant      
        node_psi_1=node(cnt)%psi_1(1)               
   case(3:4) ! time-varying      
        node_psi_1=node(cnt)%psi_1(kt)               
end select 
end function node_psi_1

!-----------------------------------------------------------------------------
!
! node_rK_1
!
!-----------------------------------------------------------------------------

function node_rK_1(cnt,kt)
implicit none
real(real64) :: node_rK_1
integer(int64) :: cnt,kt
select case(input_rK_1)
   case(1:2) ! time-constant      
        node_rK_1=node(cnt)%rK_1(1)               
   case(3:4) ! time-varying      
        node_rK_1=node(cnt)%rK_1(kt)               
end select 
end function node_rK_1

!-----------------------------------------------------------------------------
!
! node_Z_low
!
!-----------------------------------------------------------------------------

function node_Z_low(cnt,kt)
implicit none
real(real64) :: node_Z_low
integer(int64) :: cnt,kt
select case(input_Z_low)
   case(1:2) ! time-constant      
        node_Z_low=node(cnt)%Z_low(1)               
   case(3:4) ! time-varying      
        node_Z_low=node(cnt)%Z_low(kt)               
end select 
end function node_Z_low


!-----------------------------------------------------------------------------
!
! node_Z_up
!
!-----------------------------------------------------------------------------

function node_Z_up(cnt,kt)
implicit none
real(real64) :: node_Z_up
integer(int64) :: cnt,kt
select case(input_Z_up)
   case(1:2) ! time-constant      
        node_Z_up=node(cnt)%Z_up(1)               
   case(3:4) ! time-varying      
        node_Z_up=node(cnt)%Z_up(kt)               
end select 
end function node_Z_up

!-----------------------------------------------------------------------------
!
! node_theta_r
!
!-----------------------------------------------------------------------------

function node_theta_r(cnt,kt)
implicit none
real(real64) :: node_theta_r
integer(int64) :: cnt,kt
select case(input_theta_r)
   case(1:2) ! time-constant      
        node_theta_r=node(cnt)%theta_r(1)               
   case(3:4) ! time-varying      
        node_theta_r=node(cnt)%theta_r(kt)               
end select 
end function node_theta_r

!-----------------------------------------------------------------------------
!
! node_rl_max
!
!-----------------------------------------------------------------------------

function node_rl_max(cnt,kt)
implicit none
real(real64) :: node_rl_max
integer(int64) :: cnt,kt
select case(input_rl_max)
   case(1:2) ! time-constant      
        node_rl_max=node(cnt)%rl_max(1)               
   case(3:4) ! time-varying      
        node_rl_max=node(cnt)%rl_max(kt)               
end select 
end function node_rl_max


! MET

!-----------------------------------------------------------------------------
!
! node_p
!
!-----------------------------------------------------------------------------

function node_p(cnt,kt)
implicit none
real(real64) :: node_p
integer(int64) :: cnt,kt
select case(input_p)
   case(1:2) ! time-constant      
        node_p=node(cnt)%p(1)               
   case(3:4) ! time-varying      
        node_p=node(cnt)%p(kt)               
end select 
end function node_p

!-----------------------------------------------------------------------------
!
! node_p_a
!
!-----------------------------------------------------------------------------

function node_p_a(cnt,kt)
implicit none
real(real64) :: node_p_a
integer(int64) :: cnt,kt
select case(input_p_a)
   case(1:2) ! time-constant      
        node_p_a=node(cnt)%p_a(1)               
   case(3:4) ! time-varying      
        node_p_a=node(cnt)%p_a(kt)               
end select 
end function node_p_a

!-----------------------------------------------------------------------------
!
! node_T_z1
!
!-----------------------------------------------------------------------------

function node_T_z1(cnt,kt)
implicit none
real(real64) :: node_T_z1
integer(int64) :: cnt,kt
select case(input_T_z1)
   case(1:2) ! time-constant      
        node_T_z1=node(cnt)%T_z1(1)               
   case(3:4) ! time-varying      
        node_T_z1=node(cnt)%T_z1(kt)               
end select 
end function node_T_z1

!-----------------------------------------------------------------------------
!
! node_T_z2
!
!-----------------------------------------------------------------------------

function node_T_z2(cnt,kt)
implicit none
real(real64) :: node_T_z2
integer(int64) :: cnt,kt
select case(input_T_z2)
   case(1:2) ! time-constant      
        node_T_z2=node(cnt)%T_z2(1)               
   case(3:4) ! time-varying      
        node_T_z2=node(cnt)%T_z2(kt)               
end select 
end function node_T_z2

!-----------------------------------------------------------------------------
!
! node_u_z2
!
!-----------------------------------------------------------------------------

function node_u_z2(cnt,kt)
implicit none
real(real64) ::  node_u_z2
integer(int64) :: cnt,kt
select case(input_u_z2)
   case(1:2) ! time-constant      
        node_u_z2=node(cnt)%u_z2(1)               
   case(3:4) ! time-varying      
        node_u_z2=node(cnt)%u_z2(kt)               
end select 
end function node_u_z2

!-----------------------------------------------------------------------------
!
! node_rh_z2
!
!-----------------------------------------------------------------------------

function node_rh_z2(cnt,kt)
implicit none
real(real64) :: node_rh_z2
integer(int64) :: cnt,kt
select case(input_rh_z2)
   case(1:2) ! time-constant      
        node_rh_z2=node(cnt)%rh_z2(1)               
   case(3:4) ! time-varying      
        node_rh_z2=node(cnt)%rh_z2(kt)               
end select 
end function node_rh_z2

!-----------------------------------------------------------------------------
!
! node_Qn
!
!-----------------------------------------------------------------------------

function node_Qn(cnt,kt)
implicit none
real(real64) :: node_Qn
integer(int64) :: cnt,kt
select case(input_Qn)
   case(1:2) ! time-constant      
        node_Qn=node(cnt)%Qn(1)               
   case(3:4) ! time-varying      
        node_Qn=node(cnt)%Qn(kt)               
end select 
end function node_Qn

! IUH PAR

!-----------------------------------------------------------------------------
!
! node_v_sf
!
!-----------------------------------------------------------------------------

function node_v_sf(cnt,kt)
implicit none
real(real64) :: node_v_sf
integer(int64) :: cnt,kt
select case(input_v_sf)
   case(1:2) ! time-constant      
        node_v_sf=node(cnt)%v_sf(1)               
   case(3:4) ! time-varying      
        node_v_sf=node(cnt)%v_sf(kt)               
end select 
end function node_v_sf

!-----------------------------------------------------------------------------
!
! node_v_gwf
!
!-----------------------------------------------------------------------------

function node_v_gwf(cnt,kt)
implicit none
real(real64) :: node_v_gwf
integer(int64) :: cnt,kt
select case(input_v_gwf)
   case(1:2) ! time-constant      
        node_v_gwf=node(cnt)%v_gwf(1)               
   case(3:4) ! time-varying      
        node_v_gwf=node(cnt)%v_gwf(kt)               
end select 
end function node_v_gwf

!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.
! LINKS
!-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.


! PAR       
!-----------------------------------------------------------------------------
!
! link_rk_Storage
!
!-----------------------------------------------------------------------------

function link_rk_Storage(cnt,kt)
implicit none
real(real64) :: link_rk_Storage
integer(int64) :: cnt,kt
select case(input_rk_Storage)
   case(1:2) ! time-constant      
        link_rk_Storage=link(cnt)%rk_Storage(1)               
   case(3:4) ! time-varying      
        link_rk_Storage=link(cnt)%rk_Storage(kt)               
end select 
end function link_rk_Storage    

!-----------------------------------------------------------------------------
!
! link_rk_theta_up
!
!-----------------------------------------------------------------------------

function link_rk_theta_up(cnt,kt)
implicit none
real(real64) :: link_rk_theta_up
integer(int64) :: cnt,kt
select case(input_rk_theta_up)
   case(1:2) ! time-constant      
        link_rk_theta_up=link(cnt)%rk_theta_up(1)               
   case(3:4) ! time-varying      
        link_rk_theta_up=link(cnt)%rk_theta_up(kt)               
end select 
end function link_rk_theta_up  
    
!-----------------------------------------------------------------------------
!
! link_rk_theta_low
!
!-----------------------------------------------------------------------------

function link_rk_theta_low(cnt,kt)
implicit none
real(real64) :: link_rk_theta_low
integer(int64) :: cnt,kt
select case(input_rk_theta_low)
   case(1:2) ! time-constant      
        link_rk_theta_low=link(cnt)%rk_theta_low(1)               
   case(3:4) ! time-varying      
        link_rk_theta_low=link(cnt)%rk_theta_low(kt)               
end select 
end function link_rk_theta_low 


!-----------------------------------------------------------------------------
!
! link_h
!
!-----------------------------------------------------------------------------

function link_h(cnt,kt)
implicit none
real(real64) :: link_h
integer(int64) :: cnt,kt
select case(input_h)
   case(1:2) ! time-constant      
        link_h=link(cnt)%h(1)               
   case(3:4) ! time-varying      
        link_h=link(cnt)%h(kt)               
end select 
end function link_h

!-----------------------------------------------------------------------------
!
! link_rl_min
!
!-----------------------------------------------------------------------------

function link_rl_min(cnt,kt)
implicit none
real(real64) :: link_rl_min
integer(int64) :: cnt,kt
select case(input_rl_min)
   case(1:2) ! time-constant      
        link_rl_min=link(cnt)%rl_min(1)               
   case(3:4) ! time-varying      
        link_rl_min=link(cnt)%rl_min(kt)               
end select 
end function link_rl_min

!-----------------------------------------------------------------------------
!
! link_LAI
!
!-----------------------------------------------------------------------------

function link_LAI(cnt,kt)
implicit none
real(real64) :: link_LAI
integer(int64) :: cnt,kt
select case(input_LAI)
   case(1:2) ! time-constant      
        link_LAI=link(cnt)%LAI(1)               
   case(3:4) ! time-varying      
        link_LAI=link(cnt)%LAI(kt)               
end select 
end function link_LAI

!-----------------------------------------------------------------------------
!
! link_Cc
!
!-----------------------------------------------------------------------------

function link_Cc(cnt,kt)
implicit none
real(real64) :: link_Cc
integer(int64) :: cnt,kt
select case(input_Cc)
   case(1:2) ! time-constant      
        link_Cc=link(cnt)%Cc(1)               
   case(3:4) ! time-varying      
        link_Cc=link(cnt)%Cc(kt)               
end select 
end function link_Cc

!-----------------------------------------------------------------------------
!
! link_rn
!
!-----------------------------------------------------------------------------

function link_rn(cnt,kt)
implicit none
real(real64) :: link_rn
integer(int64) :: cnt,kt
select case(input_rn)
   case(1:2) ! time-constant      
        link_rn=link(cnt)%rn(1)               
   case(3:4) ! time-varying      
        link_rn=link(cnt)%rn(kt)               
end select 
end function link_rn

!-----------------------------------------------------------------------------
!
! link_rm
!
!-----------------------------------------------------------------------------

function link_rm(cnt,kt)
implicit none
real(real64) :: link_rm
integer(int64) :: cnt,kt
select case(input_rm)
   case(1:2) ! time-constant      
        link_rm=link(cnt)%rm(1)               
   case(3:4) ! time-varying      
        link_rm=link(cnt)%rm(kt)               
end select 
end function link_rm

!-----------------------------------------------------------------------------
!
! link_psi_1
!
!-----------------------------------------------------------------------------

function link_psi_1(cnt,kt)
implicit none
real(real64) :: link_psi_1
integer(int64) :: cnt,kt
select case(input_psi_1)
   case(1:2) ! time-constant      
        link_psi_1=link(cnt)%psi_1(1)               
   case(3:4) ! time-varying      
        link_psi_1=link(cnt)%psi_1(kt)               
end select 
end function link_psi_1

!-----------------------------------------------------------------------------
!
! link_rK_1
!
!-----------------------------------------------------------------------------

function link_rK_1(cnt,kt)
implicit none
real(real64) :: link_rK_1
integer(int64) :: cnt,kt
select case(input_rK_1)
   case(1:2) ! time-constant      
        link_rK_1=link(cnt)%rK_1(1)               
   case(3:4) ! time-varying      
        link_rK_1=link(cnt)%rK_1(kt)               
end select 
end function link_rK_1

!-----------------------------------------------------------------------------
!
! link_Z_low
!
!-----------------------------------------------------------------------------

function link_Z_low(cnt,kt)
implicit none
real(real64) :: link_Z_low
integer(int64) :: cnt,kt
select case(input_Z_low)
   case(1:2) ! time-constant      
        link_Z_low=link(cnt)%Z_low(1)               
   case(3:4) ! time-varying      
        link_Z_low=link(cnt)%Z_low(kt)               
end select 
end function link_Z_low


!-----------------------------------------------------------------------------
!
! link_Z_up
!
!-----------------------------------------------------------------------------

function link_Z_up(cnt,kt)
implicit none
real(real64) :: link_Z_up
integer(int64) :: cnt,kt
select case(input_Z_up)
   case(1:2) ! time-constant      
        link_Z_up=link(cnt)%Z_up(1)               
   case(3:4) ! time-varying      
        link_Z_up=link(cnt)%Z_up(kt)               
end select 
end function link_Z_up

!-----------------------------------------------------------------------------
!
! link_theta_r
!
!-----------------------------------------------------------------------------

function link_theta_r(cnt,kt)
implicit none
real(real64) :: link_theta_r
integer(int64) :: cnt,kt
select case(input_theta_r)
   case(1:2) ! time-constant      
        link_theta_r=link(cnt)%theta_r(1)               
   case(3:4) ! time-varying      
        link_theta_r=link(cnt)%theta_r(kt)               
end select 
end function link_theta_r

!-----------------------------------------------------------------------------
!
! link_rl_max
!
!-----------------------------------------------------------------------------

function link_rl_max(cnt,kt)
implicit none
real(real64) :: link_rl_max
integer(int64) :: cnt,kt
select case(input_rl_max)
   case(1:2) ! time-constant      
        link_rl_max=link(cnt)%rl_max(1)               
   case(3:4) ! time-varying      
        link_rl_max=link(cnt)%rl_max(kt)               
end select 
end function link_rl_max


! MET

!-----------------------------------------------------------------------------
!
! link_p
!
!-----------------------------------------------------------------------------

function link_p(cnt,kt)
implicit none
real(real64) :: link_p
integer(int64) :: cnt,kt
select case(input_p)
   case(1:2) ! time-constant      
        link_p=link(cnt)%p(1)               
   case(3:4) ! time-varying      
        link_p=link(cnt)%p(kt)               
end select 
end function link_p

!-----------------------------------------------------------------------------
!
! link_p_a
!
!-----------------------------------------------------------------------------

function link_p_a(cnt,kt)
implicit none
real(real64) :: link_p_a
integer(int64) :: cnt,kt
select case(input_p_a)
   case(1:2) ! time-constant      
        link_p_a=link(cnt)%p_a(1)               
   case(3:4) ! time-varying      
        link_p_a=link(cnt)%p_a(kt)               
end select 
end function link_p_a

!-----------------------------------------------------------------------------
!
! link_T_z1
!
!-----------------------------------------------------------------------------

function link_T_z1(cnt,kt)
implicit none
real(real64) :: link_T_z1
integer(int64) :: cnt,kt
select case(input_T_z1)
   case(1:2) ! time-constant      
        link_T_z1=link(cnt)%T_z1(1)               
   case(3:4) ! time-varying      
        link_T_z1=link(cnt)%T_z1(kt)               
end select 
end function link_T_z1

!-----------------------------------------------------------------------------
!
! link_T_z2
!
!-----------------------------------------------------------------------------

function link_T_z2(cnt,kt)
implicit none
real(real64) :: link_T_z2
integer(int64) :: cnt,kt
select case(input_T_z2)
   case(1:2) ! time-constant      
        link_T_z2=link(cnt)%T_z2(1)               
   case(3:4) ! time-varying      
        link_T_z2=link(cnt)%T_z2(kt)               
end select 
end function link_T_z2

!-----------------------------------------------------------------------------
!
! link_u_z2
!
!-----------------------------------------------------------------------------

function link_u_z2(cnt,kt)
implicit none
real(real64) :: link_u_z2
integer(int64) :: cnt,kt
select case(input_u_z2)
   case(1:2) ! time-constant      
        link_u_z2=link(cnt)%u_z2(1)               
   case(3:4) ! time-varying      
        link_u_z2=link(cnt)%u_z2(kt)               
end select 
end function link_u_z2

!-----------------------------------------------------------------------------
!
! link_rh_z2
!
!-----------------------------------------------------------------------------

function link_rh_z2(cnt,kt)
implicit none
real(real64) :: link_rh_z2
integer(int64) :: cnt,kt
select case(input_rh_z2)
   case(1:2) ! time-constant      
        link_rh_z2=link(cnt)%rh_z2(1)               
   case(3:4) ! time-varying      
        link_rh_z2=link(cnt)%rh_z2(kt)               
end select 
end function link_rh_z2

!-----------------------------------------------------------------------------
!
! link_Qn
!
!-----------------------------------------------------------------------------

function link_Qn(cnt,kt)
implicit none
real(real64) :: link_Qn
integer(int64) :: cnt,kt
select case(input_Qn)
   case(1:2) ! time-constant      
        link_Qn=link(cnt)%Qn(1)               
   case(3:4) ! time-varying      
        link_Qn=link(cnt)%Qn(kt)               
end select 
end function link_Qn

! IUH PAR

!-----------------------------------------------------------------------------
!
! link_v_sf
!
!-----------------------------------------------------------------------------

function link_v_sf(cnt,kt)
implicit none
real(real64) :: link_v_sf
integer(int64) :: cnt,kt
select case(input_v_sf)
   case(1:2) ! time-constant      
        link_v_sf=link(cnt)%v_sf(1)               
   case(3:4) ! time-varying      
        link_v_sf=link(cnt)%v_sf(kt)               
end select 
end function link_v_sf

!-----------------------------------------------------------------------------
!
! link_v_gwf
!
!-----------------------------------------------------------------------------

function link_v_gwf(cnt,kt)
implicit none
real(real64) :: link_v_gwf
integer(int64) :: cnt,kt
select case(input_v_gwf)
   case(1:2) ! time-constant      
        link_v_gwf=link(cnt)%v_gwf(1)               
   case(3:4) ! time-varying      
        link_v_gwf=link(cnt)%v_gwf(kt)               
end select 
end function link_v_gwf

! FLOW PAR  

!-----------------------------------------------------------------------------
!
! link_eQ_sf_outflow
!
!-----------------------------------------------------------------------------

function link_eQ_sf_outflow(cnt,kt)
implicit none
real(real64) :: link_eQ_sf_outflow
integer(int64) :: cnt,kt
select case(input_eQ_sf_outflow)
   case(1:2) ! time-constant      
        link_eQ_sf_outflow=link(cnt)%eQ_sf_outflow(1)               
   case(3:4) ! time-varying      
        link_eQ_sf_outflow=link(cnt)%eQ_sf_outflow(kt)               
end select 
end function link_eQ_sf_outflow

!-----------------------------------------------------------------------------
!
! link_W_R0_sn_c
!
!-----------------------------------------------------------------------------

function link_W_R0_sn_c(cnt,kt)
implicit none
real(real64) :: link_W_R0_sn_c
integer(int64) :: cnt,kt
select case(input_W_R0_sn_c)
   case(1:2) ! time-constant      
        link_W_R0_sn_c=link(cnt)%W_R0_sn_c(1)               
   case(3:4) ! time-varying      
        link_W_R0_sn_c=link(cnt)%W_R0_sn_c(kt)               
end select 
end function link_W_R0_sn_c

!-----------------------------------------------------------------------------
!
! link_P_R0_sn_c
!
!-----------------------------------------------------------------------------

function link_P_R0_sn_c(cnt,kt)
implicit none
real(real64) :: link_P_R0_sn_c
integer(int64) :: cnt,kt
select case(input_P_R0_sn_c)
   case(1:2) ! time-constant      
        link_P_R0_sn_c=link(cnt)%P_R0_sn_c(1)               
   case(3:4) ! time-varying      
        link_P_R0_sn_c=link(cnt)%P_R0_sn_c(kt)               
end select 
end function link_P_R0_sn_c

!-----------------------------------------------------------------------------
!
! link_b1_sn_c
!
!-----------------------------------------------------------------------------

function link_b1_sn_c(cnt,kt)
implicit none
real(real64) :: link_b1_sn_c
integer(int64) :: cnt,kt
select case(input_b1_sn_c)
   case(1:2) ! time-constant      
        link_b1_sn_c=link(cnt)%b1_sn_c(1)               
   case(3:4) ! time-varying      
        link_b1_sn_c=link(cnt)%b1_sn_c(kt)               
end select 
end function link_b1_sn_c

!-----------------------------------------------------------------------------
!
! link_d1_sn_c
!
!-----------------------------------------------------------------------------

function link_d1_sn_c(cnt,kt)
implicit none
real(real64) :: link_d1_sn_c
integer(int64) :: cnt,kt
select case(input_d1_sn_c)
   case(1:2) ! time-constant      
        link_d1_sn_c=link(cnt)%d1_sn_c(1)               
   case(3:4) ! time-varying      
        link_d1_sn_c=link(cnt)%d1_sn_c(kt)               
end select 
end function link_d1_sn_c

!-----------------------------------------------------------------------------
!
! link_b2_sn_c
!
!-----------------------------------------------------------------------------

function link_b2_sn_c(cnt,kt)
implicit none
real(real64) :: link_b2_sn_c
integer(int64) :: cnt,kt
select case(input_b2_sn_c)
   case(1:2) ! time-constant      
        link_b2_sn_c=link(cnt)%b2_sn_c(1)               
   case(3:4) ! time-varying      
        link_b2_sn_c=link(cnt)%b2_sn_c(kt)               
end select 
end function link_b2_sn_c

!-----------------------------------------------------------------------------
!
! link_d2_sn_c
!
!-----------------------------------------------------------------------------

function link_d2_sn_c(cnt,kt)
implicit none
real(real64) :: link_d2_sn_c
integer(int64) :: cnt,kt
select case(input_d2_sn_c)
   case(1:2) ! time-constant      
        link_d2_sn_c=link(cnt)%d2_sn_c(1)               
   case(3:4) ! time-varying      
        link_d2_sn_c=link(cnt)%d2_sn_c(kt)               
end select 
end function link_d2_sn_c

!-----------------------------------------------------------------------------
!
! link_Q_sf_outlet_i 
!
!-----------------------------------------------------------------------------

function link_Q_sf_outlet_i (cnt,kt)
implicit none
real(real64) :: link_Q_sf_outlet_i
integer(int64) :: cnt,kt
select case(input_Q_sf_outlet_i)
   case(1:2) ! time-constant      
        link_Q_sf_outlet_i =link(cnt)%Q_sf_outlet_i (1)               
   case(3:4) ! time-varying      
        link_Q_sf_outlet_i =link(cnt)%Q_sf_outlet_i (kt)               
end select 
end function link_Q_sf_outlet_i 

!-----------------------------------------------------------------------------
!
! link_rkS_sf_c
!
!-----------------------------------------------------------------------------

function link_rkS_sf_c(cnt,kt)
implicit none
real(real64) :: link_rkS_sf_c
integer(int64) :: cnt,kt
select case(input_rkS_sf_c)
   case(1:2) ! time-constant      
        link_rkS_sf_c=link(cnt)%rkS_sf_c(1)               
   case(3:4) ! time-varying      
        link_rkS_sf_c=link(cnt)%rkS_sf_c(kt)               
end select 
end function link_rkS_sf_c



end module sgwf_mod