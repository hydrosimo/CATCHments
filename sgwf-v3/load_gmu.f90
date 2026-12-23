!-----------------------------------------------------------------------------
!
! LOAD_GMU
!
! The subroutine Load GeoMorfologic Units, loads tw_pt.bin, node.bin, link.bin.
!
!-----------------------------------------------------------------------------

subroutine load_gmu

use iso_fortran_env
use sgwf_mod

implicit none


! ----------------------------  LOADING DATA  -----------------------------------
! Load thalweg points binary file from LANDMARK
open(47,file='thalweg_pnt.bin',access='stream',status='old',form='unformatted')
read(47) n_pt
	
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file thalweg_pnt.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements = ', n_pt

allocate(tw_pt(n_pt))

do cnt_el = 1, n_pt
    read(47) tw_pt(cnt_el)%id_pt
    read(47) tw_pt(cnt_el)%i
    read(47) tw_pt(cnt_el)%j
    read(47) tw_pt(cnt_el)%z
    read(47) tw_pt(cnt_el)%fldir
    read(47) tw_pt(cnt_el)%fldir_ss
    read(47) tw_pt(cnt_el)%a_in
    read(47) tw_pt(cnt_el)%upl
    read(47) tw_pt(cnt_el)%dpl
    ! read(47) tw_pt(cnt_el)%pos_node
    ! read(47) tw_pt(cnt_el)%n_ptin
	! if (tw_pt(cnt_el)%n_ptin > 0) then
	! 	allocate(tw_pt(cnt_el)%id_ptin(tw_pt(cnt_el)%n_ptin))
	! 	read(47) tw_pt(cnt_el)%id_ptin(1:tw_pt(cnt_el)%n_ptin)
	! end if
    read(47) tmp_i32  ! pos_node
    read(47) tmp_i32  ! n_ptin
	if (tmp_i32 > 0) then
		allocate(tmp_in(tmp_i32))  ! n_ptin 
		read(47) tmp_in(1:tmp_i32)
		deallocate(tmp_in)
	end if
end do

close (47)


! Load thalweg points binary file from GMU
open(48,file='thalweg_pnt_gu.bin',access='stream',status='old',form='unformatted')
	
write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file thalweg_pnt_gu.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements = ', n_pt

do cnt_el = 1, n_pt
! WRITE(6,*) 'cnt_el', cnt_el
   read(48) tw_pt(cnt_el)%pos_node
! WRITE(6,*) 'tw_pt(cnt_el)%pos_node', tw_pt(cnt_el)%pos_node
   read(48) tw_pt(cnt_el)%n_ptin
! WRITE(6,*) 'tw_pt(cnt_el)%n_ptin', tw_pt(cnt_el)%n_ptin
	if (tw_pt(cnt_el)%n_ptin > 0) then
		allocate(tw_pt(cnt_el)%id_ptin(tw_pt(cnt_el)%n_ptin))
		read(48) tw_pt(cnt_el)%id_ptin(1:tw_pt(cnt_el)%n_ptin)
	end if
   read(48) tw_pt(cnt_el)%id_gu   ! aggiunto 24/10/2025
! WRITE(6,*) 'tw_pt(cnt_el)%id_gu', tw_pt(cnt_el)%id_gu
end do

close (48)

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
! PAUSE

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''


open(50,file='node.bin',access='stream',status='old',form='unformatted')
read(50) n_node

write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file node.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements = ', n_node

allocate(node(n_node))


! WRITE(6,*) 'QUI'

do cnt_nd=1,n_node
    read(50) node(cnt_nd)%id_node
    read(50) node(cnt_nd)%id_twpt
    read(50) node(cnt_nd)%n_lkin

! WRITE(6,*) 'node(cnt_nd)%id_node',node(cnt_nd)%id_node
! WRITE(6,*) 'node(cnt_nd)%id_twpt',node(cnt_nd)%id_twpt
! WRITE(6,*) ' node(cnt_nd)%n_lkin', node(cnt_nd)%n_lkin


    if (node(cnt_nd)%n_lkin > 0) then
        allocate(node(cnt_nd)%id_lkin(node(cnt_nd)%n_lkin))
        read(50) node(cnt_nd)%id_lkin(1:node(cnt_nd)%n_lkin)
    end if

! WRITE(6,*) 'QUI 2'

    read(50) node(cnt_nd)%id_lkout
    read(50) node(cnt_nd)%Z
    read(50) node(cnt_nd)%dim_dac

! WRITE(6,*) 'node(cnt_nd)%dim_dac = ',node(cnt_nd)%dim_dac

    if (node(cnt_nd)%dim_dac > 0) then
        allocate(node(cnt_nd)%d(node(cnt_nd)%dim_dac))
        allocate(node(cnt_nd)%A(node(cnt_nd)%dim_dac))
        read(50) node(cnt_nd)%d(1:node(cnt_nd)%dim_dac)
        read(50) node(cnt_nd)%A(1:node(cnt_nd)%dim_dac)
    end if      

! MET
    select case(input_p)
       case(1:2) ! time-constant
          allocate(node(cnt_nd)%p(1)) 
       case(3:4) ! time-varying
          allocate(node(cnt_nd)%p(k_isim:k_fsim))   
    end select 
    select case(input_p_a)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%p_a(1))
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%p_a(k_isim:k_fsim))    
    end select 
    select case(input_T_z1)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%T_z1(1))  
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%T_z1(k_isim:k_fsim))     
    end select 
    select case(input_T_z2)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%T_z2(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%T_z2(k_isim:k_fsim))    
    end select 
    select case(input_u_z2)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%u_z2(1))
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%u_z2(k_isim:k_fsim))    
    end select 
    select case(input_rh_z2)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rh_z2(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rh_z2(k_isim:k_fsim))   
    end select 
    select case(input_Qn)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%Qn(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%Qn(k_isim:k_fsim))   
    end select 

! PAR
    select case(input_rk_Storage)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rk_Storage(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rk_Storage(k_isim:k_fsim))   
    end select 
    select case(input_rk_theta_up)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rk_theta_up(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rk_theta_up(k_isim:k_fsim))   
    end select
    select case(input_rk_theta_low)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rk_theta_low(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rk_theta_low(k_isim:k_fsim))   
    end select 
    select case(input_h)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%h(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%h(k_isim:k_fsim))   
    end select
    select case(input_rl_min)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rl_min(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rl_min(k_isim:k_fsim))   
    end select
    select case(input_LAI)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%LAI(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%LAI(k_isim:k_fsim))   
    end select   
    select case(input_Cc)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%Cc(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%Cc(k_isim:k_fsim))   
    end select 
    select case(input_rn)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rn(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rn(k_isim:k_fsim))   
    end select 
    select case(input_rm)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rm(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rm(k_isim:k_fsim))   
    end select 
    select case(input_psi_1)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%psi_1(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%psi_1(k_isim:k_fsim))   
    end select
    select case(input_rK_1)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rK_1(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rK_1(k_isim:k_fsim))   
    end select
    select case(input_Z_low)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%Z_low(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%Z_low(k_isim:k_fsim))   
    end select  
    select case(input_Z_up)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%Z_up(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%Z_up(k_isim:k_fsim))   
    end select
    select case(input_theta_r)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%theta_r(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%theta_r(k_isim:k_fsim))   
    end select 
    select case(input_rl_max)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%rl_max(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%rl_max(k_isim:k_fsim))   
    end select  

! IUH PAR
    select case(input_v_sf)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%v_sf(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%v_sf(k_isim:k_fsim))   
    end select
    select case(input_v_gwf)
        case(1:2) ! time-constant
           allocate(node(cnt_nd)%v_gwf(1)) 
        case(3:4) ! time-varying
           allocate(node(cnt_nd)%v_gwf(k_isim:k_fsim))   
    end select  
    
    allocate(node(cnt_nd)%Storage((k_isim-1):k_fsim))
    allocate(node(cnt_nd)%theta_up((k_isim-1):k_fsim))
    allocate(node(cnt_nd)%theta_low((k_isim-1):k_fsim))
    allocate(node(cnt_nd)%e_ip(k_isim:k_fsim))
    allocate(node(cnt_nd)%e_r(k_isim:k_fsim))
    allocate(node(cnt_nd)%e_i(k_isim:k_fsim))
    allocate(node(cnt_nd)%p_n(k_isim:k_fsim))
    allocate(node(cnt_nd)%f_e(k_isim:k_fsim))
    allocate(node(cnt_nd)%f_i(k_isim:k_fsim))
    allocate(node(cnt_nd)%dfd(k_isim:k_fsim))
    allocate(node(cnt_nd)%evaporazione(k_isim:k_fsim))
    allocate(node(cnt_nd)%wd(k_isim:k_fsim))
    allocate(node(cnt_nd)%surface_water(k_isim:k_fsim))
    allocate(node(cnt_nd)%subsurface_water(k_isim:k_fsim))
    allocate(node(cnt_nd)%delta(k_isim:k_fsim))
    allocate(node(cnt_nd)%gamma(k_isim:k_fsim))
    allocate(node(cnt_nd)%r_a(k_isim:k_fsim))

    allocate(node(cnt_nd)%A_H_sf(0:(k_fsim-(k_isim-1))*nr_sf))  
    allocate(node(cnt_nd)%IUH_sf((k_fsim-(k_isim-1))*nr_sf))
    allocate(node(cnt_nd)%A_H_gwf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(node(cnt_nd)%IUH_gwf((k_fsim-(k_isim-1))*nr_sf))

    ! allocate(node(cnt_nd)%Q_hm_sf((k_fsim-(k_isim-1))*nr_sf))
    ! allocate(node(cnt_nd)%Q_hm_gwf((k_fsim-(k_isim-1))*nr_sf))
    allocate(node(cnt_nd)%Q_hm_sf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(node(cnt_nd)%Q_hm_gwf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(node(cnt_nd)%Q_sf(0:(k_fsim-(k_isim-1))*nr_sf))

! WRITE(6,*) 'QUA'

    node(cnt_nd)%Storage=0.0
    node(cnt_nd)%theta_up=0.0
    node(cnt_nd)%theta_low=0.0
    node(cnt_nd)%e_ip=0.0
    node(cnt_nd)%e_r=0.0
    node(cnt_nd)%e_i=0.0
    node(cnt_nd)%p_n=0.0
    node(cnt_nd)%f_e=0.0
    node(cnt_nd)%f_i=0.0
    node(cnt_nd)%dfd=0.0
    node(cnt_nd)%evaporazione=0.0
    node(cnt_nd)%wd=0.0
    node(cnt_nd)%surface_water=0.0
    node(cnt_nd)%subsurface_water=0.0
    node(cnt_nd)%delta=0.0
    node(cnt_nd)%gamma=0.0
    node(cnt_nd)%r_a=0.0

    node(cnt_nd)%Q_hm_sf=0.0
    node(cnt_nd)%Q_hm_gwf=0.0
    node(cnt_nd)%Q_sf=0.0

end do

close(50)

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

open(51,file='link.bin',access='stream',status='old',form='unformatted')
read(51) n_link

write(6,*) ''
write(6, '(a)') ''//achar(27)//'[38;2;179;245;103mloading file link.bin...'//achar(27)//'[0m'
write(6, '(a, i12)'), 'number of elements = ', n_link

allocate(link(n_link))

do cnt_lk=1,n_link
    read(51) link(cnt_lk)%id_link
    read(51) link(cnt_lk)%n_pt
    if (link(cnt_lk)%n_pt > 0) then
        allocate(link(cnt_lk)%id_pt(link(cnt_lk)%n_pt))
        read(51) link(cnt_lk)%id_pt(1:link(cnt_lk)%n_pt)
    end if
    read(51) link(cnt_lk)%id_start
    read(51) link(cnt_lk)%id_end 
    read(51) link(cnt_lk)%length
    read(51) link(cnt_lk)%slope
    read(51) link(cnt_lk)%dim_dac
    if (link(cnt_lk)%n_pt > 0) then
        allocate(link(cnt_lk)%d(link(cnt_lk)%dim_dac))
        allocate(link(cnt_lk)%A(link(cnt_lk)%dim_dac))
        read(51) link(cnt_lk)%d(1:link(cnt_lk)%dim_dac)
        read(51) link(cnt_lk)%A(1:link(cnt_lk)%dim_dac)
    end if  

    select case(input_p)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%p(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%p(k_isim:k_fsim))    
    end select 
    select case(input_p_a)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%p_a(1))
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%p_a(k_isim:k_fsim))    
    end select 
    select case(input_T_z1)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%T_z1(1))  
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%T_z1(k_isim:k_fsim))     
    end select 
    select case(input_T_z2)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%T_z2(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%T_z2(k_isim:k_fsim))    
    end select 
    select case(input_u_z2)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%u_z2(1))
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%u_z2(k_isim:k_fsim))    
    end select 
    select case(input_rh_z2)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rh_z2(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rh_z2(k_isim:k_fsim))   
    end select 
    select case(input_Qn)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%Qn(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%Qn(k_isim:k_fsim))   
    end select 

! PAR
    select case(input_rk_Storage)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rk_Storage(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rk_Storage(k_isim:k_fsim))   
    end select 
    select case(input_rk_theta_up)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rk_theta_up(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rk_theta_up(k_isim:k_fsim))   
    end select
    select case(input_rk_theta_low)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rk_theta_low(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rk_theta_low(k_isim:k_fsim))   
    end select 
    select case(input_h)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%h(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%h(k_isim:k_fsim))   
    end select
    select case(input_rl_min)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rl_min(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rl_min(k_isim:k_fsim))   
    end select
    select case(input_LAI)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%LAI(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%LAI(k_isim:k_fsim))   
    end select   
    select case(input_Cc)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%Cc(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%Cc(k_isim:k_fsim))   
    end select 
    select case(input_rn)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rn(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rn(k_isim:k_fsim))   
    end select 
    select case(input_rm)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rm(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rm(k_isim:k_fsim))   
    end select 
    select case(input_psi_1)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%psi_1(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%psi_1(k_isim:k_fsim))   
    end select
    select case(input_rK_1)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rK_1(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rK_1(k_isim:k_fsim))   
    end select
    select case(input_Z_low)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%Z_low(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%Z_low(k_isim:k_fsim))   
    end select  
    select case(input_Z_up)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%Z_up(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%Z_up(k_isim:k_fsim))   
    end select
    select case(input_theta_r)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%theta_r(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%theta_r(k_isim:k_fsim))   
    end select 
    select case(input_rl_max)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rl_max(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rl_max(k_isim:k_fsim))   
    end select  

! IUH PAR
    select case(input_v_sf)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%v_sf(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%v_sf(k_isim:k_fsim))   
    end select
    select case(input_v_gwf)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%v_gwf(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%v_gwf(k_isim:k_fsim))   
    end select

! FLOW PAR
    select case(input_eQ_sf_outflow)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%eQ_sf_outflow(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%eQ_sf_outflow(k_isim:k_fsim))   
    end select
    select case(input_W_R0_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%W_R0_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%W_R0_sn_c(k_isim:k_fsim))   
    end select
    select case(input_P_R0_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%P_R0_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%P_R0_sn_c(k_isim:k_fsim))   
    end select
    select case(input_b1_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%b1_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%b1_sn_c(k_isim:k_fsim))   
    end select 
    select case(input_d1_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%d1_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%d1_sn_c(k_isim:k_fsim))   
    end select 
    select case(input_b2_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%b2_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%b2_sn_c(k_isim:k_fsim))   
    end select 
    select case(input_d2_sn_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%d2_sn_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%d2_sn_c(k_isim:k_fsim))   
    end select 
    select case(input_Q_sf_outlet_i)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%Q_sf_outlet_i(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%Q_sf_outlet_i(k_isim:k_fsim))   
    end select
    select case(input_rkS_sf_c)
        case(1:2) ! time-constant
           allocate(link(cnt_lk)%rkS_sf_c(1)) 
        case(3:4) ! time-varying
           allocate(link(cnt_lk)%rkS_sf_c(k_isim:k_fsim))   
    end select

    allocate(link(cnt_lk)%Storage((k_isim-1):k_fsim))
    allocate(link(cnt_lk)%theta_up((k_isim-1):k_fsim))
    allocate(link(cnt_lk)%theta_low((k_isim-1):k_fsim))
    allocate(link(cnt_lk)%e_ip(k_isim:k_fsim))
    allocate(link(cnt_lk)%e_r(k_isim:k_fsim))
    allocate(link(cnt_lk)%e_i(k_isim:k_fsim))
    allocate(link(cnt_lk)%p_n(k_isim:k_fsim))
    allocate(link(cnt_lk)%f_e(k_isim:k_fsim))
    allocate(link(cnt_lk)%f_i(k_isim:k_fsim))
    allocate(link(cnt_lk)%dfd(k_isim:k_fsim))
    allocate(link(cnt_lk)%evaporazione(k_isim:k_fsim))
    allocate(link(cnt_lk)%wd(k_isim:k_fsim))
    allocate(link(cnt_lk)%surface_water(k_isim:k_fsim))
    allocate(link(cnt_lk)%subsurface_water(k_isim:k_fsim))
    allocate(link(cnt_lk)%delta(k_isim:k_fsim))
    allocate(link(cnt_lk)%gamma(k_isim:k_fsim))
    allocate(link(cnt_lk)%r_a(k_isim:k_fsim))

    allocate(link(cnt_lk)%A_H_sf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%IUH_sf((k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%A_H_gwf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%IUH_gwf((k_fsim-(k_isim-1))*nr_sf))

    ! allocate(link(cnt_lk)%Q_hm_sf((k_fsim-(k_isim-1))*nr_sf))
    ! allocate(link(cnt_lk)%Q_hm_gwf((k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%Q_hm_sf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%Q_hm_gwf(0:(k_fsim-(k_isim-1))*nr_sf))   
    allocate(link(cnt_lk)%Q_out_sf(0:(k_fsim-(k_isim-1))*nr_sf))
    allocate(link(cnt_lk)%qq_overland((k_fsim-(k_isim-1))*nr_sf))

    link(cnt_lk)%Storage=0.0
    link(cnt_lk)%theta_up=0.0
    link(cnt_lk)%theta_low=0.0
    link(cnt_lk)%e_ip=0.0
    link(cnt_lk)%e_r=0.0
    link(cnt_lk)%e_i=0.0
    link(cnt_lk)%p_n=0.0
    link(cnt_lk)%f_e=0.0
    link(cnt_lk)%f_i=0.0
    link(cnt_lk)%dfd=0.0
    link(cnt_lk)%evaporazione=0.0
    link(cnt_lk)%wd=0.0
    link(cnt_lk)%surface_water=0.0
    link(cnt_lk)%subsurface_water=0.0
    link(cnt_lk)%delta=0.0
    link(cnt_lk)%gamma=0.0
    link(cnt_lk)%r_a=0.0

    link(cnt_lk)%Q_hm_sf=0.0
    link(cnt_lk)%Q_hm_gwf=0.0
    link(cnt_lk)%Q_out_sf=0.0
    link(cnt_lk)%qq_overland=0.0

end do 

close(51)

write(6, '(a)') ''//achar(27)//'[38;2;179;245;103m...completed'//achar(27)//'[0m'
write(6,*) ''

end subroutine load_gmu