!-----------------------------------------------------------------------------
!
! LOAD_HEADER
!
!-----------------------------------------------------------------------------

subroutine load_input

use iso_fortran_env
use sgwf_mod

implicit none

integer(int64) :: n_file
integer(int64) :: ic

character(len=512) :: row

n_file=48
open(n_file,file='input_dhm.dat',form="formatted",action="read")

read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') ''//achar(27)//'[38;2;160;73;80m---------------------------------------------------------------------------'
write(6,'(a)') '! SPACE'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_x"
read(row,*,iostat=ic) delta_x
if (ic/=0) then
   stop "error when reading the parameter file, delta_x"
end if
write(6,'(a,13x,f10.2)') 'Grid spacing along the x-direction =   ', delta_x

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_y"
read(row,*,iostat=ic) delta_y
if (ic/=0) then
   stop "error when reading the parameter file, delta_y"
end if
write(6,'(a,15x,f10.2)') 'Grid spacing along the y-direction = ', delta_y

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, N"
read(row,*,iostat=ic) N
if (ic/=0) then
   stop "error when reading the parameter file, N"
end if
write(6,'(a,2x,i8)') 'Number of row, DEM size along the y-direction =  ', N

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, M"
read(row,*,iostat=ic) M
if (ic/=0) then
   stop "error when reading the parameter file, M"
end if
write(6,'(a,i8)') 'Number of column, DEM size along the x-direction = ',M

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, xllcorner"
read(row,*,iostat=ic) xllcorner
if (ic/=0) then
   stop "error when reading the parameter file, xllcorner"
end if
write(6,'(a,21x,f20.12)') 'X low left corner coordinate = ', xllcorner

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, yllcorner"
read(row,*,iostat=ic) yllcorner
if (ic/=0) then
   stop "error when reading the parameter file, yllcorner"
end if
write(6,'(a,21x,f20.12)') 'Y low left corner coordinate = ', yllcorner

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, NoData"
read(row,*,iostat=ic) nodata
if (ic/=0) then
   stop "error when reading the parameter file, NoData"
end if
write(6,'(a,43x,f10.2)') 'NoData = ', nodata

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, id_ch_main"
read(row,*,iostat=ic) id_ch_main
if (ic/=0) then
   stop "error when reading the parameter file, id_ch_main"
end if
write(6,'(a,38x,i8)') 'id_ch_main = ', id_ch_main

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rs_x"
read(row,*,iostat=ic) rs_x
if (ic/=0) then
   stop "error when reading the parameter file, rs_x"
end if
write(output_unit,'(a, 16x, f20.10)') 'River section x-coordinate rs_x = ', rs_x

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rs_y"
read(row,*,iostat=ic) rs_y
if (ic/=0) then
   stop "error when reading the parameter file, rs_y"
end if
write(output_unit,'(a, 16x, f20.10)') 'River section y-coordinate rs_y = ', rs_y


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! TIME'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, delta_t"
read(row,*,iostat=ic) delta_t
if (ic/=0) then
   stop "error when reading the parameter file, delta_t"
end if
write(6,'(a,20x,f10.2)') 'Time interval = ', delta_t

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, k_db"
read(row,*,iostat=ic) k_db
if (ic/=0) then
   stop "error when reading the parameter file, k_db"
end if
write(6,'(a,7x,i8)') 'Total number of intervals = ', k_db

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, k_isim"
read(row,*,iostat=ic) k_isim
if (ic/=0) then
   stop "error when reading the parameter file, k_isim"
end if
write(6,'(a,7x,i8)') 'Start simulation interval = ', k_isim

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, k_fsim"
read(row,*,iostat=ic) k_fsim
if (ic/=0) then
   stop "error when reading the parameter file, k_fsim"
end if
write(6,'(a,9x,i8)') 'End simulation interval = ', k_fsim


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! METEO inputs options'
write(6,'(a)') '! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_p_a"
read(row,*,iostat=ic) input_p
if (ic/=0) then
   stop "error when reading the parameter file, input_p_a"
end if
write(6,'(a,25x,i8)') 'input_p = ', input_p

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_p_a"
read(row,*,iostat=ic) input_p_a
if (ic/=0) then
   stop "error when reading the parameter file, input_p_a"
end if
write(6,'(a,23x,i8)') 'input_p_a = ', input_p_a

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_T_z1"
read(row,*,iostat=ic) input_T_z1
if (ic/=0) then
   stop "error when reading the parameter file, input_T_z1"
end if
write(6,'(a,22x,i8)') 'input_T_z1 = ', input_T_z1

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_T_z2"
read(row,*,iostat=ic) input_T_z2
if (ic/=0) then
   stop "error when reading the parameter file, input_T_z2"
end if
write(6,'(a,22x,i8)') 'input_T_z2 = ', input_T_z2

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_u_z2"
read(row,*,iostat=ic) input_u_z2
if (ic/=0) then
   stop "error when reading the parameter file, input_u_z2"
end if
write(6,'(a,22x,i8)') 'input_u_z2 = ', input_u_z2

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rh_z2"
read(row,*,iostat=ic) input_rh_z2
if (ic/=0) then
   stop "error when reading the parameter file, input_rh_z2"
end if
write(6,'(a,21x,i8)') 'input_rh_z2 = ', input_rh_z2

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_Qn"
read(row,*,iostat=ic) input_Qn
if (ic/=0) then
   stop "error when reading the parameter file, input_Qn"
end if
write(6,'(a,24x,i8)') 'input_Qn = ', input_Qn


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! SI units conversion: input data units -> SI units'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, p_SI"
read(row,*,iostat=ic) p_SI
if (ic/=0) then
   stop "error when reading the parameter file, p_SI"
end if
write(6,'(a,4x,e10.2)') 'Precipitation p (mm/h -> m/s) = ', p_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, p_a_SI"
read(row,*,iostat=ic) p_a_SI
if (ic/=0) then
   stop "error when reading the parameter file, p_a"
end if
write(6,'(a,5x,f10.2)') 'Atmopheric pressure p_a (Pa) = ', p_a_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, T_z1_SI"
read(row,*,iostat=ic) T_z1_SI
if (ic/=0) then
   stop "error when reading the parameter file, T_z1_SI"
end if
write(6,'(a,6x,f10.2)') 'Temperature T_z1 (°C -> K) = ', T_z1_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, T_z2_SI"
read(row,*,iostat=ic) T_z2_SI
if (ic/=0) then
   stop "error when reading the parameter file, T_z2_SI"
end if
write(6,'(a,6x,f10.2)') 'Temperature T_z2 (°C -> K) = ', T_z2_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, u_z2_SI"
read(row,*,iostat=ic) u_z2_SI
if (ic/=0) then
   stop "error when reading the parameter file, u_z2_SI"
end if
write(6,'(a,9x,f10.2)') 'Wind velocity u_z2 (m/s) = ', u_z2_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rh_z2_SI"
read(row,*,iostat=ic) rh_z2_SI
if (ic/=0) then
   stop "error when reading the parameter file, rh_z2_SI"
end if
write(6,'(a,11x,f10.2)') 'Umidity rh_z2 (% -> -) = ', rh_z2_SI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, Qn_SI"
read(row,*,iostat=ic) Qn_SI
if (ic/=0) then
   stop "error when reading the parameter file, Qn_SI"
end if
write(6,'(a,7x,f10.2)') 'Net radiation rQn (% -> -) = ', Qn_SI


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! RUNOFF GENERATION Parameters options'
write(6,'(a)') '! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rk_Storage"
read(row,*,iostat=ic) input_rk_Storage
if (ic/=0) then
   stop "error when reading the parameter file, input_rk_Storage"
end if
write(6,'(a,16x,i8)') 'input_rk_Storage = ', input_rk_Storage

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rk_theta_up"
read(row,*,iostat=ic) input_rk_theta_up
if (ic/=0) then
   stop "error when reading the parameter file, input_rk_theta_up"
end if
write(6,'(a,15x,i8)') 'input_rk_theta_up = ', input_rk_theta_up


call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rk_theta_low"
read(row,*,iostat=ic) input_rk_theta_low
if (ic/=0) then
   stop "error when reading the parameter file, input_rk_theta_low"
end if
write(6,'(a,14x,i8)') 'input_rk_theta_low = ', input_rk_theta_low

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_h"
read(row,*,iostat=ic) input_h
if (ic/=0) then
   stop "error when reading the parameter file, input_h"
end if
write(6,'(a,25x,i8)') 'input_h = ', input_h

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rl_min"
read(row,*,iostat=ic) input_rl_min
if (ic/=0) then
   stop "error when reading the parameter file, input_rl_min"
end if
write(6,'(a,20x,i8)') 'input_rl_min = ', input_rl_min

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, nput_LAI"
read(row,*,iostat=ic) input_LAI
if (ic/=0) then
   stop "error when reading the parameter file, nput_LAI"
end if
write(6,'(a,23x,i8)') 'input_LAI = ', input_LAI

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_Cc"
read(row,*,iostat=ic) input_Cc
if (ic/=0) then
   stop "error when reading the parameter file, input_Cc"
end if
write(6,'(a,24x,i8)') 'input_Cc = ', input_Cc

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rn"
read(row,*,iostat=ic) input_rn
if (ic/=0) then
   stop "error when reading the parameter file, input_rn"
end if
write(6,'(a,24x,i8)') 'input_rn = ', input_rn

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rm"
read(row,*,iostat=ic) input_rm
if (ic/=0) then
   stop "error when reading the parameter file, input_rm"
end if
write(6,'(a,24x,i8)') 'input_rm = ', input_rm

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_psi_1"
read(row,*,iostat=ic) input_psi_1
if (ic/=0) then
   stop "error when reading the parameter file, input_psi_1"
end if
write(6,'(a,21x,i8)') 'input_psi_1 = ', input_psi_1

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rK_1"
read(row,*,iostat=ic) input_rK_1
if (ic/=0) then
   stop "error when reading the parameter file, input_rK_1"
end if
write(6,'(a,22x,i8)') 'input_rK_1 = ', input_rK_1

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_Z_low"
read(row,*,iostat=ic) input_Z_low
if (ic/=0) then
   stop "error when reading the parameter file, input_Z_low"
end if
write(6,'(a,21x,i8)') 'input_Z_low = ', input_Z_low

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_Z_up"
read(row,*,iostat=ic) input_Z_up
if (ic/=0) then
   stop "error when reading the parameter file, input_Z_up"
end if
write(6,'(a,22x,i8)') 'input_Z_up = ', input_Z_up

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_theta_r"
read(row,*,iostat=ic) input_theta_r
if (ic/=0) then
   stop "error when reading the parameter file, input_theta_r"
end if
write(6,'(a,19x,i8)') 'input_theta_r = ', input_theta_r

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rl_max"
read(row,*,iostat=ic) input_rl_max
if (ic/=0) then
   stop "error when reading the parameter file, input_rl_max"
end if
write(6,'(a,19x,i8)') 'iinput_rl_max = ', input_rl_max


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! RUNOFF GENERATION Computation Parameters'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, nr_ist"
read(row,*,iostat=ic) nr_ist
if (ic/=0) then
   stop "error when reading the parameter file, nr_ist"
end if
write(6,'(a,26x,i8)') 'nr_ist = ', nr_ist

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, nr_st"
read(row,*,iostat=ic) nr_st
if (ic/=0) then
   stop "error when reading the parameter file, nr_st"
end if
write(6,'(a,27x,i8)') 'nr_st = ', nr_st


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '--------------------------------------------------------------------------------'
write(6,'(a)') '! SURFACE FLOW Parameters options'
write(6,'(a)') '! (Steady uniform: 1, Steady non-uniform: 2, Unsteady uniform: 3, Unsteady non-uniform: 4)'
write(6,'(a)') '--------------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_v_sf"
read(row,*,iostat=ic) input_v_sf
if (ic/=0) then
   stop "error when reading the parameter file, input_v_sf"
end if
write(6,'(a,22x,i8)') 'input_v_sf = ', input_v_sf

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_v_gwf"
read(row,*,iostat=ic) input_v_gwf
if (ic/=0) then
   stop "error when reading the parameter file, input_v_gwf"
end if
write(6,'(a,21x,i8)') 'input_v_gwf = ', input_v_gwf

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_eQ_sf_outflow"
read(row,*,iostat=ic) input_eQ_sf_outflow
if (ic/=0) then
   stop "error when reading the parameter file, input_eQ_sf_outflow"
end if
write(6,'(a,13x,i8)') 'input_eQ_sf_outflow = ', input_eQ_sf_outflow

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_W_R0_sn_c"
read(row,*,iostat=ic) input_W_R0_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_W_R0_sn_c"
end if
write(6,'(a,17x,i8,i8)') 'input_W_R0_sn_c = ', input_W_R0_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_P_R0_sn_c"
read(row,*,iostat=ic) input_P_R0_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_P_R0_sn_c"
end if
write(6,'(a,17x,i8,i8)') 'input_P_R0_sn_c = ', input_P_R0_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_b1_sn_c"
read(row,*,iostat=ic) input_b1_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_b1_sn_c"
end if
write(6,'(a,19x,i8,i8)') 'input_b1_sn_c = ', input_b1_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_d1_sn_c"
read(row,*,iostat=ic) input_d1_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_d1_sn_c"
end if
write(6,'(a,19x,i8,i8)') 'input_d1_sn_c = ', input_d1_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_b2_sn_c"
read(row,*,iostat=ic) input_b2_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_b2_sn_c"
end if
write(6,'(a,19x,i8,i8)') 'input_b2_sn_c = ', input_b2_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_d2_sn_c"
read(row,*,iostat=ic) input_d2_sn_c
if (ic/=0) then
   stop "error when reading the parameter file, input_d2_sn_c"
end if
write(6,'(a,19x,i8,i8)') 'input_d2_sn_c = ', input_d2_sn_c

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_Q_sf_outlet_i"
read(row,*,iostat=ic) input_Q_sf_outlet_i
if (ic/=0) then
   stop "error when reading the parameter file, input_Q_sf_outlet_i"
end if
write(6,'(a,13x,i8)') 'input_Q_sf_outlet_i = ', input_Q_sf_outlet_i

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, input_rkS_sf_c"
read(row,*,iostat=ic) input_rkS_sf_c
if (ic/=0) then
   stop "error when reading the parameter file, input_rkS_sf_c"
end if
write(6,'(a,18x,i8)') 'input_rkS_sf_c = ', input_rkS_sf_c

read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! SURFACE FLOW Computation Parameters'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, nr_sf"
read(row,*,iostat=ic) nr_sf
if (ic/=0) then
   stop "error when reading the parameter file, nr_sf"
end if
write(6,'(a,27x,i8)') 'nr_sf = ', nr_sf

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, max_it_mc"
read(row,*,iostat=ic) max_it_mc
if (ic/=0) then
   stop "error when reading the parameter file, max_it_mc"
end if
write(6,'(a,23x,i8)') 'max_it_mc = ', max_it_mc


write(6,'(a)') '---------------------------------------------------------------------------'

write(6,*) ''
write(6,*) ''

close(48)

!---------------------------------------------------------------------------------------------------------

n_file=48
open(n_file,file='constant_mph.dat',form="formatted",action="read")

read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! RUNOFF GENERATION Parameters steady uniform'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, p_su"
read(row,*,iostat=ic) p_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, p_su"
end if
write(6,'(a,32x,f10.2)') 'p = ', p_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, p_a_su"
read(row,*,iostat=ic) p_a_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, p_a_su"
end if
write(6,'(a,30x,f10.2)') 'p_a = ', p_a_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, T_z1_su"
read(row,*,iostat=ic) T_z1_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, T_z1_su"
end if
write(6,'(a,29x,f10.2)') 'T_z1 = ', T_z1_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, T_z2_su"
read(row,*,iostat=ic) T_z2_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, T_z2_su"
end if
write(6,'(a,29x,f10.2)') 'T_z2 = ', T_z2_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, u_z2_su"
read(row,*,iostat=ic) u_z2_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, u_z2_su"
end if
write(6,'(a,29x,f10.2)') 'u_z2 = ', u_z2_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, rh_z2_su"
read(row,*,iostat=ic) rh_z2_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, rh_z2_su"
end if
write(6,'(a,28x,f10.2)') 'rh_z2 = ', rh_z2_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading constant_mph.dat, Qn_su"
read(row,*,iostat=ic) Qn_su
if (ic/=0) then
   stop "error when reading constant_mph.dat, Qn_su"
end if
write(6,'(a,31x,f10.2)') 'Qn = ', Qn_su

read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! RUNOFF GENERATION Parameters steady uniform'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rk_Storage"
read(row,*,iostat=ic) rk_Storage_su
if (ic/=0) then
   stop "error when reading the parameter file, rk_Storage"
end if
write(6,'(a,23x,f10.2)') 'rk_Storage = ', rk_Storage_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rk_theta_up"
read(row,*,iostat=ic) rk_theta_up_su
if (ic/=0) then
   stop "error when reading the parameter file, rk_theta_up"
end if
write(6,'(a,22x,f10.2)') 'rk_theta_up = ', rk_theta_up_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rk_theta_low"
read(row,*,iostat=ic) rk_theta_low_su
if (ic/=0) then
   stop "error when reading the parameter file, rk_theta_low"
end if
write(6,'(a,21x,f10.2)') 'rk_theta_low = ', rk_theta_low_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, h"
read(row,*,iostat=ic) h_su
if (ic/=0) then
   stop "error when reading the parameter file, h"
end if
write(6,'(a,32x,f10.2)') 'h = ', h_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rl_min"
read(row,*,iostat=ic) rl_min_su
if (ic/=0) then
   stop "error when reading the parameter file, rl_min"
end if
write(6,'(a,27x,f10.2)') 'rl_min = ', rl_min_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, LAI"
read(row,*,iostat=ic) LAI_su
if (ic/=0) then
   stop "error when reading the parameter file, LAI"
end if
write(6,'(a,30x,f10.2)') 'LAI = ', LAI_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, Cc"
read(row,*,iostat=ic) Cc_su
if (ic/=0) then
   stop "error when reading the parameter file, Cc"
end if
write(6,'(a,31x,e10.2)') 'Cc = ', Cc_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rn"
read(row,*,iostat=ic) rn_su
if (ic/=0) then
   stop "error when reading the parameter file, rn"
end if
write(6,'(a,31x,f10.2)') 'rn = ', rn_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rm"
read(row,*,iostat=ic) rm_su
if (ic/=0) then
   stop "error when reading the parameter file, rm"
end if
write(6,'(a,31x,f10.2)') 'rm = ', rm_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, psi_1"
read(row,*,iostat=ic) psi_1_su
if (ic/=0) then
   stop "error when reading the parameter file, psi_1"
end if
write(6,'(a,28x,f10.2)') 'psi_1 = ', psi_1_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rK_1"
read(row,*,iostat=ic) rK_1_su
if (ic/=0) then
   stop "error when reading the parameter file, rK_1"
end if
write(6,'(a,29x,e10.2)') 'rK_1 = ', rK_1_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, Z_low"
read(row,*,iostat=ic) Z_low_su
if (ic/=0) then
   stop "error when reading the parameter file, Z_low"
end if
write(6,'(a,28x,f10.2)') 'Z_low = ', Z_low_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, Z_up"
read(row,*,iostat=ic) Z_up_su
if (ic/=0) then
   stop "error when reading the parameter file, Z_up"
end if
write(6,'(a,29x,f10.2)') 'Z_up = ', Z_up_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, theta_r"
read(row,*,iostat=ic) theta_r_su
if (ic/=0) then
   stop "error when reading the parameter file, theta_r"
end if
write(6,'(a,26x,f10.2)') 'theta_r = ', theta_r_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rl_max"
read(row,*,iostat=ic) rl_max_su
if (ic/=0) then
   stop "error when reading the parameter file, rl_max"
end if
write(6,'(a,27x,f10.2)') 'rl_max = ', rl_max_su


read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"
read(n_file,"(a)",iostat=ic) row ! read a comment line
if (ic/=0) stop "error when reading the parameter file"

write(6,'(a)') '---------------------------------------------------------------------------'
write(6,'(a)') '! SURFACE FLOW Parameters steady uniform'
write(6,'(a)') '---------------------------------------------------------------------------'

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, v_sf"
read(row,*,iostat=ic) v_sf_su
if (ic/=0) then
   stop "error when reading the parameter file, v_sf"
end if
write(6,'(a,29x,f10.2)') 'v_sf = ', v_sf_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, v_gwf"
read(row,*,iostat=ic) v_gwf_su
if (ic/=0) then
   stop "error when reading the parameter file, v_gwf"
end if
write(6,'(a,28x,f10.2)') 'v_gwf = ', v_gwf_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, eQ_sf_outflow"
read(row,*,iostat=ic) eQ_sf_outflow_su
if (ic/=0) then
   stop "error when reading the parameter file, eQ_sf_outflow"
end if
write(6,'(a,24x,e10.2)') 'eQ_sf_outflow = ', eQ_sf_outflow_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, W_R0_sn_c"
read(row,*,iostat=ic) W_R0_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, W_R0_sn_c"
end if
write(6,'(a,24x,f10.2)') 'W_R0_sn_c = ', W_R0_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, P_R0_sn_c"
read(row,*,iostat=ic) P_R0_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, P_R0_sn_c"
end if
write(6,'(a,24x,f10.2)') 'P_R0_sn_c = ', P_R0_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, b1_sn_c"
read(row,*,iostat=ic) b1_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, b1_sn_c"
end if
write(6,'(a,26x,f10.2)') 'b1_sn_c = ', b1_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, d1_sn_c"
read(row,*,iostat=ic) d1_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, d1_sn_c"
end if
write(6,'(a,26x,f10.2)') 'd1_sn_c = ', d1_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, b2_sn_c"
read(row,*,iostat=ic) b2_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, b2_sn_c"
end if
write(6,'(a,26x,f10.2)') 'b2_sn_c = ', b2_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, d2_sn_c"
read(row,*,iostat=ic) d2_sn_c_su
if (ic/=0) then
   stop "error when reading the parameter file, d2_sn_c"
end if
write(6,'(a,26x,f10.2)') 'd2_sn_c = ', d2_sn_c_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, Q_sf_outlet_i"
read(row,*,iostat=ic) Q_sf_outlet_i_su
if (ic/=0) then
   stop "error when reading the parameter file, Q_sf_outlet_i"
end if
write(6,'(a,20x,f10.2)') 'Q_sf_outlet_i = ', Q_sf_outlet_i_su

call rrow(n_file,row,ic)
if (ic/=0) stop "error when reading the parameter file, rkS_sf_c"
read(row,*,iostat=ic) rkS_sf_c_su
if (ic/=0) then
   stop "error when reading the parameter file, rkS_sf_c"
end if
write(6,'(a,25x,f10.2)') 'rkS_sf_c = ', rkS_sf_c_su

write(6,'(a)') '---------------------------------------------------------------------------'//achar(27)//'[0m'
write(6,*) ''
write(6,*) ''

close(48)

end subroutine load_input