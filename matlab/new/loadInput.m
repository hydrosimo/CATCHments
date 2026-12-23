% ========================================================================
% function: loading input.dat from DHM-2025 - Distributed Hydrologic Model
% ========================================================================

function [delta_x, delta_y, N, M, xllcorner, yllcorner, nodata, id_ch_main, rs_x, rs_y ...
    delta_t, k_db, k_isim, k_fsim, inp_p, inp_p_a, inp_T_z1, inp_T_z2, ...
    inp_u_z2, inp_rh_z2, inp_Qn, inp_rk_Storage, inp_rk_theta_up, inp_rk_theta_low, ...
    inp_h, inp_rl_min, inp_LAI, inp_Cc, inp_rn, inp_rm, inp_psi_1, inp_rK_1, ...
    inp_Z_low, inp_Z_up, inp_theta_r, inp_rl_max, inp_v_sf, inp_v_gwf, inp_eQ_sf_outflow, ...
    inp_W_R0_sn_c, inp_P_R0_sn_c, inp_b1_sn_c, inp_d1_sn_c, inp_b2_sn_c, inp_d2_sn_c, ...
    inp_Q_sf_outlet_i, inp_rkS_sf_c, nr_sf] = loadInput(filename)

    fid = fopen(filename, 'r');
    if fid == -1
        error('Impossibile aprire il file: %s', filename);
    end
    for i=1:3
        fgetl(fid);
    end
    delta_x = cat_num(fid);
    delta_y = cat_num(fid);
    N = cat_num(fid);
    M = cat_num(fid);
    xllcorner = cat_num(fid);
    yllcorner = cat_num(fid);
    nodata = cat_num(fid);
    id_ch_main = cat_num(fid);
    rs_x = cat_num(fid);
    rs_y = cat_num(fid);
    for i=1:3
        fgetl(fid);
    end
    delta_t = cat_num(fid);
    k_db = cat_num(fid);
    k_isim = cat_num(fid);
    k_fsim = cat_num(fid);
    for i=1:5
        fgetl(fid);
    end
    inp_p = cat_num(fid);
    inp_p_a = cat_num(fid);
    inp_T_z1 = cat_num(fid);
    inp_T_z2 = cat_num(fid);
    inp_u_z2 = cat_num(fid);
    inp_rh_z2 = cat_num(fid);
    inp_Qn = cat_num(fid);
    for i=1:17
        fgetl(fid);
    end 
    inp_rk_Storage = cat_num(fid);
    inp_rk_theta_up = cat_num(fid);
    inp_rk_theta_low = cat_num(fid);
    inp_h = cat_num(fid);
    inp_rl_min = cat_num(fid);
    inp_LAI = cat_num(fid);
    inp_Cc = cat_num(fid); 
    inp_rn = cat_num(fid); 
    inp_rm = cat_num(fid);  
    inp_psi_1 = cat_num(fid);  
    inp_rK_1 = cat_num(fid);  
    inp_Z_low = cat_num(fid); 
    inp_Z_up = cat_num(fid); 
    inp_theta_r = cat_num(fid); 
    inp_rl_max = cat_num(fid);
    for i=1:11
        fgetl(fid);
    end
    inp_v_sf = cat_num(fid);
    inp_v_gwf = cat_num(fid);
    inp_eQ_sf_outflow = cat_num(fid);
    inp_W_R0_sn_c = cat_num(fid);
    inp_P_R0_sn_c = cat_num(fid);
    inp_b1_sn_c = cat_num(fid);
    inp_d1_sn_c = cat_num(fid);
    inp_b2_sn_c = cat_num(fid);
    inp_d2_sn_c = cat_num(fid);
    inp_Q_sf_outlet_i = cat_num(fid);
    inp_rkS_sf_c = cat_num(fid);
    for i=1:4
        fgetl(fid);
    end
    nr_sf = cat_num(fid);
    fclose(fid);
end

function value = cat_num(fid)
    ls = strsplit(fgetl(fid), '=');  % Funzione per estrarre il valore numerico da una riga
    value = str2double(ls{end});
    if isempty(value)
        error('Errore nella lettura del file: valore non valido in %s', ls{1});
    end
end
