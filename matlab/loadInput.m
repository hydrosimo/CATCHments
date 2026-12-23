% ========================================================================
% function: loading input.dat from DHM-2025 - Distributed Hydrologic Model
% ========================================================================

function [delta_x, delta_y, N, M, xllcorner, yllcorner, nodata, id_ch_main, ...
    delta_t, k_isim, k_fsim, k_db, inp_p, inp_p_a, inp_T_z1, inp_T_z2, ...
    inp_u_z2, inp_rh_z2, inp_Qn, nr_sf, v_sf, v_gwf] = loadInput(filename)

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
    for i=1:3
        fgetl(fid);
    end
    delta_t = cat_num(fid);
    k_isim = cat_num(fid);
    k_fsim = cat_num(fid);
    k_db = cat_num(fid);
    for i=1:4
        fgetl(fid);
    end
    inp_p = cat_num(fid);
    inp_p_a = cat_num(fid);
    inp_T_z1 = cat_num(fid);
    inp_T_z2 = cat_num(fid);
    inp_u_z2 = cat_num(fid);
    inp_rh_z2 = cat_num(fid);
    inp_Qn = cat_num(fid);
    % inp_par = cat_num(fid);
    for i=1:25
        fgetl(fid);
    end 
    nr_sf = cat_num(fid);
    fgetl(fid);
    v_sf = cat_num(fid);
    v_gwf = cat_num(fid);
    fclose(fid);
end

function value = cat_num(fid)
    ls = strsplit(fgetl(fid), '=');  % Funzione per estrarre il valore numerico da una riga
    value = str2double(ls{end});
    if isempty(value)
        error('Errore nella lettura del file: valore non valido in %s', ls{1});
    end
end
