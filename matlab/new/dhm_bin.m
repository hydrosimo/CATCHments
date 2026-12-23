% ========================================================================
%                   Distributed Hydrologic Model Video
% ========================================================================
%
%  Autore: Hydrology and Fluvial Morphodynamics Lab
%  Data: 14/02/2025
%  
%  Descrizione:
%  Creazione del video per la rappresentazione dei risultati del modello 
%  idrologico DHM-2025.
%
% ========================================================================

clear all
close all

file_path  = 'C:\path\to\run_folder\';                      % SP, Linux
file_input = 'C:\path\to\run_folder\input_dhm.dat';             % SP, Linux
file_radar = 'C:\path\to\run_folder\meteo\p\input_dhm\';          % SP, Linux

id_out = 107; % id del nodo di chiusura

% Creazione della cartella degli output
if ~exist(fullfile(file_path, 'fig'), 'dir')
    mkdir(fullfile(file_path, 'fig'))
end
if ~exist(fullfile(file_path, 'fig/node'), 'dir')
    mkdir(fullfile(file_path, 'fig/node'))
end
if ~exist(fullfile(file_path, 'fig/link'), 'dir')
    mkdir(fullfile(file_path, 'fig/link'))
end
if ~exist(fullfile(file_path, 'hecras/link/qL'), 'dir')
    mkdir(fullfile(file_path, 'hecras/link/qL'))
end
if ~exist(fullfile(file_path, 'hecras/link/Qo'), 'dir')
    mkdir(fullfile(file_path, 'hecras/link/Qo'))
end

% Loading data from input.dat by using loadInput function:
[delta_x, delta_y, N, M, xllcorner, yllcorner, nodata, id_ch_main, rs_x, rs_y, ...
    delta_t, k_db, k_isim, k_fsim, inp_p, inp_p_a, inp_T_z1, inp_T_z2, ...
    inp_u_z2, inp_rh_z2, inp_Qn, inp_rk_Storage, inp_rk_theta_up, inp_rk_theta_low, ...
    inp_h, inp_rl_min, inp_LAI, inp_Cc, inp_rn, inp_rm, inp_psi_1, inp_rK_1, ...
    inp_Z_low, inp_Z_up, inp_theta_r, inp_rl_max, inp_v_sf, inp_v_gwf, inp_eQ_sf_outflow, ...
    inp_W_R0_sn_c, inp_P_R0_sn_c, inp_b1_sn_c, inp_d1_sn_c, inp_b2_sn_c, inp_d2_sn_c, ...
    inp_Q_sf_outlet_i, inp_rkS_sf_c, nr_sf] = loadInput(file_input);
% Runoff generation options:
rgo = {'p', 'p_a', 'T_z1', 'T_z2', 'u_z2', 'rh_z2', 'Qn'}; 
val_rgo = [inp_p, inp_p_a, inp_T_z1, inp_T_z2, inp_u_z2, inp_rh_z2, inp_Qn]; % input values
% Runoff generation parameters:
rgp = {'rk_Storage', 'rk_theta_up', 'rk_theta_low', 'h', 'rl_min', 'LAI', ...
    'Cc', 'rn', 'rm', 'psi_1', 'rK_1', 'Z_low', 'Z_up', 'theta_r', 'rl_max'}; 
val_rgp = [inp_rk_Storage, inp_rk_theta_up, inp_rk_theta_low, inp_h, inp_rl_min, inp_LAI, ...
    inp_Cc, inp_rn, inp_rm, inp_psi_1, inp_rK_1, inp_Z_low, inp_Z_up, inp_theta_r, inp_rl_max];
% Surface flow parameters nodes:
sfp_nodes = {'v_sf', 'v_gwf'};
val_sfp_nodes = [inp_v_sf, inp_v_gwf];
% Surface flow parameters links:
sfp_links = {'v_sf', 'v_gwf', 'eQ_sf_outflow', 'W_R0_sn_c', 'P_R0_sn_c', 'b1_sn_c', ...
    'd1_sn_c', 'b2_sn_c', 'd2_sn_c', 'Q_sf_outlet_i', 'rkS_sf_c'};
val_sfp_links = [inp_v_sf, inp_v_gwf, inp_eQ_sf_outflow, inp_W_R0_sn_c, inp_P_R0_sn_c, ...
    inp_b1_sn_c, inp_d1_sn_c, inp_b2_sn_c, inp_d2_sn_c, inp_Q_sf_outlet_i, inp_rkS_sf_c];

delta_tt=delta_t/nr_sf;
t_k=0:delta_t:k_db*delta_t;
t_kk=0:delta_tt:k_db*delta_tt*nr_sf;
fs = 16; % font size
lw = 1.5; % line width

%-.-.-.-.-.-.-
% NODES
%-.-.-.-.-.-.-

% Loading binary files:
% 'l' : Little Endian
% 'b' : Big Endian

file_bin=[file_path 'node.bin'];
if ~isfile(file_bin)
    error('File node.bin non trovato!');
else
    fid = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'node_met.bin'];
if ~isfile(file_bin)
    error('File node_met.bin non trovato!');
else
    fid_met = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'node_par.bin'];
if ~isfile(file_bin)
    error('File node_par.bin non trovato!');
else
    fid_par = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'node_flow_par.bin'];
if ~isfile(file_bin)
    %error('File node_flow_par.bin non trovato!');
    disp('File node_flow_par.bin non trovato!');
    fid_flow_par_node=0;
else
    fid_flow_par_node = fopen(file_bin,'r','ieee-le');    
end
file_bin=[file_path 'node_runoff.bin'];
if ~isfile(file_bin)
    error('File node_runoff.bin non trovato!');
else
    fid_ro = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'node_iuh.bin'];
if ~isfile(file_bin)
    error('File node_iuh.bin non trovato!');
else
    fid_iuh = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'node_flow.bin'];
if ~isfile(file_bin)
    error('File node_flow.bin non trovato!');
else
    fid_sf = fopen(file_bin,'r','ieee-le');
end

node_el=fread(fid, [1 1], 'int64'); % first line number of elements:
node = struct();                    % allocate the whole structure of node for better performances with big data:

for cnt_el=1:node_el
    % content of node.bin:
    node(cnt_el).id_node=fread(fid, [1 1], 'int64');
    node(cnt_el).id_twpt=fread(fid, [1 1], 'int64');
    node(cnt_el).n_lkin=fread(fid, [1 1], 'int64');
    if (node(cnt_el).n_lkin > 0)
        node(cnt_el).id_lkin=fread(fid, [1 node(cnt_el).n_lkin], 'int64');
    end
    node(cnt_el).id_lkout=fread(fid, [1 1], 'int64');
    node(cnt_el).Z=fread(fid, [1 1], 'double');
    node(cnt_el).dim_dac=fread(fid, [1 1], 'int64');
    node(cnt_el).d=fread(fid, [1 node(cnt_el).dim_dac], 'int64');
    node(cnt_el).A=fread(fid, [1 node(cnt_el).dim_dac], 'int64');
end
% content of node_met.bin:
for i = 1:length(rgo)
    switch val_rgo(i)
        case {1, 2}
            for cnt_el = 1:node_el
                node(cnt_el).(rgo{i}) = fread(fid_met, [1 1], 'double');
            end
        case {3, 4}
            for cnt_el = 1:node_el
                node(cnt_el).(rgo{i}) = fread(fid_met, [1 k_db], 'double');
            end
        otherwise
            error('Caso non supportato in node_met: i valori devono essere compresi tra 1 e 4!');
    end
end
% content of node_par.bin:
for i = 1:length(rgp)
    switch val_rgp(i)
        case {1, 2}
            for cnt_el = 1:node_el
                node(cnt_el).(rgp{i}) = fread(fid_par, [1 1], 'double');
            end
        case {3, 4}
            for cnt_el = 1:node_el
                node(cnt_el).(rgp{i}) = fread(fid_par, [1 k_db], 'double');
            end
        otherwise
            error('Caso non supportato in node_par: i valori devono essere compresi tra 1 e 4!');
    end
end
% content of node_flow_par.bin:
if (fid_flow_par_node > 0)
    for i = 1:length(sfp_nodes)
        switch val_sfp_nodes(i)
            case {1, 2}
                for cnt_el = 1:node_el
                    node(cnt_el).(sfp_nodes{i})=fread(fid_flow_par_node, [1 1], 'double');
                end
            case {3, 4}
                for cnt_el = 1:node_el
                    node(cnt_el).(sfp_nodes{i})=fread(fid_flow_par_node, [1 k_db], 'double');
                end
            otherwise
                error('Caso non supportato in node_flow_par: i valori devono essere compresi tra 1 e 4!');
        end
    end
end
% content of node_runoff.bin:
for cnt_el=1:node_el
    node(cnt_el).Storage = fread(fid_ro, [1 k_db+1], 'double');
    node(cnt_el).theta_up = fread(fid_ro, [1 k_db+1], 'double');
    node(cnt_el).theta_low = fread(fid_ro, [1 k_db+1], 'double');
    node(cnt_el).e_ip = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).e_r = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).e_i = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).p_n = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).f_e = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).f_i = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).dfd = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).evaporazione = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).wd = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).surface_water = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).subsurface_water = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).delta = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).gamma = fread(fid_ro, [1 k_db], 'double');
    node(cnt_el).r_a = fread(fid_ro, [1 k_db], 'double');
end
% content of node_iuh.bin
for cnt_el=1:node_el
    node(cnt_el).A_H_sf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    node(cnt_el).IUH_sf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)], 'double');
    node(cnt_el).A_H_gwf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    node(cnt_el).IUH_gwf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)], 'double');
end
% content of node_sf.bin:
for cnt_el=1:node_el
    node(cnt_el).Q_hm_sf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    node(cnt_el).Q_hm_gwf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');      
    node(cnt_el).Q_sf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');  
end

% IUH mass balance
for cnt_el=1:node_el
    sum_in = sum(node(cnt_el).surface_water)*max(node(cnt_el).A)*delta_x*delta_y*delta_t;
    sum_out = sum(node(cnt_el).Q_hm_sf)*delta_tt;
    node(cnt_el).IUH_sf_balance = sum_in-sum_out;
    if (node(cnt_el).IUH_sf_balance == 0)
        node(cnt_el).IUH_sf_err = 0;
    else
        node(cnt_el).IUH_sf_err = abs(sum_in-sum_out)*100/sum_in;
    end
    sum_in = sum(node(cnt_el).subsurface_water)*max(node(cnt_el).A)*delta_x*delta_y*delta_t;
    sum_out = sum(node(cnt_el).Q_hm_gwf)*delta_tt;
    node(cnt_el).IUH_gwf_balance = sum_in-sum_out;
    if (node(cnt_el).IUH_gwf_balance == 0)
        node(cnt_el).IUH_gwf_err = 0;
    else
        node(cnt_el).IUH_gwf_err = abs(sum_in-sum_out)*100/sum_in;
    end
end
fclose('all');

%-.-.-.-.-.-.-
% LINKS
%-.-.-.-.-.-.-

% Loading binary files
% 'l' : Little Endian
% 'b' : Big Endian

file_bin=[file_path 'link.bin'];
if ~isfile(file_bin)
    error('File link.bin non trovato!');
else
    fid = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_met.bin'];
if ~isfile(file_bin)
    error('File link_met.bin non trovato!');
else
    fid_met = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_par.bin'];
if ~isfile(file_bin)
    error('File link_par.bin non trovato!');
else
    fid_par = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_flow_par.bin'];
if ~isfile(file_bin)
    % error('File link_flow_par.bin non trovato!');
    disp('File link_flow_par.bin non trovato!');
    fid_flow_par_link = 0;
else
    fid_flow_par_link = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_runoff.bin'];
if ~isfile(file_bin)
    error('File link_runoff.bin non trovato!');
else
    fid_ro = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_iuh.bin'];
if ~isfile(file_bin)
    error('File link_iuh.bin non trovato!');
else
    fid_iuh = fopen(file_bin,'r','ieee-le');
end
file_bin=[file_path 'link_flow.bin'];
if ~isfile(file_bin)
    error('File link_flow.bin non trovato!');
else
    fid_sf = fopen(file_bin,'r','ieee-le');
end

link_el=fread(fid, [1 1], 'int64');     % first line number of elements
link = struct();                        % allocate the whole structure of node for better performances with big data:

for cnt_el=1:link_el
    link(cnt_el).id_link=fread(fid, [1 1], 'int64');
    link(cnt_el).n_pt=fread(fid, [1 1], 'int64');
    link(cnt_el).id_pt=fread(fid, [1 link(cnt_el).n_pt], 'int64');
    link(cnt_el).id_start=fread(fid, [1 1], 'int64');
    link(cnt_el).id_end=fread(fid, [1 1], 'int64');
    link(cnt_el).length=fread(fid, [1 1], 'double');
    link(cnt_el).slope=fread(fid, [1 1], 'double');
    link(cnt_el).dim_dac=fread(fid, [1 1], 'int64');
    link(cnt_el).d=fread(fid, [1 link(cnt_el).dim_dac], 'int64');
    link(cnt_el).A=fread(fid, [1 link(cnt_el).dim_dac], 'int64');  
end
% content of link_met.bin:
for i = 1:length(rgo)
    switch val_rgo(i)
        case {1, 2}
            for cnt_el = 1:link_el
                link(cnt_el).(rgo{i}) = fread(fid_met, [1 1], 'double');
            end
        case {3, 4}
            for cnt_el = 1:link_el
                link(cnt_el).(rgo{i}) = fread(fid_met, [1 k_db], 'double');
            end
        otherwise
            error('Caso non supportato in link_met: i valori devono essere compresi tra 1 e 4!');
    end
end
% content of link_par.bin:
for i = 1:length(rgp)
    switch val_rgp(i)
        case {1, 2}
            for cnt_el = 1:link_el
                link(cnt_el).(rgp{i}) = fread(fid_par, [1 1], 'double');
            end
        case {3, 4}
            for cnt_el = 1:node_el
                link(cnt_el).(rgp{i}) = fread(fid_par, [1 k_db], 'double');
            end
        otherwise
            error('Caso non supportato in link_par: i valori devono essere compresi tra 1 e 4!');
    end
end
% content of link_flow_par.bin:
if (fid_flow_par_link > 0)
    for i = 1:length(sfp_links)
        switch val_sfp_links(i)
            case {1, 2}
                for cnt_el = 1:link_el
                    link(cnt_el).(sfp_links{i})=fread(fid_flow_par_link, [1 1], 'double');
                end
            case {3, 4}
                for cnt_el = 1:link_el
                    link(cnt_el).(sfp_links{i})=fread(fid_flow_par_node, [1 k_db], 'double');
                end
            otherwise
                error('Caso non supportato in link_flow_par: i valori devono essere compresi tra 1 e 4!');
        end
    end
end
% content of link_runoff.bin:
for cnt_el=1:link_el
    link(cnt_el).Storage = fread(fid_ro, [1 k_db+1], 'double');
    link(cnt_el).theta_up = fread(fid_ro, [1 k_db+1], 'double');
    link(cnt_el).theta_low = fread(fid_ro, [1 k_db+1], 'double');
    link(cnt_el).e_ip = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).e_r = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).e_i = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).p_n = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).f_e = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).f_i = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).dfd = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).evaporazione = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).wd = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).surface_water = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).subsurface_water = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).delta = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).gamma = fread(fid_ro, [1 k_db], 'double');
    link(cnt_el).r_a = fread(fid_ro, [1 k_db], 'double');
end
% content of link_iuh.bin
for cnt_el=1:link_el
    link(cnt_el).A_H_sf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    link(cnt_el).IUH_sf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)], 'double');
    link(cnt_el).A_H_gwf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    link(cnt_el).IUH_gwf = fread(fid_iuh, [1 ((k_fsim-(k_isim-1))*nr_sf)], 'double');
end
% content of link_sf.bin:
for cnt_el=1:link_el
    link(cnt_el).Q_hm_sf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    link(cnt_el).Q_hm_gwf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double');
    link(cnt_el).Q_out_sf = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)+1], 'double'); 
    link(cnt_el).qq_overland = fread(fid_sf, [1 ((k_fsim-(k_isim-1))*nr_sf)], 'double'); 
end

% IUH mass balance
for cnt_el=1:link_el
    sum_in = sum(link(cnt_el).surface_water)*max(link(cnt_el).A)*delta_x*delta_y*delta_t;
    sum_out = sum(link(cnt_el).Q_hm_sf)*delta_tt;
    link(cnt_el).IUH_sf_balance = sum_in-sum_out;
    if (link(cnt_el).IUH_sf_balance == 0)
        link(cnt_el).IUH_sf_err = 0;
    else
        link(cnt_el).IUH_sf_err = abs(sum_in-sum_out)*100/sum_in;
    end 
    sum_in = sum(link(cnt_el).subsurface_water)*max(link(cnt_el).A)*delta_x*delta_y*delta_t;
    sum_out = sum(link(cnt_el).Q_hm_gwf)*delta_tt;
    link(cnt_el).IUH_gwf_balance = sum_in-sum_out;
    if (link(cnt_el).IUH_gwf_balance == 0)
        link(cnt_el).IUH_gwf_err = 0;
    else
        link(cnt_el).IUH_gwf_err = abs(sum_in-sum_out)*100/sum_in;
    end
    % link mass balance    
    pos_lk = link(cnt_el).id_start;
    for cnt_pos=1:node_el
        if node(cnt_pos).id_node == pos_lk
           pos_nd = cnt_pos;
           break
        end
    end
    % Q_in = node(link(cnt_el).id_start).Q_sf;
    Q_in = node(pos_nd).Q_sf;

    size_overland=k_db*nr_sf;
    Q_overland(1:size_overland)=0;
    Q_overland(1)=Q_overland(1)/2;
    Q_overland(2:size_overland) = (link(cnt_el).qq_overland(2:size_overland)+link(cnt_el).qq_overland(1:size_overland-1))/2*link(cnt_el).length;
    Q_out = [link(cnt_el).Q_out_sf];
    sum_Q_in = sum((Q_in(2:length(Q_in))+Q_in(1:length(Q_in)-1))*delta_tt/2);
    sum_Q_overland = sum((Q_overland(2:length(Q_overland))+Q_overland(1:length(Q_overland)-1))*delta_tt/2);
    sum_Q_out = sum((Q_out(2:length(Q_out))+Q_out(1:length(Q_out)-1))*delta_tt/2);
    bilancio=sum_Q_in+sum_Q_overland-sum_Q_out; 
    link(cnt_el).link_balance_err = abs(100*bilancio/(sum_Q_in+sum_Q_overland));
end

fclose('all');

%-.-.-.-.-.-.-
% PLOT
%-.-.-.-.-.-.-

h_sim = (k_db-1)/(3600/delta_t);
n_int = 8; % numero di intervalli su asse x
step = (h_sim/n_int)*3600; % ogni 6 ore
tb = [k_isim:k_fsim-1]; % time interval midpoints, s
vxt = 0:step:max(t_k); 
vxtt = 0:step:max(t_kk);
vxtb = 0:step/delta_t:k_fsim;

% Chiedi all'utente se vuole plottare:
disp(' ');
disp('Select your choice:');
disp('1. plotting figures');
disp('2. making video');
disp('3. displaying the data');
num1 = input('Insert the number: ');
if num1 == 1
    while true
        disp(' ');
        disp('Select the Geomorphic Unit type to plot:');
        disp('1. Node');
        disp('2. Link');
        num2 = input('Insert the number (type 0 to close the program): '); 
        disp(' ');
        exit_flag = false;
        % Gestisci la scelta dell'utente:
        if num2 == 0
            disp('Program finished!');
            disp(' ');
            break; 
        elseif num2 == 1
            % Richiedi ID del nodo da plottare
            while true
                node_id_pos = input('Select the node ID (type 0 to switch GMU): ');
                % chiude le figure
                figs = findall(0, 'Type', 'figure');
                if ~isempty(figs)
                    close(figs);
                end
                % Se l'utente inserisce 0, esce dal loop
                if node_id_pos == 0
                    break;
                % elseif (node_id_pos <= node_el)
                elseif (node_id_pos > 0)
                    % Ho dovuto modificare node_id in node_id_pos e
                    % aggiornare il node_id per una questione di indici
                    % quando inseriamo le rs!
                    for cnt_pos_nd=1:node_el
                        if node(cnt_pos_nd).id_node == node_id_pos
                            node_id = cnt_pos_nd;
                            break
                        end
                    end
%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
% Figura 1
%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
                    fh_1 = figure('Name', 'Meteo');
                    fc = [0.8 0.8 0.8]; % face color
                    ec = [0.6 0.6 0.6]; % edge color

                    subplot(3,2,1)
                    p = [node(node_id).p(1:k_db-1)]*3600*1000; % conversione da m/s a mm/h
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,p,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[0 25],'YTick',[0  5 10 15 20 25],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('p (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)

                    subplot(3,2,2)
                    p_a = [node(node_id).p_a(1:k_db-1)]/100;
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,p_a,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[960 1040],'YTick',[960 980 1000 1020 1040],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('p_a (hPa)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)

                    subplot(3,2,3)
                    T_z1 = [node(node_id).T_z1(1:k_db-1)]-273.14; % conversione da K a °C
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,T_z1,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[0 40],'YTick',[0 10 20 30 40],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('T (^oC)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,4)
                    u_z2 = [node(node_id).u_z2(1:k_db-1)]; 
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,u_z2,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[0 30],'YTick',[0 5 10 15 20 25 30],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('WS (m s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,5)
                    rh_z2 = [node(node_id).rh_z2(1:k_db-1)]*100; 
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,rh_z2,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[0 100],'YTick',[0 20 40 60 80 100],'FontSize',fs)
                    xlabel('t (day)','FontSize',fs)
                    ylabel('RH (%)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,6)
                    Qn = [node(node_id).Qn(1:k_db-1)]; % conversione da m/s a mm/h
                    labelx = min(vxtb):6:max(vxtb);
                    bar(tb,Qn,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxtb,'XTickLabel',string(labelx),'FontSize',fs)
                    set(gca,'YLim',[0 1000],'YTick',[0 200 400 600 800 1000],'FontSize',fs)
                    xlabel('t (h)','FontSize',fs)
                    ylabel('R_n (W m^{-2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    f1 = sprintf('node%d_meteo.pdf', node_id);
                    print (fh_1, fullfile(file_path, 'fig/node', f1), '-vector', '-dpdf', '-r2400')
%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
% Figura 2
%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
                    fh_2 = figure('Name', 'Evaporation');
                    fc = [0 1.0 0]; % face color
                    ec = [0 0.8 0]; % edge color
            
                    subplot(3,2,1)
                    e_ip = [node(node_id).e_ip(1:k_db-1)]*1000*3600;
                    bar(tb,e_ip,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 10],'YTick',[0 2 4 6 8 10])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E_p (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,2)
                    f_e = [node(node_id).f_e(1:k_db-1)]*1000*3600;
                    bar(tb,f_e,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 1],'YTick',[0 0.2 0.4 0.6 0.8 1])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('f_e (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,3)
                    e_i = [node(node_id).e_i(1:k_db-1)]*1000*3600;
                    bar(tb,e_i,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 10],'YTick',[0 2 4 6 8 10])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E_{wc} (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,4)
                    f_i = [node(node_id).f_i(1:k_db-1)]*1000*3600;
                    bar(tb,f_i,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 100],'YTick',[0 25 50 75 100])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('f_i (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,5)
                    p_n = [node(node_id).p_n(1:k_db-1)]*1000*3600;
                    bar(tb,p_n,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 125],'YTick',[0 25 50 75 100 125])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('p_n (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw) 
            
                    subplot(3,2,6)
                    evaporazione = [node(node_id).evaporazione(1:k_db-1)]*1000*3600;
                    bar(tb,evaporazione,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 15],'YTick',[0 5 10 15])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    f2 = sprintf('node%d_e.pdf', node_id);
                    print (fh_2, fullfile(file_path, 'fig/node', f2), '-vector', '-dpdf', '-r2400')

% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 3
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_3 = figure('Name', 'IUH');
            
                    subplot(5,1,1)
                    d = [0, node(node_id).d];
                    A = [0, node(node_id).A]*delta_x*delta_y;
                    plot(d, A,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(d)],'XTick', linspace(0,max(d),5),'FontSize',fs)
                    set(gca,'YLim',[0 max(A)],'YTick', linspace(0,max(A),4))
                    xlabel('distance, d (m)','FontSize',fs)
                    ylabel('A (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ax = gca;
                    ytickformat('%d'); % Mostra i numeri interi sull'asse Y
                    xtickformat('%d'); % Mostra i numeri interi sull'asse X
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
                    
                    subplot(5,1,2)
                    A_H_sf = node(node_id).A_H_sf;
                    plot(t_kk, A_H_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(A_H_sf)],'YTick',linspace(0,max(A_H_sf),4))
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('A_H_sf (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ytickformat('%.f') % Per asse Y
                    xtickformat('%.f') % Per asse X
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;

                    subplot(5,1,3)
                    A_H_gwf = node(node_id).A_H_gwf;
                    plot(t_kk, A_H_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(A_H_gwf)],'YTick',linspace(0,max(A_H_gwf),4))
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('A_H_gwf (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ytickformat('%.f') % Per asse Y
                    xtickformat('%.f') % Per asse X
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
            
                    subplot(5,1,4)
                    IUH_sf = node(node_id).IUH_sf; % se fai sum(node(1).IUH)*300 dev uscire 1
                    plot(t_kk(2:length(t_kk)), IUH_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(IUH_sf)],'YTick',linspace(0,max(IUH_sf),4))
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('IUH_sf','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)  
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;

                    subplot(5,1,5)
                    IUH_gwf = node(node_id).IUH_gwf; % se fai sum(node(1).IUH)*300 dev uscire 1
                    plot(t_kk(2:length(t_kk)), IUH_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(IUH_gwf)],'YTick',linspace(0,max(IUH_gwf),4))
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('IUH_gwf','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)  
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
            
                    f3 = sprintf('node%d_IUH.pdf', node_id);
                    print (fh_3, fullfile(file_path, 'fig/node', f3), '-vector', '-dpdf', '-r2400')
 
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 4
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_4 = figure('Name', 'Flows');
            
                    subplot(3,2,1)
                    sw = node(node_id).surface_water*max(node(node_id).A)*delta_x*delta_y;
                    plot(t_k(2:length(t_k)),sw,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_k)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 30],'YTick',[0 10 20 30])
                    set(gca,'YLim',[0 max(sw)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('S_w (m^{3} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,2)
                    ssw = node(node_id).subsurface_water*max(node(node_id).A)*delta_x*delta_y;
                    plot(t_k(2:length(t_k)),ssw,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_k)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(ssw)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('SS_w (m^{3} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,3)                    
                    Q_hm_sf = node(node_id).Q_hm_sf;
                    % plot(t_kk(2:length(t_kk)),Q_hm_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    plot(t_kk,Q_hm_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    set(gca,'YLim',[0 max(Q_hm_sf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('Q_{hm_{sf}} (m^{3} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)

                    subplot(3,2,4)                    
                    Q_hm_gwf = node(node_id).Q_hm_gwf;
                    % plot(t_kk(2:length(t_kk)),Q_hm_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    plot(t_kk,Q_hm_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(Q_hm_gwf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('Q_{hm_{gwf}} (m^{3} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)

                    subplot(3,2,5)                    
                    Q_sf = node(node_id).Q_sf;
                    plot(t_kk,Q_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxtt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(Q_sf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('Q_{sf} (m^{3} s^{-1})','FontSize',fs)
                    % testo1 = ['Volume di piena =', num2str(sum(node(node_id).Q_sf)*delta_tt)];
                    
                    idra_out = node(node_id).Q_sf;
                    testo1 = ['Volume di piena =', num2str(sum((idra_out(2:length(idra_out))+idra_out(1:length(idra_out)-1))*delta_tt/2))];

                    legend(testo1, 'Box', 'on')
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    % subplot(3,2,4)
                    % t_Qsf = [0:k_fsim*nr_sf];
                    % Q_gwf = [node(node_id).Q_gwf(1:length(t_Qsf))];
                    % plot(t_Qsf,Q_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    % set(gca,'XLim',[0 k_fsim*nr_sf],'XTick',[0:nr_sf*72:k_fsim*nr_sf],'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(Q_gwf)])
                    % xlabel('time, t (h)','FontSize',fs)
                    % ylabel('Q_{gwf} (m^{3} s^{-1})','FontSize',fs)
                    % set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    f4 = sprintf('node%d_Q.pdf', node_id);
                    print (fh_4, fullfile(file_path, 'fig/node', f4), '-vector', '-dpdf', '-r2400')
   
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 5
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_5 = figure('Name', 'Water fluxes 1');

                    bar(tb,p,1.0,'FaceColor',[0.85 0.85 0.85]); hold on          
                    bar(tb,p_n,1.0,'FaceColor',[0.6 0.6 0.6]); hold on  
                    bar(tb,f_i,1.0,'FaceColor',[0.35 0.35 0.35]); hold on  
                    yyaxis left
                    set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    set(gca, 'YLim', [0 125], 'YTick', [0 25 50 75 100 125], 'FontSize', fs,'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    ylabel('water fluxes (mm h^{-1})', 'FontSize', fs)
                    yyaxis right
                    theta_up = [node(node_id).theta_up(k_isim:k_fsim-1)];
                    theta_low = [node(node_id).theta_low(k_isim:k_fsim-1)];
                    plot(tb,theta_up,'-.','LineWidth',1.25*lw, 'Color', 'r'); hold on
                    plot(tb,theta_low,'--','LineWidth',1.25*lw, 'Color', 'b'); hold on
                    set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    set(gca, 'YLim', [0 1], 'YTick', [0 0.2 0.4 0.6 0.8 1], 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    ylabel('soil water content (-)', 'FontSize', fs)
                    % Impostazioni generali dell'asse X
                    set(gca, 'XLim', [0 max(tb)], 'XTick', vxt, 'XTickLabel', [0 6 12 18 24 30 36 42 48], 'FontSize', fs, 'LineWidth', lw)
                    xlabel('time, t (h)', 'FontSize', fs)
                    legend('gross precipitation, p', 'net precipitation, p_n', 'infiltration, f_i', 'soil water content, \theta_{up}', 'soil water content, \theta_{low}','Location', 'northwest', 'Box', 'on')

                    f5 = sprintf('node%d_p_full.pdf', node_id);
                    print (fh_5, fullfile(file_path, 'fig/node', f5), '-vector', '-dpdf', '-r2400')

% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 6
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_6 = figure('Name', 'Water fluxes 2');

                    bar(tb,e_ip,1.0,'FaceColor',[0.565, 0.933, 0.565]); hold on          
                    bar(tb,evaporazione,1.0,'FaceColor',[0, 0.392, 0]); hold on   
                    yyaxis left
                    set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    set(gca, 'YLim', [0 10], 'YTick', [0 2 4 6 8 10], 'FontSize', fs,'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    ylabel('water fluxes (mm h^{-1})', 'FontSize', fs)
                    yyaxis right
                    theta_up = [node(node_id).theta_up(k_isim:k_fsim-1)];
                    theta_low = [node(node_id).theta_low(k_isim:k_fsim-1)];
                    plot(tb,theta_up,'-.','LineWidth',1.25*lw, 'Color', 'r'); hold on
                    plot(tb,theta_low,'--','LineWidth',1.25*lw, 'Color', 'b'); hold on
                    set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    set(gca, 'YLim', [0 1], 'YTick', [0 0.2 0.4 0.6 0.8 1], 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    ylabel('soil water content (-)', 'FontSize', fs)
                    % Impostazioni generali dell'asse X
                    set(gca, 'XLim', [0 max(tb)], 'XTick', vxt, 'XTickLabel', [0 6 12 18 24 30 36 42 48], 'FontSize', fs, 'LineWidth', lw)
                    xlabel('time, t (h)', 'FontSize', fs)
                    legend('potential evaporation, e_p', 'actual evaporation, e', 'soil water content, \theta_{up}', 'soil water content, \theta_{low}','Location', 'northwest', 'Box', 'on')

                    f6 = sprintf('node%d_e_full.pdf', node_id);
                    print (fh_6, fullfile(file_path, 'fig/node', f6), '-vector', '-dpdf', '-r2400')

                else
                    disp('The node ID must not exceed the number of nodes!')
                end
                disp(' ')
                disp('---> Selected node figures saved in the folder!')
                disp(' ')
            end
            % Ricerca del massimo globale
            max_p = -Inf;  % Imposta a un valore molto basso inizialmente
            max_node_index = -1;  % Indice del nodo corrispondente al massimo
            max_ep = -Inf;  % Imposta a un valore molto basso inizialmente
            max_node_index_ep = -1;  % Indice del nodo corrispondente al massimo
            for i = 1:numel(node)
                % Trova il massimo valore di p per il link i
                current_max_p = max((node(i).p)*3600*1000);
                node(i).evaporazione(isnan(node(i).evaporazione)) = 0;
                current_max_ep = max(sum(node(i).evaporazione));
                % Se il massimo attuale è maggiore del massimo globale
                if current_max_p > max_p
                    max_p = current_max_p;  % Aggiorna il massimo globale
                    max_node_index = i;  % Aggiorna l'indice del nodo
                end
                if current_max_ep > max_ep
                    max_ep = current_max_ep;  % Aggiorna il massimo globale
                    max_node_index_ep = i;  % Aggiorna l'indice del nodo
                end
            end
            % Ora max_p contiene il valore massimo di p
            % max_node_index contiene l'indice del link corrispondente al massimo valore
            % max_node = link(max_node_index);  % Ottieni l'elemento link corrispondente
            % disp(' ')
            % disp(['The maximum rainfall value is ', num2str(max_p), ' mm/h from node ', num2str(max_node_index)]);
            % disp(['The maximum evaporation value is ', num2str(max_ep*1000*300), ' mm/giorno from node ', num2str(max_node_index_ep)]);
            % disp(' ')
        elseif num2 == 2
            % Richiedi ID del nodo da plottare
            % while ~exit_flag
            while true
                link_id_pos = input('Select the link ID (type 0 to switch GMU): ');
                % chiude le figure
                figs = findall(0, 'Type', 'figure');
                if ~isempty(figs)
                    close(figs);
                end
                % Se l'utente inserisce 0, esce dal loop
                if link_id_pos == 0
                    break;
                % elseif (link_id_pos <= link_el) ! capire bene
                elseif (link_id_pos > 0)
                    % Ho dovuto modificare node_id in node_id_pos e
                    % aggiornare il node_id per una questione di indici
                    % quando inseriamo le rs!
                    for cnt_pos_lk=1:link_el
                        if link(cnt_pos_lk).id_link == link_id_pos
                            link_id = cnt_pos_lk
                            break
                        end
                    end
                    % Figura 1
                    fh_11 = figure('Name', 'Meteo');
                    fc = [0.8 0.8 0.8]; % face color
                    ec = [0.6 0.6 0.6]; % edge color

                    subplot(3,2,1)
                    p = [link(link_id).p(1:k_db-1)]*3600*1000; % conversione da m/s a mm/h
                    bar(tb,p,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 125],'YTick',[0 25 50 75 100 125],'FontSize',fs)
                    set(gca,'YLim',[0 25],'YTick',[0  5 10 15 20 25],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('p (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,2)
                    p_a = [link(link_id).p_a(1:k_db-1)]/100;
                    bar(tb,p_a,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    %set(gca,'YLim',[960 1000],'YTick',[960 970 980 990 1000],'FontSize',fs)
                    set(gca,'YLim',[960 1040],'YTick',[960 980 1000 1020 1040],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('p_a (hPa)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,3)
                    T_z1 = [link(link_id).T_z1(1:k_db-1)]-273.14; % conversione da K a °C
                    bar(tb,T_z1,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 40],'YTick',[0 10 20 30 40],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('T (^oC)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,4)
                    u_z2 = [link(link_id).u_z2(1:k_db-1)]; 
                    bar(tb,u_z2,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 30],'YTick',[0 5 10 15 20 25 30],'FontSize',fs)
                    % xlabel('t (day)','FontSize',fs)
                    ylabel('WS (m s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,5)
                    rh_z2 = [link(link_id).rh_z2(1:k_db-1)]*100; 
                    bar(tb,rh_z2,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 100],'YTick',[0 20 40 60 80 100],'FontSize',fs)
                    xlabel('t (day)','FontSize',fs)
                    ylabel('RH (%)','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,6)
                    Qn = [link(link_id).Qn(1:k_db-1)]; % conversione da m/s a mm/h
                    bar(tb,Qn,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 1000],'YTick',[0 200 400 600 800 1000],'FontSize',fs)
                    xlabel('t (h)','FontSize',fs)
                    ylabel('R_n (W m^{-2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
%                    ff1 = sprintf('link%d_meteo.pdf', link_id);
%                    print (fh_11, fullfile(file_path, 'fig/link', ff1), '-vector', '-dpdf', '-r2400')

                    % Figura 2
                    fh_22 = figure('Name', 'Evaporation');
                    fc = [0 1.0 0]; % face color
                    ec = [0 0.8 0]; % edge color
            
                    subplot(3,2,1)
                    e_ip = [link(link_id).e_ip(1:k_db-1)]*1000*3600;
                    bar(tb,e_ip,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 10],'YTick',[0 2 4 6 8 10])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E_p (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,2)
                    f_e = [link(link_id).f_e(1:k_db-1)]*1000*3600;
                    bar(tb,f_e,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 1],'YTick',[0 0.2 0.4 0.6 0.8 1])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('f_e (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,3)
                    e_i = [link(link_id).e_i(1:k_db-1)]*1000*3600;
                    bar(tb,e_i,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 10],'YTick',[0 2 4 6 8 10])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E_{wc} (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    subplot(3,2,4)
                    f_i = [link(link_id).f_i(1:k_db-1)]*1000*3600;
                    bar(tb,f_i,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 100],'YTick',[0 25 50 75 100])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('f_i (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,5)
                    p_n = [link(link_id).p_n(1:k_db-1)]*1000*3600;
                    bar(tb,p_n,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 125],'YTick',[0 25 50 75 100 125])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('p_n (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw) 
            
                    subplot(3,2,6)
                    evaporazione = [link(link_id).evaporazione(1:k_db-1)]*1000*3600;
                    bar(tb,evaporazione,1.0,'FaceColor',fc,'EdgeColor',ec,'LineWidth',lw);
                    set(gca,'XLim',[0 max(tb)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 15],'YTick',[0 5 10 15])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('E (mm h^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    
%                    ff2 = sprintf('link%d_e.pdf', link_id);
%                    print (fh_22, fullfile(file_path, 'fig/link', ff2), '-vector', '-dpdf', '-r2400')
            
                    % Figura 3
                    fh_33 = figure('Name', 'IUH');

                    subplot(5,1,1)
                    d = [0, link(link_id).d];
                    A = [0, link(link_id).A]*delta_x*delta_y;
                    plot(d, A,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(d)],'XTick',[0 max(d)],'FontSize',fs)
                    set(gca,'YLim',[0 max(A)],'YTick',[0 max(A)])
                    xlabel('distance, d (m)','FontSize',fs)
                    ylabel('A (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
                    
                    subplot(5,1,2)
                    A_H_sf = link(link_id).A_H_sf;
                    plot(t_kk, A_H_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(A_H_sf)],'YTick',[0 max(A_H_sf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('A_H_sf (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;

                    subplot(5,1,3)
                    A_H_gwf = link(link_id).A_H_gwf;
                    plot(t_kk, A_H_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(A_H_gwf)],'YTick',[0 max(A_H_gwf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('A_H_gwf (m^{2})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
            
                    subplot(5,1,4)
                    IUH_sf = link(link_id).IUH_sf; % se fai sum(link(1).IUH)*300 dev uscire 1
                    plot(t_kk(2:length(t_kk)), IUH_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(IUH_sf)],'YTick',[0 max(IUH_sf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('IUH_sf','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)  
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;

                    subplot(5,1,5)
                    IUH_gwf = link(link_id).IUH_gwf; % se fai sum(link(1).IUH)*300 dev uscire 1
                    plot(t_kk(2:length(t_kk)), IUH_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 max(t_kk)],'XTick',vxt,'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    set(gca,'YLim',[0 max(IUH_gwf)],'YTick',[0 max(IUH_gwf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('IUH_gwf','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)  
                    ax = gca;
                    ax.YAxis.Exponent = 0;  
                    ax.XAxis.Exponent = 0;
            
%                    ff3 = sprintf('link%d_IUH.pdf', link_id);
%                    print (fh_33, fullfile(file_path, 'fig/link', ff3), '-vector', '-dpdf', '-r2400')


% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 4
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_44 = figure('Name', 'Flows');
                    t_Qsf = [1:k_fsim*nr_sf];

                    subplot(3,2,1)
                    Q_out_sf = [link(link_id).Q_out_sf(1:length(t_Qsf))];
                    plot(t_Qsf,Q_out_sf,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 k_fsim*nr_sf],'XTick',[0:nr_sf*72:k_fsim*nr_sf],'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 30],'YTick',[0 10 20 30])
                    set(gca,'YLim',[0 max(Q_out_sf)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('Q_{out_{sf}} (m^{3} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    % subplot(3,2,2)
                    % Q_out_gwf = [link(link_id).Q_out_gwf(1:length(t_Qsf))];
                    % plot(t_Qsf,Q_out_gwf,'-','LineWidth',1.25*lw,'Color',ec);
                    % set(gca,'XLim',[0 k_fsim*nr_sf],'XTick',[0:nr_sf*72:k_fsim*nr_sf],'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(Q_out_gwf)])
                    % xlabel('time, t (h)','FontSize',fs)
                    % ylabel('Q_{out_{gwf}} (m^{3} s^{-1})','FontSize',fs)
                    % set(gca,'FontSize',fs,'LineWidth',lw)
                    
                    subplot(3,2,3)
                    qq_overland = [link(link_id).qq_overland(1:length(t_Qsf))];
                    plot(t_Qsf,qq_overland,'-','LineWidth',1.25*lw,'Color',ec);
                    set(gca,'XLim',[0 k_fsim*nr_sf],'XTick',[0:nr_sf*72:k_fsim*nr_sf],'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    set(gca,'YLim',[0 max(qq_overland)])
                    xlabel('time, t (h)','FontSize',fs)
                    ylabel('qq_{overland} (m^{2} s^{-1})','FontSize',fs)
                    set(gca,'FontSize',fs,'LineWidth',lw)
            
                    % subplot(3,2,4)
                    % qq_subland = [link(link_id).qq_subland(1:length(t_Qsf))];
                    % plot(t_Qsf,qq_subland,'-','LineWidth',1.25*lw,'Color',ec);
                    % set(gca,'XLim',[0 k_fsim*nr_sf],'XTick',[0:nr_sf*72:k_fsim*nr_sf],'XTickLabel',[0 6 12 18 24 30 36 42 48],'FontSize',fs)
                    % % set(gca,'YLim',[0 1],'YTick',[0 0.25 0.5 0.75 1])
                    % set(gca,'YLim',[0 max(qq_subland)])
                    % xlabel('time, t (h)','FontSize',fs)
                    % ylabel('qq_{subland} (m^{3} s^{-1})','FontSize',fs)
                    % set(gca,'FontSize',fs,'LineWidth',lw)
                    
%                    ff4 = sprintf('link%d_Q.pdf', link_id);
%                    print (fh_44, fullfile(file_path, 'fig/link', ff4), '-vector', '-dpdf', '-r2400')

                    % Figura 5
                    % % % fh_55 = figure('Name', 'Water fluxes 1');
                    % % % 
                    % % % startDate = datetime(2024,10,18,0,0,0);
                    % % % dt_minutes = 5;
                    % % % n_steps = numel(tb); 
                    % % % timeDates = startDate + minutes(dt_minutes)*(0:n_steps);  % Crea le date corrispondenti a ogni passo temporale
                    % % % timeDates(end+1) = timeDates(end) + minutes(dt_minutes);
                    % % % % Definisci i tick ogni 6 ore
                    % % % xticksVals = 0:6:72;  % ore
                    % % % xticksIdx = xticksVals * 60/dt_minutes + 1;  % converte ore in indici (ogni ora = 60/dt minuti)
                    % % % % Rimuovi eventuali indici fuori dal range di tb
                    % % % xticksIdx(xticksIdx > length(timeDates)) = [];  
                    % % % % Crea le etichette corrispondenti
                    % % % xticksDates = startDate + hours(xticksVals);
                    % % % 
                    % % % bar(tb,p,1.0,'FaceColor',[0.85 0.85 0.85]); hold on          
                    % % % bar(tb,p_n,1.0,'FaceColor',[0.6 0.6 0.6]); hold on  
                    % % % bar(tb,f_i,1.0,'FaceColor',[0.35 0.35 0.35]); hold on  
                    % % % yyaxis left
                    % % % set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    % % % set(gca, 'YLim', [0 40], 'YTick', [0 10 20 30 40], 'FontSize', fs,'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    % % % ylabel('water fluxes (mm h^{-1})', 'FontSize', fs)
                    % % % yyaxis right
                    % % % theta_up = [link(link_id).theta_up(k_isim:k_fsim-1)];
                    % % % theta_low = [link(link_id).theta_low(k_isim:k_fsim-1)];
                    % % % plot(tb,theta_up,'-','LineWidth',1.25*lw, 'Color', 'r'); hold on
                    % % % plot(tb,theta_low,'-','LineWidth',1.25*lw, 'Color', 'b'); hold on
                    % % % set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    % % % set(gca, 'YLim', [0 1], 'YTick', [0 0.2 0.4 0.6 0.8 1], 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    % % % ylabel('volumetric soil water content (-)', 'FontSize', fs)
                    % % % % Impostazioni generali dell'asse X
                    % % % % set(gca, 'XLim', [0 max(tb)], 'XTick', vxt, 'XTickLabel', [0 6 12 18 24 30 36 42 48], 'FontSize', fs, 'LineWidth', lw)
                    % % % 
                    % % % set(gca, 'XLim', [0 max(tb+1)], 'XTick', 0:12*6:864, 'XTickLabel', [0 6 12 18 24 30 36 42 48 54 60 66 72], 'FontSize', fs, 'LineWidth', lw)
                    % % % xlabel('time, t (h)', 'FontSize', fs)
                    % % % % Imposta asse X
                    % % % % set(gca, 'XLim', [tb(1) tb(end)+1], ...
                    % % % %          'XTick', linspace(tb(1), tb(end)+1, numel(xticksDates)), ...
                    % % % %          'XTickLabel', datestr(xticksDates, 'dd-mmm-yyyy HH:MM'), ...
                    % % % %          'FontSize', fs, 'LineWidth', lw);
                    % % % % xlabel('time, t (h)', 'FontSize', fs)
                    % % % % xtickangle(90)
                    % % % 
                    % % % legend('gross precipitation, p', 'net precipitation, p_n', 'infiltration, f_i', 'soil water content, \theta_{up}', 'soil water content, \theta_{low}','Location', 'northeast', 'Box', 'off')
                    % % % 
                    % % % ff5 = sprintf('link%d_p_full.pdf', link(link_id).id_link);
                    % % % print (fh_55, fullfile(file_path, 'fig/link', ff5), '-vector', '-bestfit', '-dpdf', '-r2400')
                    % % % 
                    % % % % Figura 6
                    % % % fh_66 = figure('Name', 'Water fluxes 2');
                    % % % 
                    % % % bar(tb,e_ip,1.0,'FaceColor',[0.565, 0.933, 0.565]); hold on          
                    % % % bar(tb,evaporazione,1.0,'FaceColor',[0, 0.392, 0]); hold on   
                    % % % yyaxis left
                    % % % set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    % % % set(gca, 'YLim', [0 10], 'YTick', [0 2 4 6 8 10], 'FontSize', fs,'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    % % % ylabel('water fluxes (mm h^{-1})', 'FontSize', fs)
                    % % % yyaxis right
                    % % % theta_up = [link(link_id).theta_up(k_isim:k_fsim-1)];
                    % % % theta_low = [link(link_id).theta_low(k_isim:k_fsim-1)];
                    % % % plot(tb,theta_up,'-.','LineWidth',1.25*lw, 'Color', 'r'); hold on
                    % % % plot(tb,theta_low,'--','LineWidth',1.25*lw, 'Color', 'b'); hold on
                    % % % set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    % % % set(gca, 'YLim', [0 1], 'YTick', [0 0.2 0.4 0.6 0.8 1], 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    % % % ylabel('soil water content (-)', 'FontSize', fs)
                    % % % % Impostazioni generali dell'asse X
                    % % % set(gca, 'XLim', [0 max(tb)], 'XTick', vxt, 'XTickLabel', [0 6 12 18 24 30 36 42 48], 'FontSize', fs, 'LineWidth', lw)
                    % % % xlabel('time, t (h)', 'FontSize', fs)
                    % % % legend('potential evaporation, e_p', 'actual evaporation, e', 'soil water content, \theta_{up}', 'soil water content, \theta_{low}','Location', 'northwest', 'Box', 'on')
                    % % % 
                    % % % % ff6 = sprintf('link%d_e_full.pdf', link(link_id).id_link);
                    % % % % print (fh_66, fullfile(file_path, 'fig/link', ff6), '-vector', '-bestfit', '-dpdf', '-r2400')


% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.                  
% Figura 7
% -.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-. 

                    fh_77 = figure('Name', 'Hydrographs');
                    n_tbext = size(link(link_id).Q_out_sf, 2);
                    tbext = [1:n_tbext];
                    % vxtext = 0:step*res_in_h*nr_sf:max(tbext); % ogni 6 ore                    
                    % Faccio questa operazione per ovviare al problema dei rs:
                    for cnt_nd=1:node_el
                        if node(cnt_nd).id_node == link(link_id).id_start
                            nd_id = cnt_nd
                            break
                        end
                    end
                    startDate = datetime(2026,03,31,0,0,0);
                    dt_minutes = 5;
                    n_steps = numel(tbext); 
                    timeDates = startDate + minutes(dt_minutes)*(0:n_steps);  % Crea le date corrispondenti a ogni passo temporale
                    timeDates(end+1) = timeDates(end) + minutes(dt_minutes);
                    % Definisci i tick ogni 6 ore
                    xticksVals = 0:6:72;  % ore
                    xticksIdx = xticksVals * 60/dt_minutes + 1;  % converte ore in indici (ogni ora = 60/dt minuti)
                    % Rimuovi eventuali indici fuori dal range di tb
                    xticksIdx(xticksIdx > length(timeDates)) = [];  
                    % Crea le etichette corrispondenti
                    xticksDates = startDate + hours(xticksVals);

                    % idra_in = node(link(link_id).id_start).Q_sf; 
                    idra_in = node(nd_id).Q_sf;
                    l_ovl=k_db*nr_sf;
                    idra_overland(1:l_ovl)=0;
                    idra_overland(1)=idra_overland(1)/2;
                    idra_overland(2:l_ovl) = (link(link_id).qq_overland(2:l_ovl)+link(link_id).qq_overland(1:l_ovl-1))/2*link(link_id).length;
                    idra_out = [link(link_id).Q_out_sf];
                    sum_Q_in = sum((idra_in(2:length(idra_in))+idra_in(1:length(idra_in)-1))*delta_tt/2);
                    sum_Q_overland = sum((idra_overland(2:length(idra_overland))+idra_overland(1:length(idra_overland)-1))*delta_tt/2);
                    sum_Q_out = sum((idra_out(2:length(idra_out))+idra_out(1:length(idra_out)-1))*delta_tt/2);
                    bilancio=abs(sum_Q_in+sum_Q_overland-sum_Q_out);                    
                    plot(tbext,idra_in,'-','LineWidth',1.25*lw, 'Color', 'r'); hold on
                    %plot(tbext,idra_overland,'--','LineWidth',1.25*lw, 'Color', 'k'); hold on
                    % plot(tbext(1:k_fsim*nr_sf),idra_overland,'--','LineWidth',1.25*lw, 'Color', 'k'); hold on %%%%%%
                    plot(tbext(1:k_fsim*nr_sf),(link(link_id).qq_overland*link(link_id).length),'-','LineWidth',1.25*lw, 'Color', 'k'); hold on
                    plot(tbext,idra_out,'-','LineWidth',1.25*lw, 'Color', 'b'); hold on
                    min_all = min([idra_in idra_out idra_overland]);
                    max_all = max([idra_in idra_out idra_overland]);
                    % per avere un idrogramma con asse Y costante
                    set(gca, 'YLim', [0 750], 'YTick', [0 150 300 450 600 750], 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    set(gca, 'YColor', 'k'); % Imposta il colore dell'asse a nero
                    set(gca, 'FontSize', fs, 'XMinorTick','on','YMinorTick','on','Ticklength',[0.015 0.00],'LineWidth',1.5)
                    ylabel('flow discharge, Q (m^{3} s^{-1})', 'FontSize', fs)
                    % Impostazioni generali dell'asse X
                    % % % % set(gca, 'XLim', [0 max(tbext)], 'XTick', 0:5*12*6:4320, 'XTickLabel', [0 6 12 18 24 30 36 42 48 54 60 66 72], 'FontSize', fs, 'LineWidth', lw)
                    % % % % set(gca, 'XLim', [0 max(tbext)], 'FontSize', fs, 'LineWidth', lw)
                    % set(gca, 'XLim', [0 2161], 'XTick', 0:5*12*3:2160, 'XTickLabel', [0 3 6 9 12 15 18 21 24 27 30 33 36], 'FontSize', fs, 'LineWidth', lw)
                    % set(gca, 'XLim', [0 2161], 'FontSize', fs, 'LineWidth', lw)
                    set(gca, 'XLim', [0 72*5+1], 'XTick', 0:6*5:72*5, 'XTickLabel', [0 6 12 18 24 30 36 42 48 54 60 66 72], 'FontSize', fs, 'LineWidth', lw)
                    set(gca, 'XLim', [0 72*5+1], 'FontSize', fs, 'LineWidth', lw)

                    % set(gca, 'XLim', [tbext(1) tbext(end)+1], ...
                    %          'XTick', linspace(tbext(1), tbext(end)+1, numel(xticksDates)), ...
                    %          'XTickLabel', datestr(xticksDates, 'dd-mmm-yyyy HH:MM'), ...
                    %          'FontSize', fs, 'LineWidth', lw);
                    % xlabel('time, t (h)', 'FontSize', fs)
                    % xtickangle(90)

                    xlabel('time, t (h)', 'FontSize', fs)
                    % testo1 = ['in, node(',num2str(link(link_id).id_start),').Q\_sf,  volume (10^{6} m^{3}) = ',num2str(sum_Q_in,'%.2f')];
                    % testo2 = ['overland, link(',num2str(link_id),').qq\_overland*length,  volume (10^{6} m^{3}) = ',num2str(sum_Q_overland,'%.2f')];
                    % testo3 = ['out, link(',num2str(link_id),').Q\_out\_sf, node(', num2str(link(link_id).id_end),'),  volume (10^{6} m^{3}) = ',num2str(sum_Q_out,'%.2f')];
                    % Per problema rs ---------------------:

                    % testo1 = ['in, node(',num2str(link(link_id).id_start),').Q\_sf,  volume (10^{6} m^{3}) = ',num2str(sum_Q_in/10e6,'%.3f')];
                    % testo2 = ['overland, link(',num2str(link(link_id).id_link),').qq\_overland*length,  volume (10^{6} m^{3}) = ',num2str(sum_Q_overland/10e6,'%.3f')];                    
                    % testo3 = ['out, link(',num2str(link(link_id).id_link),').Q\_out\_sf, node(', num2str(link(link_id).id_end),'),  volume (10^{6} m^{3}) = ',num2str(sum_Q_out/10e6,'%.3f')];

                    % testo1 = ['inflow (10^{6} m^{3}) = ',num2str(sum_Q_in/10e6,'%.3f')];
                    % testo2 = ['lateral contribution (10^{6} m^{3}) = ',num2str(sum_Q_overland/10e6,'%.3f')];                    
                    % testo3 = ['outflow  (10^{6} m^{3}) = ',num2str(sum_Q_out/10e6,'%.3f')];

                    testo1 = ['inflow'];
                    testo2 = ['lateral contribution'];                    
                    testo3 = ['outflow'];

                    % titolo1 = ['link ',num2str(link_id)];
                    % Per problema rs ---------------------:
                    % titolo1 = ['link ',num2str(link(link_id).id_link)];
                    %%% titolo2 = ['bilancio totale: volume (10^{6} m^{3}) = ',num2str(bilancio/1e6,'%.2f'), ', error (%) = ',num2str(abs(100*bilancio/(sum_Q_in+sum_Q_overland)),'%4.2f')];
                    % titolo2 = ['bilancio totale: volume (10^{6} m^{3}) = ',num2str(bilancio/10e6,'%.3f'), ', error (%) = ',num2str(abs(100*bilancio/(sum_Q_in+sum_Q_overland)),'%5.2f')];
                    % legend(testo1, testo2, testo3,'Location', 'southoutside', 'Box', 'on')
                    legend(testo1, testo2, testo3,'Location', 'northwest', 'Box', 'off')
                    % [t,s] = title(titolo1,titolo2) ;

                    ff7 = sprintf('link%d_hydro.pdf', link(link_id).id_link);
                    print (fh_77, fullfile(file_path, 'fig/link', ff7), '-vector', '-bestfit', '-dpdf', '-r2400')

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
                  
                    % vec_in = (idra_in)';
                    % filename = ['Q_in', num2str(link(link_id).id_link),'.dat'];
                    % save(filename, 'vec_in', '-ascii');
                    % 
                    % qL=link(link_id).qq_overland*link(link_id).length;
                    % vec_cl = (qL)';
                    % filename_qL = ['qL', num2str(link(link_id).id_link),'.dat'];
                    % out_folder_qL = fullfile(file_path, 'hecras/link/qL', filename_qL);
                    % % save(filename, 'vec_cl', '-ascii');
                    % save(out_folder_qL, 'vec_cl', '-ascii');

                    vec_out = (idra_out)';
                    filename_Qo = ['Q_out', num2str(link(link_id).id_link),'.dat'];
                    out_folder_Qo = fullfile(file_path, 'hecras/link/Qo', filename_Qo);
                    % save(filename, 'vec_out', '-ascii');
                    save(out_folder_Qo, 'vec_out', '-ascii');
                else
                    disp('The link ID must not exceed the number of links!')
                end
                disp(' ')
                disp('---> Selected link figures saved in the folder!')
                disp(' ')
            end
            % Ricerca del massimo globale
            max_p = -Inf;  % Imposta a un valore molto basso inizialmente
            max_link_index = -1;  % Indice del link corrispondente al massimo
            max_ep = -Inf;  % Imposta a un valore molto basso inizialmente
            max_link_index_ep = -1;  % Indice del link corrispondente al massimo
            for i = 1:numel(link)
                % Trova il massimo valore di p per il link i
                current_max_p = max((link(i).p)*3600*1000);
                link(i).evaporazione(isnan(link(i).evaporazione)) = 0;
                current_max_ep = max(sum(link(i).evaporazione));
                % Se il massimo attuale è maggiore del massimo globale
                if current_max_p > max_p
                    max_p= current_max_p;  % Aggiorna il massimo globale
                    max_link_index = i;  % Aggiorna l'indice del link
                end
                if current_max_ep > max_ep
                    max_ep = current_max_ep;  % Aggiorna il massimo globale
                    max_link_index_ep = i;  % Aggiorna l'indice del link
                end
            end
            % Ora max_p contiene il valore massimo di p
            % max_link_index contiene l'indice del link corrispondente al massimo valore
            % max_link = link(max_link_index);  % Ottieni l'elemento link corrispondente
            % disp(' ')
            % disp(['The maximum rainfall value is ', num2str(max_p), ' mm/h from link ', num2str(max_link_index)]);
            % disp(['The maximum evaporation value is ', num2str(max_ep*1000*300), ' mm/giorno from link ', num2str(max_link_index_ep)]);
            % disp(' ')
        else
            disp(' ')
            disp('ERROR: Invalid selection!');
            disp('The choice must be 1 (node) or 2 (link)!');
            disp(' ')
        end
    end
elseif num1 == 2
% % Video
% % RE = shaperead(fullfile(file_path, 'comuni.shp'));
% % gmu = shaperead(fullfile(file_path, 'gmu_vector.shp'));
% % pgon = polyshape(RE.X, RE.Y);
% bacino = shaperead(fullfile(file_path, 'basin.shp'));
% shp = shaperead(fullfile(file_path, 'link.shp'));
% minValue = 0;
% maxValue = 60;
% nodata_value = 9999;
% rasterFiles = dir(fullfile(file_radar, '*.asc'));
% k_start = 2800;
% k_end = 3000;
% % k_start = 1;        % (test)
% % k_end = k_db*nr_sf; % (test)
% idx_validi = find([node.id_lkout] ~= 0); % Trova gli indici validi (con id_lkout ≠ 0)
% n_righe = length(idx_validi); 
% n_colonne = k_db*5+1;  % Numero di step temporali senza ripetizioni
% portate = nan(n_righe, n_colonne); %  Inizializza la matrice (usa nan per debug, altrimenti usa zeros)
% for i = 1:n_righe      % Popola la matrice portate rispettando id_lkout
%     % idx_riga = node(idx_validi(i)).id_lkout; % Dove scrivere i dati
%     idx_riga = node(idx_validi(i)).id_lkout;
%     % portate(idx_riga, :) = max(node(idx_validi(i)).Q_sf);
%     for cnt_lk=1:link_el
%         if link(cnt_lk).id_link == idx_riga
%            pos_lk = cnt_lk;
%            break
%         end
%     end
%     portate(pos_lk, :) = node(idx_validi(i)).Q_sf;
% end
% 
% % videoName = 'sf_video.mp4';
% % v = VideoWriter(videoName, 'MPEG-4');
% videoName = 'sf_video';
% v = VideoWriter(videoName, 'Motion JPEG 2000');
% % v.FrameRate = 5; % (test)
% open(v);
% 
% % --- aggiungi qui sotto ---
% fixedHeight = 1080;
% fixedWidth  = 1920;  % o quello che vuoi, tipo 1080 per un video verticale
% % --------------------------
% 
% % Crea la figura
% fig = figure;
% hold on;
% 
% xmin = xllcorner;
% ymin = yllcorner;
% % xmax = xmin + (M - 1) * delta_x;
% % ymax = ymin + (N - 1) * delta_x;
% xmax = xmin + (M) * delta_x;
% ymax = ymin + (N) * delta_x;
% % x_zoom = [xmin+1, xmax+1]; % se si vuole zoomare [xmin + 3000, xmax - 3000];
% x_zoom = [xmin, xmax]; % se si vuole zoomare [xmin + 3000, xmax - 3000];
% y_zoom = [ymin, ymax];     % se si vuole zoomare [ymin + 3000, ymax - 3000];
% 
% n_colori = 256;
% customMap = zeros(n_colori, 3);
% % Definizione dei colori chiave per la sfumatura (bianco → azzurro → verde → giallo → arancione → rosso)
% colori_base = [1 1 1;   % Bianco
%                0 0.6 1; % Azzurro
%                0 1 0;   % Verde
%                1 1 0;   % Giallo
%                1 0.5 0; % Arancione
%                1 0 0];  % Rosso
% % Creazione della colormap interpolando tra i colori chiave
% xx = linspace(1, n_colori, size(colori_base, 1)); 
% xxi = linspace(1, n_colori, n_colori); 
% customMap(:,1) = interp1(xx, colori_base(:,1), xxi); % Rosso
% customMap(:,2) = interp1(xx, colori_base(:,2), xxi); % Verde
% customMap(:,3) = interp1(xx, colori_base(:,3), xxi); % Blu
% 
% for t = k_start:k_end    % Loop sui frame temporali
%     clf; 
%     hold on; 
%     ax = gca;
% 
%     width = 600;
%     rate = N/M;
%     fig.Position = [300, 300, width, rate*width]; % [x, y, larghezza, altezza]
% 
%     tt = ceil(t / 5); % Ogni 5 passi di i, j avanza di 1
%     % Evita di superare la dimensione del secondo raster
%     tt = min(tt, k_db);
%     rasterPath = fullfile(file_radar, rasterFiles(tt).name);
%     fileID = fopen(rasterPath, 'r');
%     header = textscan(fileID, '%s %f', 6);
%     ncols = header{2}(1);
%     nrows = header{2}(2);
%     xllcorner = header{2}(3);
%     yllcorner = header{2}(4);
%     cellsize = header{2}(5);
%     rasterData = fscanf(fileID, '%f', [ncols, nrows])';
%     fclose(fileID);
%     rasterData(rasterData == nodata_value) = NaN;
%     rasterData = max(min(rasterData, maxValue), minValue);
%     xllcorner = 658999.679;
%     yllcorner = 4874340.402;
%     cellsize = 1000;
%     x_radar = linspace(xmin, xmax, ncols); 
%     y_radar = linspace(ymin, ymax, nrows); 
% 
%     rasterData_plot = rasterData;
%     rasterData_plot(isnan(rasterData)) = -Inf;
%     h = pcolor(ax, x_radar, y_radar, flipud(rasterData)); hold on
%     h.FaceAlpha = 0.2; % 0 è completamente trasparente, 1 è opaco
%     shading(ax, 'interp');
%     colormap(ax, customMap);
% 
%     cmap = sky(250); % Colormap = 100 colori per la scala delle portate
%     minFlow = min(portate(:));    % Trova min e max delle portate per normalizzare i colori e gli spessori
%     % maxFlow = 100;
%     % maxFlow = 1e-4;  % test
%     maxFlow = max(portate(:));
%     % for i = 1:length(bacino)    
%     % plot(pgon, 'FaceColor',[0.005 0.005 0.005], 'LineWidth', 0.1, 'EdgeAlpha',0); hold on
%     % plot(pgon, 'FaceColor',[0.0 0.0 0.0], 'FaceAlpha',0.1, 'EdgeAlpha', 0 , 'LineWidth', 0.1); hold on
%     % end 
% 
% %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%     for i = length(shp):-1:1
%         x = shp(i).X;
%         y = shp(i).Y;       
%         flow = portate(i, t);     % Ottieni il valore della portata corrente per il tubo i
%         normFlow = (flow - minFlow) / (maxFlow - minFlow); % normalizzazione per il colore/spessore
%         colorIdx = max(1, min(round(normFlow * size(cmap, 1)), size(cmap, 1)));
%         tubeColor = cmap(colorIdx, :);
%         tubeWidth = 1 + 6 * normFlow; % Spessore da 1 a 6
%         % Disegna il tubo con le nuove proprietà
%         plot(x, y, 'Color', tubeColor, 'LineWidth', tubeWidth); hold on
%     end
%     % for i = 1:length(shp)
%     %     flow = portate(i, t);
%     %     if isnan(flow), flow = 0; end
%     %     normFlow = (flow - minFlow) / (maxFlow - minFlow);
%     %     colorIdx = max(1, min(round(normFlow * size(cmap, 1)), size(cmap, 1)));
%     %     lines(i).Color = cmap(colorIdx, :);
%     %     lines(i).LineWidth = 1.5 + 6 * normFlow;
%     % end
%     % title(ax, sprintf('Timestep %d', t));
%     % drawnow;
% %%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%
%     % for i = 1:length(bacino)
%         xb = bacino(1).X;
%         yb = bacino(1).Y;
%         valid = ~(isnan(xb) | isnan(yb));  % true dove entrambi non sono NaN
% 
%         plot(xb(valid), yb(valid), 'Color', 'k', 'LineWidth', 0.75); hold on;
%         % plot(bacino(3).X, bacino(3).Y, 'Color','k', 'LineWidth', 0.75); hold on
%     % end 
%     % % Aggiungi colorbar e altre opzioni
%     % colormap(ax, cmap);
%     % cbar = colorbar(ax, 'Location', 'southoutside');
%     % cbar.Ticks = linspace(0,maxFlow,6);  
%     % cbar.TickLabels = {'0', '20', '40', '60', '80', '100'};
%     % cbar.Label.String = 'flow discharge, Q (m^{3} s)';
%     % % cbar.TickLabels = {'0', '20', '40', '60', '80', '100'};
%     % % cbar.Label.String = 'flow discharge, Q (10 ^{-4} m^{3} s)';
%     % cbar.TickLength = 0.015; 
%     % cbar.Box = 'on';  
%     % cbar.LineWidth = 1; 
%     % cbar.FontSize = 14; % Aumenta la dimensione del font della colorbar
%     % cbar.Label.FontSize = 14; % Aumenta la dimensione del font dell'etichetta della colorbar
%     % caxis([minFlow, maxFlow]); % Imposta la scala della colorbar
% 
%     set(ax,'XMinorTick','off','YMinorTick','off');
%     set(ax,'FontSize',14,'Ticklength',[0.015 0.00],'LineWidth',1,'Layer','top');
%     xlim(ax, x_zoom);
%     ylim(ax, y_zoom);
%     num_ticks = 3;
%     xticks = linspace(x_zoom(1) + diff(x_zoom)/7.5, x_zoom(2) - diff(x_zoom)/7.5, num_ticks);
%     yticks = linspace(y_zoom(1) + diff(y_zoom)/7.5, y_zoom(2) - diff(y_zoom)/7.5, num_ticks);
%     set(ax, 'XTick', xticks, 'YTick', yticks);
% 
%     utmZone = 33;       % Coordinate Geografiche
%     % lat_labels = cell(1, length(xticks));
%     % lon_labels = cell(1, length(yticks));
%     % for k = 1:length(xticks)
%     %     [lat, lon] = utm2ll(xticks(k), yticks(k), utmZone);
%     %     lat_labels{k} = deg2dms(lat);
%     %     lon_labels{k} = deg2dms(lon);
%     % end
%     % lat_labels = cellfun(@(x) [x, ' ', 'N'], lat_labels, 'UniformOutput', false);
%     % lon_labels = cellfun(@(y) [y, ' ', 'E'], lon_labels, 'UniformOutput', false);
%     % set(ax, 'YTickLabel', lat_labels, 'XTickLabel', lon_labels);
%     ytickangle(90);
%     box(ax, 'on');
% 
%     % Scrivi il frame nel video
%     frame = getframe(fig);
%     img = frame.cdata;
% 
%     % [origHeight, origWidth, ~] = size(img);
%     % aspectRatio = origWidth / origHeight;
%     % newHeight = 1080;
%     % newWidth = round(newHeight*aspectRatio);
%     % img = imresize(img, [newHeight, newWidth]);
%     % writeVideo(v, img);
% 
%     img = imresize(img, [fixedHeight, fixedWidth]);
%     writeVideo(v, img);
% end
% close(v);
% % Nome del file di output
% outputFile = 'output.mp4';
% if exist(outputFile, 'file')
%     delete(outputFile);
% end
% % system('ffmpeg -i sf_video.mj2 -c:v libx264 -preset slow -crf 0 output.mp4');

%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%% 
% --- PARAMETRI BASE ---

videoName   = 'sf_video-radar.mp4';
frameRate   = 20;                        % frame rate del video
fixedHeight = 4320;
fixedWidth  = 1814;
width = 600;
rate = N/M;
enable_raster = false;                   % <-- imposta a TRUE se vuoi visualizzare i raster .asc

minValue     = 0;
maxValue     = 20;
nodata_value = 9999;

% k_start = 2520; % test
% k_end   = 2540; % test
k_start = 1000; % 19 ottobre ore 18:00 PM (42esima ora)
k_end   = 1200; % 20 ottobre ore 06:00 PM (54esima ora)
dt_minutes = 1;

% --- LETTURA DATI ---
bacino = shaperead(fullfile(file_path, 'bacino.shp'));
shp    = shaperead(fullfile(file_path, 'link.shp'));

rasterFiles = dir(fullfile(file_radar, '*.asc'));
fileNames = {rasterFiles.name};
% Trova numeri nei nomi
fileNums = regexp(fileNames, '\d+', 'match');
% Tieni solo quelli che hanno numeri
validIdx = ~cellfun('isempty', fileNums);
rasterFiles = rasterFiles(validIdx);
fileNums = fileNums(validIdx);
% Converti in numeri e ordina
fileNums = cellfun(@(x) str2double(x{1}), fileNums);
[~, idx] = sort(fileNums);
rasterFiles = rasterFiles(idx);

% Calcola le portate (esempio: adattare se necessario)
idx_validi = find([node.id_lkout] ~= 0);
n_righe = length(idx_validi); 
n_colonne = k_db * 5 + 1;
portate = nan(n_righe, n_colonne);

for i = 1:n_righe
    idx_riga = node(idx_validi(i)).id_lkout;
    for cnt_lk = 1:link_el
        if link(cnt_lk).id_link == idx_riga
            pos_lk = cnt_lk;
            break;
        end
    end
    portate(pos_lk, :) = node(idx_validi(i)).Q_sf;
end

minFlow = min(portate(:), [], 'omitnan');
maxFlow = max(portate(:), [], 'omitnan');

% --- PREPARAZIONE VIDEO ---
v = VideoWriter(videoName, 'Motion JPEG 2000');
v.FrameRate = frameRate;
open(v);

fig = figure('Color','w');
fig.Position = [300, 300, width, rate*width]; % [x, y, larghezza, altezza]
hold on;
ax = gca;
% ax  = axes(fig);
% hold(ax,'on');
% axis(ax,'equal');
% axis(ax,'off');

% Definizione limiti coordinate
xmin = xllcorner;
ymin = yllcorner;
xmax = xmin + (M) * delta_x;
ymax = ymin + (N) * delta_x;
x_zoom = [xmin, xmax];
y_zoom = [ymin, ymax];
xlim(ax, x_zoom);
ylim(ax, y_zoom);
axis equal;
box(ax, 'on');

% Tick personalizzati
set(ax,'XMinorTick','off','YMinorTick','off');
set(ax,'FontSize',18, 'FontName','Helvetica','Ticklength',[0.015 0.00],'LineWidth',1,'Layer','top');
num_ticks = 3;
xticks = linspace(x_zoom(1) + diff(x_zoom)/7.5, x_zoom(2) - diff(x_zoom)/7.5, num_ticks);
yticks = linspace(y_zoom(1) + diff(y_zoom)/7.5, y_zoom(2) - diff(y_zoom)/7.5, num_ticks);
set(ax, 'XTick', xticks, 'YTick', yticks);

utmZone = 33;  % zona corretta per la tua area
lat_labels = cell(1, num_ticks);
lon_labels = cell(1, num_ticks);
for k = 1:num_ticks
    [lat, lon] = utm2ll(xticks(k), yticks(k), utmZone);
    lat_labels{k} = deg2dms(lat);
    lon_labels{k} = deg2dms(lon);
end
% Aggiunge i simboli N/E
lat_labels = cellfun(@(x) [x, ' N'], lat_labels, 'UniformOutput', false);
lon_labels = cellfun(@(y) [y, ' E'], lon_labels, 'UniformOutput', false);
% Applica ai tick
set(ax, 'YTickLabel', lat_labels, 'XTickLabel', lon_labels);
ytickangle(90);

% set(ax,'FontSize',14,'Ticklength',[0.015 0.00],'LineWidth',1,'Layer','top');
% ytickangle(90);
ax.XAxis.Exponent = 0;
ax.YAxis.Exponent = 0;

cmap = sky(250); % Colormap = 100 colori per la scala delle portate

% --- DISEGNO INIZIALE DELLA RETE ---
for i = 1:length(shp)
    x = shp(i).X;
    y = shp(i).Y;
    lines(i) = plot(ax, x, y, 'Color', [0.6 0.6 0.6], 'LineWidth', 1.5);
end

% Aggiungi colorbar e altre opzioni
colormap(ax, cmap);
% cbar = colorbar(ax, 'Location', 'southoutside');
cbar = colorbar('southoutside');
caxis([minFlow, maxFlow]); % Imposta la scala della colorbar
cbar.Ticks = linspace(0,maxFlow,5);  
cbar.TickLabels = {'0', '5', '10', '15', '20'};
cbar.Label.String = 'flow discharge, Q (m^{3} s)';
% cbar.TickLabels = {'0', '20', '40', '60', '80', '100'};
% cbar.Label.String = 'flow discharge, Q (10 ^{-4} m^{3} s)';
cbar.TickLength = 0.015; 
cbar.Box = 'on';  
cbar.LineWidth = 1; 
cbar.FontSize = 18; % Aumenta la dimensione del font della colorbar
cbar.Label.FontSize = 18; % Aumenta la dimensione del font dell'etichetta della colorbar

drawnow;
pos = cbar.Position;
pos(2) = pos(2) - 0.07;   % sposta verso il basso
pos(3) = pos(3) * 0.93;   % 60% della larghezza originale
pos(4) = pos(4) * 1.2;    % 130% dell'altezza originale
pos(1) = 0.5 - pos(3)/2 + 0.0175;  % la centra orizzontalmente
set(cbar, 'Position', pos);

% Disegna contorno del bacino
plot(ax, bacino(1).X, bacino(1).Y, 'k', 'LineWidth', 0.75);

% --- LOOP TEMPORALE ---
for t = k_start:k_end
    % --- Aggiorna portate ---
    for i = 1:length(shp)
        flow = portate(i, t);
        if isnan(flow)
            flow = minFlow;
        end
        if maxFlow == minFlow
            normFlow = 0;
        else
            normFlow = max(0, min(1, (flow - minFlow) / (maxFlow - minFlow)));
        end

        colorIdx = max(1, min(round(normFlow * (size(cmap, 1)-1)) + 1, size(cmap, 1)));
        lines(i).Color = cmap(colorIdx, :);
        lines(i).LineWidth = 1 + 6 * normFlow;
    end

    % --- Raster opzionale ---
    if enable_raster
        tt = ceil(t / 5);
        tt = min(tt, numel(rasterFiles));
        rasterPath = fullfile(file_radar, rasterFiles(tt).name);

        fileID = fopen(rasterPath, 'r');
        header = textscan(fileID, '%s %f', 6);
        ncols = header{2}(1);
        nrows = header{2}(2);
        rasterData = fscanf(fileID, '%f', [ncols, nrows])';
        fclose(fileID);

        rasterData(rasterData == nodata_value) = NaN;
        rasterData = max(min(rasterData, maxValue), minValue);
        x_radar = linspace(xmin, xmax, ncols);
        y_radar = linspace(ymin, ymax, nrows);

        % Trasformazione geografico -> UTM32N (per Nord Italia)
        proj = projcrs(32632);  % EPSG:32632 WGS84 / UTM zone 32N
        [lonGrid, latGrid] = meshgrid(x_radar, y_radar);
        [xUTM, yUTM] = projfwd(proj, latGrid, lonGrid);

        % h = pcolor(ax, x_radar, y_radar, flipud(rasterData));
        h = pcolor(ax, xUTM, yUTM, rasterData);
        shading(ax, 'interp');
        colormap(ax, cmap);
        h.FaceAlpha = 0.25;
        uistack(h, 'bottom'); % manda il raster sotto
    end

    % --- Titolo / Step ---
    % title(ax, sprintf('Timestep %d', t), 'FontSize', 14);
    start_time = datetime(2024,10,19,18,0,0); % anno, mese, giorno, ora, min, sec
    current_time = start_time + minutes((t - k_start) * dt_minutes);
    % title(ax, sprintf('Time: %s', datestr(current_time, 'HH:MM')), 'FontSize', 14);
    title(ax, sprintf('Simulation Time: %s', datestr(current_time, 'dd mmm yyyy HH:MM')), ...
      'FontSize', 18, 'FontWeight', 'bold', 'FontName', 'Helvetica');

    % --- Scrittura frame ---
    drawnow;
    frame = getframe(fig);
    img = frame.cdata;
    img = imresize(frame.cdata, [fixedHeight, fixedWidth]);
    writeVideo(v, img);

    % Se hai attivato il raster, rimuovilo prima del prossimo frame
    if enable_raster
        delete(h);
    end
end
close(v);
disp(['Video salvato come ', videoName]);
%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%%



elseif num1 ~= 3
    disp(' ')
    disp('ERROR: Invalid selection!');
    disp('The choice must be 1 (yes) or 2 (no)!');
    disp(' ')
end


somma_A = 0;
somma_p = 0;
somma_evaporazione = 0;
somma_surface = 0;
somma_subsurface = 0;
somma_Qsf = 0;

for i=1:node_el
    somma_A = somma_A + sum(max(node(i).A)*delta_x*delta_y);
    somma_p = somma_p + sum(node(i).p*max(node(i).A)*delta_x*delta_y*delta_t);
    somma_evaporazione = somma_evaporazione + sum(node(i).evaporazione*max(node(i).A)*delta_x*delta_y*delta_t);
    somma_surface = somma_surface + sum(node(i).surface_water*max(node(i).A)*delta_x*delta_y*delta_t);
    somma_subsurface = somma_subsurface + sum(node(i).subsurface_water*max(node(i).A)*delta_x*delta_y*delta_t);
end

for cnt_pos=1:node_el
    if node(cnt_pos).id_node == id_out
        pos_nd = cnt_pos;
        break
    end
end

% V_arr = node(id_out).Q_sf(2:length(node(id_out).Q_sf)) + node(id_out).Q_sf(1:length(node(id_out).Q_sf)-1)*delta_tt/2;
% V_end = sum( node(id_out).Q_sf(2:length(node(id_out).Q_sf)) + node(id_out).Q_sf(1:length(node(id_out).Q_sf)-1))*delta_tt/2;
V_arr = node(pos_nd).Q_sf(2:length(node(pos_nd).Q_sf)) + node(pos_nd).Q_sf(1:length(node(pos_nd).Q_sf)-1)*delta_tt/2;
V_end = sum( node(pos_nd).Q_sf(2:length(node(pos_nd).Q_sf)) + node(pos_nd).Q_sf(1:length(node(pos_nd).Q_sf)-1))*delta_tt/2;


for ii=1:link_el
    somma_A = somma_A + sum(max(link(ii).A)*delta_x*delta_y);
    somma_p = somma_p + sum(link(ii).p*max(link(ii).A)*delta_x*delta_y*delta_t);
    somma_evaporazione = somma_evaporazione + sum(link(ii).evaporazione*max(link(ii).A)*delta_x*delta_y*delta_t);
    somma_surface = somma_surface + sum(link(ii).surface_water*max(link(ii).A)*delta_x*delta_y*delta_t); 
    somma_subsurface = somma_subsurface + sum(link(ii).subsurface_water*max(link(ii).A)*delta_x*delta_y*delta_t);
end

% vec = (node(id_out).Q_sf)';
% filename = ['Q_sf_node', num2str(id_out),'_60s.dat'];
% save(filename, 'vec', '-ascii');

fprintf(1,'\n')
fprintf(1,'\n')
fprintf(1,'----------------------------\n')
fprintf(1,'Area del bacino (m^2):\n')
fprintf(1,'Area             = %6.2f\n',somma_A)
fprintf(1,'\n')
fprintf(1,'Volumi totali (m^3):\n')
fprintf(1,'precipitazione   = %10.6f\n',somma_p)
fprintf(1,'evaporazione     = %10.6f\n',somma_evaporazione)
fprintf(1,'surface          = %10.6f\n',somma_surface)
fprintf(1,'subsurface       = %10.6f\n',somma_subsurface)
fprintf(1,'sw+ssw           = %10.6f\n',(somma_surface+somma_subsurface))
fprintf(1,'volume in uscita = %10.6f\n',V_end)
fprintf(1,'\n')
fprintf(1,'Errore (%%):\n')
fprintf(1,'errore           = %10.6f\n',(V_end-(somma_surface+somma_subsurface))/(somma_surface+somma_subsurface)*100)

% Geographic coordinates function
function dms = deg2dms(dec) 
    d = floor(dec);
    m = floor((dec - d) * 60);
    s = (dec - d - m/60) * 3600;
    dms = sprintf('%d° %d'' %.1f"', d, m, s);
end
