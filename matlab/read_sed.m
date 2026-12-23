% ========================================================================
% function: reading the sediment results of DHM (program sf_sed)
% ========================================================================
%
%  S = read_sed(file_path, file_input)
%  S = read_sed(file_path, file_input, 'outlet', id_node)
%
%  file_path  : run folder, with trailing separator (as in dhm_bin.m)
%  file_input : input_dhm.dat of the run
%
%  Files read (all little endian, written by sf_sed):
%    node_sed.bin, link_sed.bin : for each element, (nt+1) x nc doubles,
%                                 column-major: class by class, steps 0:nt.
%                                 nt = nr_sf*(k_fsim-(k_isim-1)). Unit: kg/s
%    sed_link_summary.csv, sed_node_summary.csv
%    node_flow.bin, node.bin, link.bin (to get discharge and topology)
%
%  Output structure S:
%    S.nc, S.nt, S.delta_tt, S.t (s, 1 x nt+1)
%    S.node_Qs (nt+1 x nc x n_node), S.link_Qs (nt+1 x nc x n_link)  kg/s
%    S.node_Q  (nt+1 x n_node)  discharge Q_sf of the nodes, m3/s
%    S.id_out  index of the outlet node (given or the node with max peak Q)
%    S.out_Qs  (nt+1 x nc)  sediment flux entering the outlet node, kg/s
%    S.out_Q   (nt+1 x 1)   discharge at the outlet, m3/s
%    S.out_cum (nt+1 x nc)  cumulative export, t
%    S.link_tab, S.node_tab  tables of the csv summaries
%
% ========================================================================

function S = read_sed(file_path, file_input, varargin)

    p = inputParser;
    addParameter(p, 'outlet', 0);
    parse(p, varargin{:});
    id_out = p.Results.outlet;

    % values are read by label, so the order of the lines of input_dhm.dat
    % does not matter (loadInput.m counts lines and is tied to an old layout)
    txt = fileread(file_input);
    delta_t = get_val(txt, 'Time interval');
    k_isim  = get_val(txt, 'Start simulation interval');
    k_fsim  = get_val(txt, 'End simulation interval');
    nr_sf   = get_val(txt, 'nr_sf');

    nt = nr_sf*(k_fsim-(k_isim-1));
    delta_tt = delta_t/nr_sf;

    % number of elements
    n_node = count_elements([file_path 'node.bin']);
    n_link = count_elements([file_path 'link.bin']);

    % number of classes from the file size
    nc = classes_from_size([file_path 'node_sed.bin'], nt, n_node);
    nc_l = classes_from_size([file_path 'link_sed.bin'], nt, n_link);
    if nc ~= nc_l
        error('node_sed.bin e link_sed.bin hanno un numero di classi diverso (%d, %d)', nc, nc_l);
    end

    S.nc = nc;
    S.nt = nt;
    S.delta_tt = delta_tt;
    S.t = (0:nt)*delta_tt;

    S.node_Qs = read_block([file_path 'node_sed.bin'], nt+1, nc, n_node);
    S.link_Qs = read_block([file_path 'link_sed.bin'], nt+1, nc, n_link);

    % discharge at the nodes: node_flow.bin = per node Q_hm_sf, Q_hm_gwf, Q_sf (nt+1 each)
    fid = fopen([file_path 'node_flow.bin'], 'r', 'ieee-le');
    if fid < 0
        error('File node_flow.bin non trovato!');
    end
    S.node_Q = zeros(nt+1, n_node);
    for i = 1:n_node
        fseek(fid, (2*(nt+1) + (i-1)*3*(nt+1))*8, 'bof');
        S.node_Q(:,i) = fread(fid, nt+1, 'double');
    end
    fclose(fid);

    % outlet
    if id_out == 0
        [~, id_out] = max(max(S.node_Q, [], 1));
    end
    S.id_out = id_out;
    S.out_Qs = squeeze(S.node_Qs(:,:,id_out));
    S.out_Q = S.node_Q(:,id_out);
    S.out_cum = cumsum(S.out_Qs)*delta_tt/1000;   % t

    % summaries
    f = [file_path 'sed_link_summary.csv'];
    if isfile(f)
        S.link_tab = readtable(f);
    end
    f = [file_path 'sed_node_summary.csv'];
    if isfile(f)
        S.node_tab = readtable(f);
    end

    fprintf('read_sed: nc = %d, nt = %d, nodes = %d, links = %d, outlet node index = %d\n', ...
        nc, nt, n_node, n_link, id_out);
end

function v = get_val(txt, label)
    % first line that starts with <label> and contains "=": number after the last "="
    lines = regexp(txt, '\r?\n', 'split');
    v = NaN;
    for i = 1:numel(lines)
        L = strtrim(lines{i});
        if startsWith(L, label) && contains(L, '=')
            parts = strsplit(L, '=');
            v = str2double(strtrim(parts{end}));
            if ~isnan(v)
                return
            end
        end
    end
    error('read_sed: "%s" non trovato (o non numerico) in input_dhm.dat', label);
end

function n = count_elements(fname)
    fid = fopen(fname, 'r', 'ieee-le');
    if fid < 0
        error('File %s non trovato!', fname);
    end
    n = fread(fid, 1, 'int64');
    fclose(fid);
end

function nc = classes_from_size(fname, nt, n_el)
    d = dir(fname);
    if isempty(d)
        error('File %s non trovato!', fname);
    end
    nc = d.bytes/8/(nt+1)/n_el;
    if abs(nc - round(nc)) > 1e-9
        error('Dimensione di %s incompatibile con nt = %d e %d elementi', fname, nt, n_el);
    end
    nc = round(nc);
end

function A = read_block(fname, n1, nc, n_el)
    fid = fopen(fname, 'r', 'ieee-le');
    A = fread(fid, n1*nc*n_el, 'double');
    fclose(fid);
    A = reshape(A, n1, nc, n_el);
end
