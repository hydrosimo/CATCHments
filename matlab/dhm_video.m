% ========================================================================
%          DHM video: propagation of discharge and sediment transport
% ========================================================================
%
%  dhm_video(file_path, file_input)
%  dhm_video(file_path, file_input, 'outlet', 107, 'fps', 20, 'step', 1, ...
%            'start', datetime(2026,3,31,0,0,0), 'outfile', 'C:\...\video.mp4')
%
%  Makes an MP4 where the river network (link.shp) is coloured, frame by
%  frame, with the discharge of every link (left map) and with the sediment
%  flux of every link (right map). The bottom panels show the hydrograph and
%  the sediment flux at the closing node, with a moving time marker.
%
%  If node_sed.bin / link_sed.bin are missing, the video shows the discharge
%  only and a message is printed.
%
%  Files read in file_path: link.shp (+ link.dbf), link_flow.bin, node_flow.bin,
%  node.bin, link.bin, input_dhm.dat and, if present, the sediment files.
%  No toolbox is needed (the shapefile is read by this function).
%
%  Options
%    'outlet'  index of the closing node (0 = node with the highest peak discharge)
%    'fps'     frames per second of the video (default 20)
%    'step'    use one time step every 'step' (default 1 = all the steps)
%    'start'   datetime of the beginning of the simulation, shown in the title
%    'outfile' output file (default <file_path>/fig/video/dhm_video.mp4)
%    'qmin'    discharge below which a link is drawn in grey (m3/s, default 0.5)
%    'qsmin'   sediment flux below which a link is drawn in grey (kg/s, default 0.5)
%    'basemap' PNG made by dhm_basemap.py (satellite image + basin mask in the alpha
%              channel, with its .txt of the extent). '' = basemap.png of file_path if
%              it exists, otherwise no background map. With the
%              basemap the area outside the basin is faded and the divide is drawn.
%    'wmax'    line width of the link with the highest value (points, default 9);
%              the width grows with the square root of the value
%    'scale'   resolution factor of the video (1 = 1280x720, default 1.5 = 1920x1080)
%
% ========================================================================

function outfile = dhm_video(file_path, file_input, varargin)

    p = inputParser;
    addParameter(p, 'outlet', 0);
    addParameter(p, 'fps', 20);
    addParameter(p, 'step', 1);
    addParameter(p, 'start', NaT);
    addParameter(p, 'outfile', '');
    addParameter(p, 'qmin', 0.5);
    addParameter(p, 'qsmin', 0.5);
    addParameter(p, 'basemap', '');
    addParameter(p, 'wmax', 9);
    addParameter(p, 'scale', 1.5);
    parse(p, varargin{:});
    o = p.Results;
    B = [];
    if isempty(o.basemap) && isfile([file_path 'basemap.png'])
        o.basemap = [file_path 'basemap.png'];             % found in the run folder: used by default
    end
    if ~isempty(o.basemap)
        if isfile(o.basemap) && isfile([o.basemap '.txt'])
            B = load_basemap(o.basemap);
        else
            disp(['Mappa di sfondo non trovata (' o.basemap '): video senza sfondo.']);
        end
    end

    % ------------------------------------------------------------ time
    txt = fileread(file_input);
    delta_t = get_val(txt, 'Time interval');
    k_isim  = get_val(txt, 'Start simulation interval');
    k_fsim  = get_val(txt, 'End simulation interval');
    nr_sf   = get_val(txt, 'nr_sf');
    nt = nr_sf*(k_fsim-(k_isim-1));
    delta_tt = delta_t/nr_sf;
    th = (0:nt)*delta_tt/3600;                      % hours

    % ------------------------------------------------------------ network
    n_node = first_int64([file_path 'node.bin']);
    n_link = first_int64([file_path 'link.bin']);
    L = read_shp_lines([file_path 'link.shp']);
    ids = read_dbf_column([file_path 'link.dbf'], 'id_link');
    if isempty(ids) || numel(ids) ~= numel(L)
        ids = 1:numel(L);
    end
    if numel(L) ~= n_link
        warning('dhm_video:links', 'link.shp ha %d elementi, link.bin ne ha %d', numel(L), n_link);
    end

    % ------------------------------------------------------------ discharge
    % link_flow.bin: per link Q_hm_sf, Q_hm_gwf, Q_out_sf (nt+1 each), qq_overland (nt)
    fid = fopen([file_path 'link_flow.bin'], 'r', 'ieee-le');
    if fid < 0, error('File link_flow.bin non trovato!'); end
    rec = 3*(nt+1) + nt;
    Ql = zeros(nt+1, n_link);
    for i = 1:n_link
        fseek(fid, ((i-1)*rec + 2*(nt+1))*8, 'bof');
        Ql(:,i) = fread(fid, nt+1, 'double');
    end
    fclose(fid);

    % node_flow.bin: per node Q_hm_sf, Q_hm_gwf, Q_sf (nt+1 each)
    fid = fopen([file_path 'node_flow.bin'], 'r', 'ieee-le');
    if fid < 0, error('File node_flow.bin non trovato!'); end
    Qn = zeros(nt+1, n_node);
    for i = 1:n_node
        fseek(fid, ((i-1)*3*(nt+1) + 2*(nt+1))*8, 'bof');
        Qn(:,i) = fread(fid, nt+1, 'double');
    end
    fclose(fid);
    id_out = o.outlet;
    if id_out == 0
        [~, id_out] = max(max(Qn, [], 1));
    end
    Qout = Qn(:, id_out);

    % ------------------------------------------------------------ sediment
    has_sed = false;
    if isfile([file_path 'node_sed.bin']) && isfile([file_path 'link_sed.bin'])
        try
            S = read_sed(file_path, file_input, 'outlet', id_out);
            Qsl = squeeze(sum(S.link_Qs, 2));       % (nt+1) x n_link, kg/s, all classes
            Qs_out = S.out_Qs;                      % (nt+1) x nc
            has_sed = true;
        catch ME
            disp(['Sedimento presente ma non leggibile: ' ME.message]);
        end
    end
    if ~has_sed
        disp('Sedimento NON presente: il video mostra solo le portate.');
    end

    % ------------------------------------------------------------ output file
    if isempty(o.outfile)
        out_dir = fullfile(file_path, 'fig', 'video');
        outfile = fullfile(out_dir, 'dhm_video.mp4');
    else
        outfile = o.outfile;
        out_dir = fileparts(outfile);
    end
    if ~isempty(out_dir) && ~exist(out_dir, 'dir')
        mkdir(out_dir);
    end

    % ------------------------------------------------------------ colours
    cmapQ  = interp_map([0.80 0.90 1.00; 0.35 0.65 0.95; 0.05 0.30 0.75; 0.02 0.08 0.40], 256);
    cmapQs = interp_map([1.00 0.93 0.70; 0.95 0.65 0.20; 0.75 0.30 0.05; 0.35 0.10 0.02], 256);
    grey = [0.82 0.82 0.82];
    if ~isempty(B)
        % bright colours, readable on the satellite image
        cmapQ  = interp_map([0.85 1.00 1.00; 0.30 0.90 1.00; 0.05 0.55 1.00; 0.10 0.25 0.95], 256);
        cmapQs = interp_map([1.00 1.00 0.60; 1.00 0.80 0.10; 1.00 0.45 0.00; 0.95 0.10 0.05], 256);
        grey = [0.93 0.93 0.93];
    end
    limQ = log10([o.qmin,  max(max(Ql(:)), 10*o.qmin)]);
    if has_sed
        limQs = log10([o.qsmin, max(max(Qsl(:)), 10*o.qsmin)]);
    end

    % ------------------------------------------------------------ figure
    fs = 12;
    lw = 1.2;
    fig = figure('Color', 'w', 'Units', 'pixels', 'Position', [50 50 1280 720], 'Visible', 'off');
    allx = cell2mat(cellfun(@(c) c(:,1), L(:), 'UniformOutput', false));
    ally = cell2mat(cellfun(@(c) c(:,2), L(:), 'UniformOutput', false));
    xl = [min(allx) max(allx)];
    yl = [min(ally) max(ally)];
    dx = 0.03*diff(xl);
    dy = 0.03*diff(yl);
    xl = xl + [-dx dx];
    yl = yl + [-dy dy];
    if ~isempty(B)
        xl = B.bbox(1:2) + 0.04*diff(B.bbox(1:2))*[-1 1];
        yl = B.bbox(3:4) + 0.04*diff(B.bbox(3:4))*[-1 1];
    end

    if has_sed
        axQ  = axes('Parent', fig, 'Position', [0.045 0.36 0.40 0.55]);
        axS  = axes('Parent', fig, 'Position', [0.545 0.36 0.40 0.55]);
        axh  = axes('Parent', fig, 'Position', [0.060 0.085 0.385 0.19]);
        axs  = axes('Parent', fig, 'Position', [0.560 0.085 0.385 0.19]);
    else
        axQ  = axes('Parent', fig, 'Position', [0.10 0.36 0.76 0.55]);
        axh  = axes('Parent', fig, 'Position', [0.12 0.085 0.74 0.19]);
    end

    hQ = setup_map(axQ, L, xl, yl, cmapQ, limQ, grey, fs, 'portata, Q (m^{3} s^{-1})', B);
    title(axQ, 'Portata lungo il reticolo', 'FontSize', fs+1);
    width_legend(fig, axQ, cmapQ, limQ, o.wmax, 'Q (m^{3} s^{-1})', fs, ~isempty(B));
    if has_sed
        hS = setup_map(axS, L, xl, yl, cmapQs, limQs, grey, fs, 'portata solida, Q_s (kg s^{-1})', B);
        title(axS, 'Trasporto solido lungo il reticolo', 'FontSize', fs+1);
        width_legend(fig, axS, cmapQs, limQs, o.wmax, 'Q_s (kg s^{-1})', fs, ~isempty(B));
    end

    % hydrograph at the closing node
    plot(axh, th, Qout, '-', 'LineWidth', 1.25*lw, 'Color', [0.05 0.30 0.75]);
    hold(axh, 'on');
    yq = [0 1.08*max(Qout)];
    mQ = plot(axh, [0 0], yq, '-', 'Color', [0.85 0.1 0.1], 'LineWidth', lw);
    dQ = plot(axh, 0, Qout(1), 'o', 'MarkerFaceColor', [0.85 0.1 0.1], 'MarkerEdgeColor', 'none', 'MarkerSize', 6);
    set(axh, 'XLim', [0 max(th)], 'YLim', yq, 'FontSize', fs, 'LineWidth', lw, 'Box', 'on');
    xlabel(axh, 'tempo, t (h)', 'FontSize', fs);
    ylabel(axh, 'Q (m^{3} s^{-1})', 'FontSize', fs);
    title(axh, 'Portata alla sezione di chiusura', 'FontSize', fs, 'FontWeight', 'normal');

    if has_sed
        nc = size(Qs_out, 2);
        ccl = [0.80 0.60 0.30; 0.95 0.80 0.20; 0.40 0.40 0.40; 0.20 0.50 0.70; 0.60 0.30 0.60];
        ccl = ccl(mod(0:nc-1, size(ccl,1))+1, :);
        ha = area(axs, th, Qs_out, 'LineStyle', 'none');
        for i = 1:nc
            ha(i).FaceColor = ccl(i,:);
        end
        hold(axs, 'on');
        ys = [0 1.08*max(sum(Qs_out, 2))];
        mS = plot(axs, [0 0], ys, '-', 'Color', [0.85 0.1 0.1], 'LineWidth', lw);
        % moving dots on the top of every class (the highest one is the total)
        Qs_cum = cumsum(Qs_out, 2);
        dS = plot(axs, zeros(1, nc), Qs_cum(1,:), 'o', 'MarkerFaceColor', [0.85 0.1 0.1], ...
            'MarkerEdgeColor', 'w', 'MarkerSize', 6, 'LineStyle', 'none');
        set(axs, 'XLim', [0 max(th)], 'YLim', ys, 'FontSize', fs, 'LineWidth', lw, 'Box', 'on', 'Layer', 'top');
        xlabel(axs, 'tempo, t (h)', 'FontSize', fs);
        ylabel(axs, 'Q_s (kg s^{-1})', 'FontSize', fs);
        title(axs, 'Portata solida alla sezione di chiusura, per classe', 'FontSize', fs, 'FontWeight', 'normal');
        if nc == 3
            names = {'fini', 'sabbia', 'ghiaia'};
        else
            names = arrayfun(@(i) sprintf('classe %d', i), 1:nc, 'UniformOutput', false);
        end
        legend(ha, names, ...
            'Location', 'northwest', 'Box', 'off', 'FontSize', fs-2);
    end

    ht = annotation(fig, 'textbox', [0.25 0.945 0.5 0.05], 'String', '', 'EdgeColor', 'none', ...
        'HorizontalAlignment', 'center', 'FontSize', fs+3, 'FontWeight', 'bold');

    % ------------------------------------------------------------ frames
    v = VideoWriter(outfile, 'MPEG-4');
    v.FrameRate = o.fps;
    v.Quality = 90;
    open(v);
    frames = 1:o.step:(nt+1);
    sz = [];
    fprintf('dhm_video: %d frame, %d link', numel(frames), numel(L));
    for kf = 1:numel(frames)
        k = frames(kf);
        update_map(hQ, Ql(k, ids), cmapQ, limQ, grey, o.wmax);
        if has_sed
            update_map(hS, Qsl(k, ids), cmapQs, limQs, grey, o.wmax);
            set(mS, 'XData', [th(k) th(k)]);
            set(dS, 'XData', th(k)*ones(1, nc), 'YData', Qs_cum(k,:));
        end
        set(mQ, 'XData', [th(k) th(k)]);
        set(dQ, 'XData', th(k), 'YData', Qout(k));
        if isnat(o.start)
            set(ht, 'String', sprintf('t = %5.1f h', th(k)));
        else
            tc = o.start + hours(th(k));
            set(ht, 'String', sprintf('%s   (t = %.1f h)', char(tc, 'dd/MM/yyyy HH:mm'), th(k)));
        end
        drawnow;
        img = grab(fig, o.scale);
        if isempty(sz)
            sz = 2*floor([size(img,1) size(img,2)]/2);   % even size, constant for all the frames
        end
        img = fit_size(img, sz);
        writeVideo(v, img);
        if mod(kf, 40) == 0
            fprintf('.');
        end
    end
    close(v);
    close(fig);
    fprintf('\n---> video salvato: %s\n', outfile);
end

% ========================================================================
% local functions
% ========================================================================

function h = setup_map(ax, L, xl, yl, cmap, lim, grey, fs, cblabel, B)
    hold(ax, 'on');
    n = numel(L);
    if ~isempty(B)
        image(ax, 'XData', B.x, 'YData', B.y, 'CData', B.img);
        for i = 1:numel(B.outline)
            line(ax, B.outline{i}(:,1), B.outline{i}(:,2), 'Color', [0 0 0], 'LineWidth', 2.6);
        end
        for i = 1:numel(B.outline)
            line(ax, B.outline{i}(:,1), B.outline{i}(:,2), 'Color', [1 1 1], 'LineWidth', 1.3);
        end
    end
    h.u = gobjects(0, 1);
    if ~isempty(B)
        % dark halo under the coloured links
        h.u = gobjects(n, 1);
        for i = 1:n
            h.u(i) = line(ax, L{i}(:,1), L{i}(:,2), 'Color', [0.05 0.05 0.10], 'LineWidth', 1, 'Visible', 'off');
        end
    end
    h.c = gobjects(n, 1);
    for i = 1:n
        h.c(i) = line(ax, L{i}(:,1), L{i}(:,2), 'Color', grey, 'LineWidth', 0.6);
    end
    set(ax, 'XTick', [], 'YTick', [], 'Box', 'on', 'FontSize', fs, 'LineWidth', 1, 'YDir', 'normal', 'Layer', 'top');
    colormap(ax, cmap);
    clim(ax, lim);
    cb = colorbar(ax, 'Location', 'eastoutside');
    tk = ceil(lim(1)):floor(lim(2));
    if numel(tk) < 2
        tk = lim;
    end
    cb.Ticks = tk;
    cb.TickLabels = arrayfun(@(x) num2str(10^x, '%g'), tk, 'UniformOutput', false);
    cb.Label.String = cblabel;
    cb.FontSize = fs-1;
    % limits with the same aspect ratio of the axes box, so that the map fills it
    drawnow;
    pp = getpixelposition(ax);
    r = pp(3)/pp(4);
    if diff(xl)/diff(yl) < r
        xl = mean(xl) + 0.5*r*diff(yl)*[-1 1];
    else
        yl = mean(yl) + 0.5*diff(xl)/r*[-1 1];
    end
    set(ax, 'DataAspectRatio', [1 1 1], 'XLim', xl, 'YLim', yl);
end

function update_map(h, val, cmap, lim, grey, wmax)
    n = size(cmap, 1);
    halo = ~isempty(h.u);
    xmax = 10^lim(2);
    for i = 1:numel(h.c)
        x = val(i);
        if x <= 10^lim(1)
            set(h.c(i), 'Color', grey, 'LineWidth', 0.6);
            if halo, set(h.u(i), 'Visible', 'off'); end
        else
            f = min(max((log10(x) - lim(1))/(lim(2) - lim(1)), 0), 1);
            w = link_width(x, xmax, wmax);
            set(h.c(i), 'Color', cmap(1 + round(f*(n-1)), :), 'LineWidth', w);
            if halo, set(h.u(i), 'LineWidth', w + 1.6, 'Visible', 'on'); end
        end
    end
end

function w = link_width(x, xmax, wmax)
    % width proportional to the square root of the value: the swelling is evident
    w = 0.8 + (wmax - 0.8)*sqrt(min(x/xmax, 1));
end

function width_legend(fig, ax, cmap, lim, wmax, label, fs, dark)
    % small box in the lower right corner of the map: sample lines with the width
    % (and colour) of some round values
    xmax = 10^lim(2);
    m = 10^floor(log10(xmax));
    top = m*max([1 2 5].*([1 2 5]*m <= xmax));
    vals = unique([10.^(ceil(lim(1)+0.3):floor(log10(top))), top]);
    vals = vals(max(1, end-3):end);
    nv = numel(vals);
    drawnow;
    ap = get(ax, 'Position');
    lw = 0.30*ap(3);
    lh = (0.085 + 0.075*nv)*ap(4);
    al = axes('Parent', fig, 'Position', [ap(1)+0.988*ap(3)-lw, ap(2)+0.02*ap(4), lw, lh]);
    hold(al, 'on');
    n = size(cmap, 1);
    for i = 1:nv
        f = min(max((log10(vals(i)) - lim(1))/(lim(2) - lim(1)), 0), 1);
        w = link_width(vals(i), xmax, wmax);
        y = nv - i + 0.5;
        if dark
            plot(al, [0.08 0.42], [y y], '-', 'Color', [0.05 0.05 0.10], 'LineWidth', w + 1.6);
        end
        plot(al, [0.08 0.42], [y y], '-', 'Color', cmap(1 + round(f*(n-1)), :), 'LineWidth', w);
        text(al, 0.52, y, num2str(vals(i), '%g'), 'FontSize', fs-2, 'VerticalAlignment', 'middle');
    end
    text(al, 0.5, nv + 0.45, label, 'FontSize', fs-2, 'HorizontalAlignment', 'center', 'VerticalAlignment', 'middle');
    bg = [1 1 1];
    if dark, bg = [0.80 0.80 0.80]; end
    set(al, 'XLim', [0 1], 'YLim', [0 nv + 0.95], 'XTick', [], 'YTick', [], 'Box', 'on', 'Color', bg, 'LineWidth', 0.8);
end

function B = load_basemap(fname)
    % PNG of dhm_basemap.py: RGB = satellite image, alpha = basin mask
    [img, ~, al] = imread(fname);
    ext = sscanf(fileread([fname '.txt']), '%f');          % xmin xmax ymin ymax
    k = max(1, floor(size(img, 2)/1800));                  % block mean, to keep the frames light
    ny = k*floor(size(img, 1)/k);
    nx = k*floor(size(img, 2)/k);
    dxp = (ext(2) - ext(1))/size(img, 2);
    dyp = (ext(4) - ext(3))/size(img, 1);
    img = blockmean(double(img(1:ny, 1:nx, :)), k);
    if isempty(al)
        a = ones(size(img, 1), size(img, 2));
    else
        a = blockmean(double(al(1:ny, 1:nx)) > 127, k);
    end
    % outside the basin the image is faded towards white
    img = img.*a + (0.62*255 + 0.38*img).*(1 - a);
    % rows from south to north
    img = flipud(img);
    a = flipud(a);
    xv = ext(1) + ((1:size(a, 2)) - 0.5)*k*dxp;
    yv = ext(4) - ny*dyp + ((1:size(a, 1)) - 0.5)*k*dyp;
    B.img = uint8(img);
    B.x = xv([1 end]);
    B.y = yv([1 end]);
    % divide = contour of the mask (the small isolated pieces are dropped)
    C = contourc(xv, yv, a, [0.5 0.5]);
    B.outline = {};
    i = 1;
    npmax = 0;
    while i < size(C, 2)
        np = C(2, i);
        B.outline{end+1} = C(:, i+1:i+np)'; %#ok<AGROW>
        npmax = max(npmax, np);
        i = i + np + 1;
    end
    keep = cellfun(@(c) size(c, 1) >= 0.05*npmax, B.outline);
    B.outline = B.outline(keep);
    in = a > 0.5;
    cx = xv(any(in, 1));
    cy = yv(any(in, 2));
    B.bbox = [min(cx) max(cx) min(cy) max(cy)];
end

function out = blockmean(a, k)
    if k == 1
        out = a;
        return
    end
    [r, c, b] = size(a);
    out = reshape(mean(mean(reshape(a, k, r/k, k, c/k, b), 1), 3), r/k, c/k, b);
end

function img = grab(fig, scale)
    if scale ~= 1
        img = print(fig, '-RGBImage', sprintf('-r%d', round(96*scale)));
        return
    end
    try
        fr = getframe(fig);
        img = fr.cdata;
    catch
        img = print(fig, '-RGBImage', '-r96');
    end
end

function img = fit_size(img, sz)
    % crop or pad (white) to the size sz = [rows cols]
    out = 255*ones(sz(1), sz(2), 3, 'uint8');
    r = min(sz(1), size(img,1));
    c = min(sz(2), size(img,2));
    out(1:r, 1:c, :) = img(1:r, 1:c, :);
    img = out;
end

function cm = interp_map(base, n)
    x = linspace(1, n, size(base, 1));
    xi = 1:n;
    cm = [interp1(x, base(:,1), xi)', interp1(x, base(:,2), xi)', interp1(x, base(:,3), xi)'];
end

function v = get_val(txt, label)
    lines = regexp(txt, '\r?\n', 'split');
    for i = 1:numel(lines)
        s = strtrim(lines{i});
        if startsWith(s, label) && contains(s, '=')
            parts = strsplit(s, '=');
            v = str2double(strtrim(parts{end}));
            if ~isnan(v)
                return
            end
        end
    end
    error('dhm_video: "%s" non trovato in input_dhm.dat', label);
end

function n = first_int64(fname)
    fid = fopen(fname, 'r', 'ieee-le');
    if fid < 0, error('File %s non trovato!', fname); end
    n = fread(fid, 1, 'int64');
    fclose(fid);
end

function L = read_shp_lines(fname)
    % minimal reader of a polyline shapefile (types 3, 13, 23): cell array of [x y]
    fid = fopen(fname, 'r', 'ieee-be');
    if fid < 0, error('File %s non trovato!', fname); end
    fseek(fid, 24, 'bof');
    flen = fread(fid, 1, 'int32')*2;
    fclose(fid);
    fid = fopen(fname, 'r', 'ieee-le');
    fseek(fid, 100, 'bof');
    L = {};
    while ftell(fid) < flen
        hdr = fread(fid, 2, 'int32', 0, 'ieee-be');       % record number, content length (16 bit words)
        if numel(hdr) < 2, break; end
        pos = ftell(fid);
        st = fread(fid, 1, 'int32');
        xy = zeros(0, 2);
        if st == 3 || st == 13 || st == 23
            fread(fid, 4, 'double');
            np = fread(fid, 1, 'int32');
            npt = fread(fid, 1, 'int32');
            parts = fread(fid, np, 'int32');
            pts = fread(fid, [2 npt], 'double')';
            parts = [parts(:); npt];
            for j = 1:np
                seg = pts(parts(j)+1:parts(j+1), :);
                if j > 1
                    xy = [xy; NaN NaN]; %#ok<AGROW>
                end
                xy = [xy; seg]; %#ok<AGROW>
            end
        end
        L{end+1} = xy; %#ok<AGROW>
        fseek(fid, pos + hdr(2)*2, 'bof');
    end
    fclose(fid);
end

function col = read_dbf_column(fname, name)
    % numeric column of a dBase file; [] if the file or the field is missing
    col = [];
    fid = fopen(fname, 'r', 'ieee-le');
    if fid < 0, return; end
    fseek(fid, 4, 'bof');
    nrec = fread(fid, 1, 'uint32');
    hlen = fread(fid, 1, 'uint16');
    rlen = fread(fid, 1, 'uint16');
    nf = floor((hlen - 33)/32);
    off = 1;
    found = false;
    for i = 1:nf
        fseek(fid, 32*i, 'bof');
        fn = deblank(char(fread(fid, 11, 'uint8')'));
        fn = strtrim(fn(fn ~= 0));
        fseek(fid, 32*i + 16, 'bof');
        flen = fread(fid, 1, 'uint8');
        if strcmpi(fn, name)
            found = true;
            break
        end
        off = off + flen;
    end
    if found
        col = zeros(1, nrec);
        for r = 1:nrec
            fseek(fid, hlen + (r-1)*rlen + off, 'bof');
            col(r) = str2double(strtrim(char(fread(fid, flen, 'uint8')')));
        end
        if any(isnan(col))
            col = [];
        end
    end
    fclose(fid);
end
