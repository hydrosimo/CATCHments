% ========================================================================
%                   DHM sediment results - plots and tables
% ========================================================================
%
%  sed_plot(file_path, file_input)
%  sed_plot(file_path, file_input, 'outlet', id_node)
%
%  Uses read_sed.m. Figures are saved as vector PDF in <file_path>/fig/sed
%  and a summary is written in <file_path>/fig/sed/sed_outlet.csv.
%
% ========================================================================

function sed_plot(file_path, file_input, varargin)

    S = read_sed(file_path, file_input, varargin{:});

    out_dir = fullfile(file_path, 'fig', 'sed');
    if ~exist(out_dir, 'dir')
        mkdir(out_dir)
    end

    fs = 14;     % font size
    lw = 1.5;    % line width
    th = S.t/3600;                   % time, h
    nc = S.nc;
    cmap = [0.80 0.60 0.30; 0.95 0.80 0.20; 0.40 0.40 0.40; 0.20 0.50 0.70; 0.60 0.30 0.60];
    cmap = cmap(mod(0:nc-1, size(cmap,1))+1, :);
    leg = arrayfun(@(i) sprintf('class %d', i), 1:nc, 'UniformOutput', false);

    Qs_tot = sum(S.out_Qs, 2);       % kg/s
    cum_tot = sum(S.out_cum, 2);     % t

    % ---------------------------------------------------------------
    % Figure 1: discharge and sediment flux at the outlet
    % ---------------------------------------------------------------
    f1 = figure('Name', 'Outlet: discharge and sediment flux');

    subplot(2,1,1)
    plot(th, S.out_Q, '-', 'LineWidth', 1.25*lw, 'Color', [0.1 0.3 0.8]);
    set(gca, 'XLim', [0 max(th)], 'FontSize', fs, 'LineWidth', lw)
    ylabel('Q (m^{3} s^{-1})', 'FontSize', fs)

    subplot(2,1,2)
    area(th, S.out_Qs, 'LineStyle', 'none');
    colororder(cmap)
    set(gca, 'XLim', [0 max(th)], 'FontSize', fs, 'LineWidth', lw)
    xlabel('time, t (h)', 'FontSize', fs)
    ylabel('Q_s (kg s^{-1})', 'FontSize', fs)
    legend(leg, 'Location', 'northeast', 'Box', 'on')

    print(f1, fullfile(out_dir, 'outlet_Q_Qs.pdf'), '-vector', '-dpdf', '-r600')

    % ---------------------------------------------------------------
    % Figure 2: cumulative export and sediment concentration
    % ---------------------------------------------------------------
    f2 = figure('Name', 'Outlet: cumulative export and concentration');

    subplot(2,1,1)
    area(th, S.out_cum, 'LineStyle', 'none');
    colororder(cmap)
    set(gca, 'XLim', [0 max(th)], 'FontSize', fs, 'LineWidth', lw)
    ylabel('cumulative export (t)', 'FontSize', fs)
    legend(leg, 'Location', 'northwest', 'Box', 'on')

    subplot(2,1,2)
    Cs = zeros(size(Qs_tot));
    ok = S.out_Q > 1e-3;
    Cs(ok) = Qs_tot(ok)./S.out_Q(ok);       % kg/m3 = g/L
    plot(th, Cs, '-', 'LineWidth', 1.25*lw, 'Color', [0.5 0.3 0.1]);
    set(gca, 'XLim', [0 max(th)], 'FontSize', fs, 'LineWidth', lw)
    xlabel('time, t (h)', 'FontSize', fs)
    ylabel('C_s (g L^{-1})', 'FontSize', fs)

    print(f2, fullfile(out_dir, 'outlet_cumulative_Cs.pdf'), '-vector', '-dpdf', '-r600')

    % ---------------------------------------------------------------
    % Figure 3: per link, MUSLE yield and net bed change
    % ---------------------------------------------------------------
    if isfield(S, 'link_tab')
        T = S.link_tab;
        ini = T{:, startsWith(T.Properties.VariableNames, 'bed_ini')};
        fin = T{:, startsWith(T.Properties.VariableNames, 'bed_end')};
        dbed = (sum(fin,2) - sum(ini,2))/1000;        % t, >0 deposition, <0 erosion
        f3 = figure('Name', 'Links: yield and bed change');

        subplot(2,1,1)
        bar(T.id_link, T.Y_musle_t, 1.0, 'FaceColor', [0.7 0.5 0.3], 'EdgeColor', 'none');
        set(gca, 'FontSize', fs, 'LineWidth', lw)
        xlabel('link id', 'FontSize', fs)
        ylabel('MUSLE yield (t)', 'FontSize', fs)

        subplot(2,1,2)
        bar(T.id_link, dbed, 1.0, 'FaceColor', [0.3 0.5 0.7], 'EdgeColor', 'none');
        set(gca, 'FontSize', fs, 'LineWidth', lw)
        xlabel('link id', 'FontSize', fs)
        ylabel('net bed change (t)', 'FontSize', fs)

        print(f3, fullfile(out_dir, 'links_yield_bed.pdf'), '-vector', '-dpdf', '-r600')
    end

    % ---------------------------------------------------------------
    % Summary table at the outlet
    % ---------------------------------------------------------------
    peakQs = max(Qs_tot);
    [~, ipk] = max(Qs_tot);
    fprintf('\nOutlet node index = %d\n', S.id_out);
    fprintf('  peak Q   = %10.2f m3/s\n', max(S.out_Q));
    fprintf('  peak Qs  = %10.2f kg/s at t = %.2f h\n', peakQs, th(ipk));
    fprintf('  total export = %.1f t\n', cum_tot(end));
    for i = 1:nc
        fprintf('    class %d: %10.1f t (%.1f %%)\n', i, S.out_cum(end,i), ...
            100*S.out_cum(end,i)/max(cum_tot(end), eps));
    end
    if isfield(S, 'link_tab')
        fprintf('  hillslope yield (links) = %.1f t\n', sum(S.link_tab.Y_musle_t));
    end
    if isfield(S, 'node_tab')
        fprintf('  hillslope yield (nodes) = %.1f t\n', sum(S.node_tab.Y_musle_t));
    end
    if isfield(S, 'link_tab') && isfield(S, 'node_tab')
        Ytot = sum(S.link_tab.Y_musle_t) + sum(S.node_tab.Y_musle_t);
        fprintf('  sediment delivery ratio (export / yield) = %.3f\n', cum_tot(end)/max(Ytot, eps));
    end

    T = array2table([th(:) S.out_Q(:) S.out_Qs], 'VariableNames', ...
        [{'t_h', 'Q_m3s'}, arrayfun(@(i) sprintf('Qs_c%d_kgs', i), 1:nc, 'UniformOutput', false)]);
    writetable(T, fullfile(out_dir, 'sed_outlet.csv'));
end
