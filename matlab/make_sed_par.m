% ========================================================================
% function: MUSLE factors per node / link from soil and land use maps
% ========================================================================
%
%  make_sed_par(zonal_csv, soil_csv, landuse_csv, out_csv)
%  make_sed_par(..., 'default_len', 100, 'cfrg', 1)
%
%  Builds the file read by sf_sed (sed_par_link.csv or sed_par_node.csv):
%      id,K,LS,C,P
%
%  zonal_csv   one row per node/link, from QGIS "Zonal statistics" /
%              "Zonal histogram" on the hillslope area of the element:
%                id         id_node or id_link
%                soil       soil class code (majority)
%                landuse    land use class code (majority)
%                slope_pct  mean hillslope slope (%)
%                slope_len  [optional] hillslope slope length (m)
%  soil_csv    soil,K            K in the same units of K_usle of input_sed.dat
%  landuse_csv landuse,C,P       C cover factor (-), P support practice (-);
%                                 P column optional (default 1)
%  out_csv     output file name
%
%  LS: RUSLE (McCool et al.), with lambda = slope_len (or default_len).
%
%  Elements whose soil or land use code is not in the lookup tables are
%  skipped (a warning lists them): sf_sed keeps the uniform values for them.
%
% ========================================================================

function make_sed_par(zonal_csv, soil_csv, landuse_csv, out_csv, varargin)

    p = inputParser;
    addParameter(p, 'default_len', 100);
    parse(p, varargin{:});
    lam_def = p.Results.default_len;

    Z  = readtable(zonal_csv);
    Ks = readtable(soil_csv);
    Cl = readtable(landuse_csv);

    need = {'id', 'soil', 'landuse', 'slope_pct'};
    for i = 1:numel(need)
        if ~ismember(need{i}, Z.Properties.VariableNames)
            error('zonal_csv: manca la colonna "%s"', need{i});
        end
    end
    if ismember('slope_len', Z.Properties.VariableNames)
        lam = Z.slope_len;
        lam(isnan(lam) | lam <= 0) = lam_def;
    else
        lam = lam_def*ones(height(Z), 1);
    end

    [okS, iS] = ismember(Z.soil, Ks.soil);
    [okC, iC] = ismember(Z.landuse, Cl.landuse);
    ok = okS & okC;

    if any(~ok)
        fprintf('make_sed_par: %d elementi senza corrispondenza nei lookup (id): %s\n', ...
            sum(~ok), mat2str(Z.id(~ok)'));
    end

    K = nan(height(Z), 1);
    C = nan(height(Z), 1);
    P = ones(height(Z), 1);
    K(ok) = Ks.K(iS(ok));
    C(ok) = Cl.C(iC(ok));
    if ismember('P', Cl.Properties.VariableNames)
        P(ok) = Cl.P(iC(ok));
    end

    LS = rusle_ls(Z.slope_pct, lam);

    T = table(Z.id, K, LS, C, P, 'VariableNames', {'id', 'K', 'LS', 'C', 'P'});
    T = T(ok, :);
    writetable(T, out_csv);

    fprintf('make_sed_par: scritti %d elementi in %s\n', height(T), out_csv);
    fprintf('  K  : %.3f - %.3f\n', min(T.K), max(T.K));
    fprintf('  LS : %.3f - %.3f\n', min(T.LS), max(T.LS));
    fprintf('  C  : %.3f - %.3f\n', min(T.C), max(T.C));
end

function LS = rusle_ls(slope_pct, lam)
    % slope in %, lambda in m
    s = slope_pct/100;
    theta = atan(s);
    st = sin(theta);
    beta = (st/0.0896)./(3*st.^0.8 + 0.56);
    m = beta./(1 + beta);
    L = (lam/22.13).^m;
    S = zeros(size(st));
    low = s < 0.09;
    S(low)  = 10.8*st(low) + 0.03;
    S(~low) = 16.8*st(~low) - 0.50;
    S = max(S, 0.05);
    LS = L.*S;
end
