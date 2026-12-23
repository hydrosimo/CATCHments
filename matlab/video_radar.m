folder = 'E:\marche-ctp-2024\video_radar\meteo_2022\P_a\asc'; 
outputVideo = VideoWriter('radar-2024-rallentato.mp4', 'MPEG-4');
outputVideo.FrameRate = 1;
open(outputVideo);
minValue = 0;
maxValue = 0.03;
nodata_value = 9999;
rasterFiles = dir(fullfile(folder, '*.asc'));

% for i = 1:length(rasterFiles)-1
for i = 180:228

    fprintf(1,'%4d\n',i)

    rasterPath = fullfile(folder, rasterFiles(i).name);
    fileID = fopen(rasterPath, 'r');
    header = textscan(fileID, '%s %f', 6);
    ncols = header{2}(1);
    nrows = header{2}(2);
    xllcorner = header{2}(3);
    yllcorner = header{2}(4);
    cellsize = header{2}(5);
    
    rasterData = fscanf(fileID, '%f', [ncols, nrows])';
    fclose(fileID);
    rasterData(rasterData == nodata_value) = NaN;
    rasterData = max(min(rasterData, maxValue), minValue);
    
    xmin = xllcorner;
    xmax = xmin + (ncols - 1) * cellsize;
    ymin = yllcorner;
    ymax = ymin + (nrows - 1) * cellsize;
    x = linspace(xmin, xmax, ncols); 
    y = linspace(ymin, ymax, nrows); 
    x_zoom = [xmin + 10000, xmax - 10000];
    y_zoom = [ymin + 10000, ymax - 10000];

    n_colori = 256;
    customMap = zeros(n_colori, 3);
    % Definizione dei colori chiave per la sfumatura (bianco → azzurro → verde → giallo → arancione → rosso)
    colori_base = [1 1 1;   % Bianco
                   0 0.6 1; % Azzurro
                   0 1 0;   % Verde
                   1 1 0;   % Giallo
                   1 0.5 0; % Arancione
                   1 0 0];  % Rosso
    % Creazione della colormap interpolando tra i colori chiave
    xx = linspace(1, n_colori, size(colori_base, 1)); 
    xxi = linspace(1, n_colori, n_colori); 
    customMap(:,1) = interp1(xx, colori_base(:,1), xxi); % Rosso
    customMap(:,2) = interp1(xx, colori_base(:,2), xxi); % Verde
    customMap(:,3) = interp1(xx, colori_base(:,3), xxi); % Blu

    % Crea la figura e definisci la posizione dei subplot
    fig = figure('Visible', 'off', 'Position', [100, 100, 800, 1200]);
    set(fig, 'Renderer', 'painters');


    % Define subplot positions with increased spacing
    subplot_spacing = 0.1; % Adjust this value to control spacing
    histogram_height = 0.2;
    map_height = 0.6;
    bottom_margin = 0.1; % Space below the map
    top_margin = 1 - histogram_height - map_height - bottom_margin - subplot_spacing;
    offset = 0.065;
    ax1 = axes(fig, 'Position', [0.13, bottom_margin + map_height + subplot_spacing + top_margin - offset, 0.8, histogram_height]); % Histogram position
    % Sottosezione per l'istogramma - link 100 
    ietogrammaFile = 'ietogram.dat';
    ietodata = load(ietogrammaFile);
    % time = 1:288; % TUTTA SIMULAZIONE
    time = 180:228;
    % rain = ietodata(1:end-1)*3600; % TUTTA SIMULAZIONE
    rain = ietodata(180:228)*3600;
    bar(ax1, time, rain, 'FaceColor', 'c', 'Barwidth', 1);
    % title(ax1, '15 Settembre 2022')
    xlabel(ax1, 'tempo, t (hh:mm)');
    ylabel(ax1, 'intensità, i (mm h^{-1})');
    grid(ax1, 'on');
    % xlim([0, max(time)]); % TUTTA SIMULAZIONE
    xlim([180-0.5, max(time)-0.5]);
    % ylim([0, round(max(rain))]); 
    ylim([0, 150]);
    % xticks = 6:12:time(length(time)-6); % tick ogni mezz'ora
    % xticks = 0:12*6:time(length(time)); % tick in testa all'ora TUTTA SIMULAZIONE
    xticks = 180-0.5:12:228-0.5; % tick in testa all'ora PARTE DI SIMULAZIONE
    yticks = 0:30:150; 
    % set(ax1, 'XMinorTick','on','YMinorTick','on');
    set(ax1, 'XTick', xticks, 'FontSize', 14);
    set(ax1, 'YMinorTick','on');
    % set(ax1, 'XTickLabel', {'0:00', '06:00', '12:00', '18:00', '24:00'});  % TUTTA SIMULAZIONE
    set(ax1, 'XTickLabel', {'15:00', '16:00', '17:00', '18:00', '19:00'});
    set(ax1, 'YTick', yticks, 'FontSize', 14);
    set(ax1, 'YTickLabel', {'0', '30', '60', '90', '120', '150'});
    set(ax1,'FontSize',14,'Ticklength',[0.015 0.00],'LineWidth',1,'Layer','top');
    box(ax1, 'on');

    hold(ax1, 'on');
    ylims = ylim(ax1);  % prendo i limiti Y per l'altezza delle tacche
    minorTickHeight = diff(ylims) * 0.025;  % altezza proporzionale
    for ii = 1:length(xticks)-1
        a = xticks(ii);
        b = xticks(ii+1);
        minor = linspace(a, b, 13);  % 12 suddivisioni ⇒ 11 minor tick
        minor = minor(2:end-1);  % tolgo i major tick
        for xx = minor
            line(ax1, [xx xx], [ylims(1), ylims(1)+minorTickHeight], ...
                'Color', [0 0 0], 'LineWidth', 0.5);
        end
        for xxx = minor
            line(ax1, [xxx xxx], [ylims(2), ylims(2)-minorTickHeight], ...
                'Color', [0 0 0], 'LineWidth', 0.5);
        end
    end

    jj=i-180+1; % SOLO SE PARTE DI SIMULAZIONE
    % Aggiungi la barra rossa
    hLine = line(ax1, [time(jj), time(jj)], ylim(ax1), 'Color', 'r', 'LineWidth', 5);

    ax2 = axes(fig, 'Position', [0.13, bottom_margin - offset, 0.8, map_height]); % Map position
    rasterData_plot = rasterData*3600;
    rasterData_plot(isnan(rasterData)) = -Inf;
    h = pcolor(ax2, x, y, flipud(rasterData));
    h.FaceAlpha = 0.75; % 0 è completamente trasparente, 1 è opaco
    shading(ax2, 'interp');
    colormap(ax2, customMap);
    
    % Modifiche alla colorbar
    cbar = colorbar(ax2, 'Location', 'southoutside');
    cbar.Ticks = linspace(0,0.03,6);  
    cbar.TickLabels = {'0', '20', '40', '60', '80', '100'};
    cbar.Label.String = 'intensità di precipitazione, i (mm h^{-1})';
    cbar.TickLength = 0.015; 
    cbar.Box = 'on';  
    cbar.LineWidth = 1; 
    cbar.FontSize = 14; % Aumenta la dimensione del font della colorbar
    cbar.Label.FontSize = 14; % Aumenta la dimensione del font dell'etichetta della colorbar

    caxis([minValue, maxValue]);
    set(ax2,'XMinorTick','off','YMinorTick','off');
    set(ax2,'FontSize',14,'Ticklength',[0.015 0.00],'LineWidth',1,'Layer','top');
    
    hold(ax2,'on');
    shapeData0 = shaperead('gmu_vector.shp'); 
    h0 = mapshow(ax2, shapeData0, 'FaceColor', 'none', 'EdgeColor', [0.45, 0.45, 0.45], LineWidth=0.1); 
    set(h0, 'DisplayName', 'Griglia GMU');
    
    shapeData1 = shaperead('E:\marche-ctp-2024\hecras\Features\basin.shp'); 
    h1 = mapshow(ax2, shapeData1, 'FaceColor', 'none', 'EdgeColor', 'k', LineWidth=0.35); 
    set(h1, 'DisplayName', 'Bacino');
    
    shapeData2 = shaperead('E:\marche-ctp-2024\hecras\Features\reticolo-nd.shp'); 
    h2 = mapshow(ax2, shapeData2, 'Color', 'b', 'LineWidth', 0.5);
    set(h2, 'DisplayName', 'Reticolo idrico');
    
    shapeData4 = shaperead('E:\marche-ctp-2024\hecras\Features\centri-abitati.shp'); 
    h4 = mapshow(ax2, shapeData4, 'FaceColor', [0.85, 0.85, 0.85], 'EdgeColor', 'k', LineWidth=0.25);
    set(h4, 'DisplayName', 'Centri abitati');
    
    shapeData5 = shaperead('E:\marche-ctp-2024\hecras\Features\pluviometri.shp'); 
    h5 = geoshow(ax2, shapeData5, 'DisplayType', 'point', 'Marker', 's', 'MarkerFaceColor', 'g', 'MarkerEdgeColor', 'k',  'MarkerSize', 12);
    set(h5, 'DisplayName', 'Pluviometri');

    % Estrai le coordinate del n-esimo elemento
    idx = 100;
    if length(shapeData2) >= idx
        x_point = mean(shapeData2(idx).X, 'omitnan');
        y_point = mean(shapeData2(idx).Y, 'omitnan');
    
        % Aggiungi un punto rosso
        hold(ax2, 'on');
        h6 = plot(ax2, x_point, y_point, 'ro', 'MarkerSize', 12, 'MarkerFaceColor', 'r', 'MarkerEdgeColor', 'k');
        hold(ax2, 'off');
    else
        warning('Il file shp non ha abbastanza elementi.');
    end

    xlim(ax2, x_zoom);
    ylim(ax2, y_zoom);

    num_ticks = 3;
    xticks = linspace(x_zoom(1) + diff(x_zoom)/5, x_zoom(2) - diff(x_zoom)/5, num_ticks);
    yticks = linspace(y_zoom(1) + diff(y_zoom)/5, y_zoom(2) - diff(y_zoom)/5, num_ticks);
    set(ax2, 'XTick', xticks, 'YTick', yticks);
    
    utmZone = 33; 
    lat_labels = cell(1, length(xticks));
    lon_labels = cell(1, length(yticks));
    for k = 1:length(xticks)
        [lat, lon] = utm2ll(xticks(k), yticks(k), utmZone);
        lat_labels{k} = deg2dms(lat);
        lon_labels{k} = deg2dms(lon);
    end
    lat_labels = cellfun(@(x) [x, ' ', 'N'], lat_labels, 'UniformOutput', false);
    lon_labels = cellfun(@(y) [y, ' ', 'E'], lon_labels, 'UniformOutput', false);
    set(ax2, 'YTickLabel', lat_labels, 'XTickLabel', lon_labels);
    ytickangle(90);

    [lat, lon] = utm2ll(x_point, y_point, utmZone);
    lat_labels_x = deg2dms(lat);
    lon_labels_y = deg2dms(lon);
    % lat_labels_x = cellfun(@(x) [x, ' ', 'N'], lat_labels_x, 'UniformOutput', false);
    % lon_labels_y = cellfun(@(y) [y, ' ', 'E'], lon_labels_y, 'UniformOutput', false);
    titolo1 = ['15 Settembre 2022'];
    titolo2 = "(" + lat_labels_x + ", " + lon_labels_y + ")"; 
    % titolo2 = ['X, Y: ', num2str(x_point), ', ', num2str(y_point)];
    [t,s] = title(ax1, titolo1,titolo2) ;
    
    lgd = legend([h1, h2, h4, h5, h6], 'bacino idrografico', 'reticolo idrografico', 'centro abitato', 'stazione pluviometrica', 'massima intensità di pioggia', 'Location', 'northwest'); 
    lgd.Box = 'off';  % opzionale: mostra il bordo
    lgd.Color = 'none';

    % Ridimensiona la figura *prima* di catturare il frame
    fig.Position = [100, 100, 800, 1200]; % Figura più larga

    frame = getframe(fig);
    img = frame.cdata;
    [origHeight, origWidth, ~] = size(img);
    aspectRatio = origWidth / origHeight;
    newHeight = 1080;
    newWidth = round(newHeight*aspectRatio);
    img = imresize(img, [newHeight, newWidth]);
    
    writeVideo(outputVideo, img);
    close(fig); % Chiudi la figura
end

close(outputVideo);

function dms = deg2dms(dec)
    d = floor(dec);
    m = floor((dec - d) * 60);
    s = (dec - d - m/60) * 3600;
    dms = sprintf('%d° %d'' %.1f"', d, m, s);
end
