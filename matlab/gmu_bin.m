
close all
clear all


%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
%
% THALWEG POINTS
%
%-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-

% 'l' : Little Endian
% 'b' : Big Endian
file_path='C:\path\to\run_folder\thalweg_pnt.bin';
fid = fopen(file_path,'r','ieee-le');
% fid = fopen('stream.bin','r','ieee-be'); % con questo non funziona

% Sembra invece che si ottenga il medesimo risultato sia con acccesso 
% direct o stream

% first line number of elements
n_pt=fread(fid, [1 1], 'int64');
% n_drnet=45;

for cnt_el=1:n_pt

    tw_pt(cnt_el).id_pnt=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).i=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).j=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).Z=fread(fid, [1 1], 'single');
    tw_pt(cnt_el).fldir=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).fldir_ss=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).A_in=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).upl=fread(fid, [1 1], 'single');
    tw_pt(cnt_el).dpl=fread(fid, [1 1], 'single');
    tw_pt(cnt_el).pos_node=fread(fid, [1 1], 'int');
    tw_pt(cnt_el).n_ptin=fread(fid, [1 1], 'int');
    if (tw_pt(cnt_el).n_ptin > 0)
        tw_pt(cnt_el).inflow=fread(fid, [1 tw_pt(cnt_el).n_ptin], 'int');
    end
end


fclose(fid);

% %-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
% %
% % THALWEG NETWORK
% %
% %-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-.-
% 
% % 'l' : Little Endian
% % 'b' : Big Endian
% fid = fopen('thalweg_net.bin','r','ieee-le');
% % fid = fopen('stream.bin','r','ieee-be'); % con questo non funziona
% 
% % Sembra invece che si ottenga il medesimo risultato sia con acccesso 
% % direct o stream
% 
% % first line number of elements
% n_drnet=fread(fid, [1 1], 'int64');
% % n_drnet=45;
% 
% for cnt_el=1:n_drnet
% 
%     dr_net(cnt_el).id_ch=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).nel=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).id_start_pt=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).id_end_pt=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).length=fread(fid, [1 1], 'single');
%     dr_net(cnt_el).id_ch_out=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).id_ch_main=fread(fid, [1 1], 'int');
%     % dr_net(cnt_el).n_jun=fread(fid, [1 1], 'int');
%     % for cnt_jun=1,dr_net(cnt_el).n_jun
%     %     dr_net(cnt_el).id_in(cnt_jun)=fread(fid, [1 1], 'int');        
%     % end
%     % if (dr_net(cnt_el).n_jun == 0) 
%     %     dr_net(cnt_el).n_jun=1;
%     % end
%     % dr_net(cnt_el).id_in=fread(fid, [1 dr_net(cnt_el).n_jun], 'int');
%     % dr_net(cnt_el).n_path=fread(fid, [1 1], 'int');
%     % dr_net(cnt_el).id_path=fread(fid, [1 dr_net(cnt_el).n_path], 'int');
%     % dr_net(cnt_el).id_endo=fread(fid, [1 1], 'int');
%     % dr_net(cnt_el).sso=fread(fid, [1 1], 'int');
%     % dr_net(cnt_el).hso=fread(fid, [1 1], 'int');
%     dr_net(cnt_el).A_out=fread(fid, [1 1], 'single');
% 
% end
% 
% 
% fclose(fid);
