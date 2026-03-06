
function startex()
%% Start the experiment 
%% function startex();
%% John Clithero and Jae Joon Lee
%% Created: 28 November 2016
%% Last Edited: 9 February 2017
clear all; 

%Directories%
base_dir = pwd; 
out_dir = fullfile(base_dir,'Data');

%Get the information about the subject 
prompt = {'Subject ID', 'Age', 'Gender', 'Group'};
defaults = {'0', '20', 'M', 'Training 1'};
answer = inputdlg(prompt, 'Experiment', 2, defaults);
[info.subnum info.age info.gender info.group] = deal(answer{:});
subnum = str2num(info.subnum); 

%Save the file 
sname    = [info.subnum '_information.mat']; 
sub_dir = fullfile(out_dir,info.subnum);
if ~exist(sub_dir)
    mkdir(sub_dir);
end
save(fullfile(sub_dir,sname), 'info'); 

%Execute the bonus selection 
food_bonus(subnum); 

%Execute the WTP experiment 
food_wtp(subnum); 

%Execute the 2AFC experiment
food_afc(subnum);

%Execute the Buy experiment 
food_buy(subnum);


end


