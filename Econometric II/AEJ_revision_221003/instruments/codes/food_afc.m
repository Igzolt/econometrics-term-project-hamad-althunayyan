function food_afc(subnum);
%% Food AFC
%% function food_afc(subnum);
%% John Clithero and Jae Joon Lee 
%% Last Edited: 17 February 2017

%%%Directories%%%
%base_dir = start_dir; %from input at start, where scripts and images are located
base_dir = pwd; 
pic_dir = fullfile(base_dir,'Food');
out_dir = fullfile(base_dir,'Data');
bak_dir = fullfile(base_dir,'bak');

%%%Random seed%%%
RandStream.setGlobalStream(RandStream('mt19937ar','seed',sum(100*clock))); %SetDefaultStream didn't work -> use setGlobalStream 

%load data from bonus item selection 
sub = num2str(subnum);
sub_data_dir = fullfile(out_dir,sub);
bonus_data = [ sub '_bonus_food.mat'];
load(fullfile(sub_data_dir,bonus_data));
Data_bonus = Data; 
clear Data Trials; 

%%%Get food pics%%%
stims    = dir([pic_dir filesep 'stim*.jpg']); 
food_original = {};
for i = 1:length(stims);
    food_original{i,1} = stims(i).name;
end;
numFoods  = length(food_original);
foods = food_original; 


%%%Trial structure info%%%
Trials.numTrials = nchoosek(numFoods,2); %2AFC across all trials
Trials.feedback  = 1; %feedback in seconds
Trials.iti      = [0.75 1 1.25 1.5]; %iti in seconds, randomly picks
Trials.food = foods;
combo_id = 1:Trials.numTrials; %different id number for each combo
options = [];
for m = 1:(numFoods-1)
    for n = (m+1):numFoods
        options = [options; m n]; %item numbers, unique for each
    end
end
Trials.options = options;
Trials.item = Shuffle(combo_id); %randomize order of options


%%%Data structure%%%
Data.expdate = [];  % Date and time
Data.starttime = [];  % Experiment start time
Data.finishtime = [];  % Experiment finish time
Data.exptime = [];  % Experiment time
Data.onset_iti = [];  % Onset - fixation cross
Data.rt = [];  % Reaction time

Data.subjectID = num2str(subnum); %input from start ->transform numbers into strings 
sub_dir = fullfile(out_dir,Data.subjectID);
if ~exist(sub_dir)
    mkdir(sub_dir);
end
if ~exist(bak_dir)
    mkdir(bak_dir);
end

% Check subject ID
answer_key = KbName({'y' 'n'});
if exist([sub_dir filesep Data.subjectID '_2afc_food.mat'], 'file');
    display('Results file exists already! Check subject ID.');
    display('To continue press (y); to break press (n)');
    while 1;
        [keyIsDown, secs, keyCode] = KbCheck;
        response = KbName(keyCode);
        if keyIsDown && keyCode(answer_key(1));
            clc;
            break;
        elseif keyIsDown && keyCode(answer_key(2));
            clc;
            return;
        end
    end
end

%%%Keyboard preferences%%%
%%MAKE BUTTON CODES PORTABLE. ALL BUTTON CHANGES SHOULD BE HERE%%
KbName('UnifyKeyNames'); %mostly there for help with escape key
escape_key   = KbName('ESCAPE');
go_key = KbName('SPACE');
R_key(1) = KbName('c'); %%left
R_key(2) = KbName('m'); %%right


%%%Display parameters%%%
%%%Set colors%%%
gray = [150 150 150];
black = [0 0 0];
red = [255 0 0];
blue = [0 0 255];
white = [255 255 255];
yellow = [255 255 0]; 
silver = [192 192 192];

%%%For rating circles%%%
rated_color = red;
unrated_color = blue;
textcolor = white;
%%%Start setting up screen%%%
Screen('CloseAll');
skiptest = 1;
Screen('Preference', 'SkipSyncTests', skiptest);
screenNumber = max(Screen('Screens'));
[window,screenRect] = Screen('OpenWindow', screenNumber); %screenNumber); %screenNumber); %, [0 0 800 600]);
%[window, screenRect] = Screen('OpenWindow', screenNumber);
[centerX, centerY] = RectCenter(screenRect);  % Center of the screen
scale_res = [1.5*screenRect(3)/1280 1.5*screenRect(4)/800]; %scale everything to a resolution (not perfect%

%%%Set fonts%%%
fontSize = floor(20*scale_res(2)); % changed fontsize from 15*scale ->20*scale 
Screen('TextSize', window, fontSize);
Screen('TextFont', window, 'Helvetica'); %options: 'Times New Roman', 'Arial', 'Geneva', 'Helvetica', 'sans-serif'
Screen('TextStyle', window, 1); %options: 0:normal, 1:bold, 2:italic, 4:underline, 8:outline, 32:condense, 64:extend

%%%rating circles%%%
adjustx = (17*scale_res(1)); %was 14 for Arial
adjusty = (34*scale_res(2)); %was 38 for Arial
rateSide = (45*scale_res(1)); %horizontal
fromcenter = (185*scale_res(2)); %vertical -- was 100

%%%Get ready to start experiment%%%
try
    HideCursor; %this bothers Windows computers in SSEL
    %AssertOpenGL;
    %ListenChar(2);
    Screen('FillRect', window, black);
    ifi = Screen('GetFlipInterval', window);
    WaitSecs(.5);
   
    %%%load food images%%%
    for i = 1:numFoods
        food_file(i).name = fullfile(pic_dir,foods{i});
        food_file(i).imdata   = imread(food_file(i).name ,'jpg');
        food_file(i).imagetex = Screen('MakeTexture', window, food_file(i).imdata);
        if isunix
            food_file(i).name_index = max(findstr(food_file(i).name,'/'))+1; %start index for string of name of food image
        else
            food_file(i).name_index = max(findstr(food_file(i).name,'\'))+1; %start index for string of name of food image
        end
    end
    
    %%%dimensions and placement of pictures%%%
    center{1} = [round(0.30*screenRect(3)) round(mean(screenRect([2 4])))]; % Center of left circle
    center{2} = [round(0.70*screenRect(3)) round(mean(screenRect([2 4])))]; % Center of right circle
    s = size(food_file(1).imdata); %all should be the same size;
    ratio = s(2)/s(1);
    image_rect_L = [center{1}(1)-120*ratio*scale_res(1) center{1}(2)-80*scale_res(2) center{1}(1)+80*ratio*scale_res(1) center{1}(2)+120*scale_res(2)];
    image_rect_R = [center{2}(1)-80*ratio*scale_res(1) center{2}(2)-80*scale_res(2) center{2}(1)+120*ratio*scale_res(1) center{2}(2)+120*scale_res(2)];
    
    
    %%%Start message%%%
    %%%Display instructions%%%
    introX = 0.1*screenRect(3);
    introY = 0.27*screenRect(4);
    intro_text{1} = ['Each trial will show two snacks.'];
    intro_text{2} = ['Please pick the one you prefer.'];
    intro_text{3} = ['If you prefer the left item, press "c" on the keyboard.']; % additional explanation 
    intro_text{4} = ['If you prefer the right item, press "m" on the keyboard.']; % additional explanation 
    intro_text{5} = ['Remember to please use both index fingers to respond.'];
    intro_text{6} = ['Before starting this session, we will go over the instructions.'];
    intro_text{7} = ['Please do not press SPACE before the experimenter says you can start.'];
    for i = 1:length(intro_text)
        eval(['Screen(window,''DrawText'',intro_text{i},introX,(introY+((i-1)*2*fontSize)),textcolor);']);
    end
    Screen('Flip', window);
    
    while 1;
        [keyIsDown, secs, keyCode] = KbCheck;
        if keyIsDown && keyCode(go_key); %wait for start key
            break;
        end;
    end;
    
    
    %%Practice loop%%
    
    pracs    = dir([pic_dir filesep 'prac_*.jpg']);
    prac_foods = {};
    for i = 1:length(pracs);
     prac_foods{i,1} = pracs(i).name;
    end; 
    numPracs  = length(prac_foods); 
    Prac.numTrials = nchoosek(numPracs,2);
    Prac.food = prac_foods;
    Prac_id = 1:Prac.numTrials;
    Prac_options = [];
    for m = 1:(numPracs-1)
    for n = (m+1):numPracs
        Prac_options = [Prac_options; m n]; %item numbers, unique for each
    end
    end
    Prac.options = Prac_options;
    Prac.item = Shuffle(Prac_id);
    
        for i = 1:numPracs
        prac_file(i).name = fullfile(pic_dir,prac_foods{i});
        prac_file(i).imdata   = imread(prac_file(i).name ,'jpg');
        prac_file(i).imagetex = Screen('MakeTexture', window, prac_file(i).imdata);
        if isunix
            prac_file(i).name_index = max(findstr(prac_file(i).name,'/'))+1; %start index for string of name of food image
        else
            prac_file(i).name_index = max(findstr(prac_file(i).name,'\'))+1; %start index for string of name of food image
        end
    end
    
    for t = 1:Prac.numTrials;
        
        prac_flag = 0;
        prac_press = 0;
        
        Prac_id = Prac.item(t);
        prac_tmp = Prac.options(Prac_id,:);
        prac_order = Shuffle(prac_tmp); %randomize left/right
        
        itemL{1}.name = prac_file(prac_order(1)).name;
        itemL{1}.imdata = prac_file(prac_order(1)).imdata;
        itemL{1}.imagetex = prac_file(prac_order(1)).imagetex;
        name_index_L = prac_file(prac_order(1)).name_index;
   
        itemR{1}.name = prac_file(prac_order(2)).name;
        itemR{1}.imdata = prac_file(prac_order(2)).imdata;
        itemR{1}.imagetex = prac_file(prac_order(2)).imagetex;
        name_index_R = prac_file(prac_order(2)).name_index;
        Prac.combo_id(t) = Prac_id;
        Prac.food_shown_L{t} = itemL{1}.name(name_index_L:end);
        Prac.food_shown_R{t} = itemR{1}.name(name_index_R:end);
        Prac.food_shown_Lid(t) = prac_order(1);
        Prac.food_shown_Lpath{t} = itemL{1}.name;
        Prac.food_shown_Rid(t) = prac_order(2);
        Prac.food_shown_Rpath{t} = itemR{1}.name;
        
        current_path_L = Prac.food_shown_Lpath{t}; 
        current_path_R = Prac.food_shown_Rpath{t}; 
        
        Screen(window,'DrawText','Practice: Which one do you prefer?',0.3*screenRect(3),0.2*screenRect(4),textcolor);
        Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L);     
        Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R);     
     
        Screen('Flip', window);
    
        while ~prac_flag

            [keyIsDown, secs, keyCode] = KbCheck;
            if keyIsDown
                Resp = find(keyCode==1);
                Resp = Resp(1);
                if Resp == R_key(1);
                    
                    Screen(window,'DrawText','Practice: Which one do you prefer?',0.3*screenRect(3),0.2*screenRect(4),textcolor);
                    Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L);     

                    prac_choice = 1; %left
                    prac_press = 1;
                    Screen('Flip', window);
                    prac_flag = 1;
                    
                elseif Resp == R_key(2);
                    
                     Screen(window,'DrawText','Practice: Which one do you prefer?',0.3*screenRect(3),0.2*screenRect(4),textcolor);
                     Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R);         
                    
                    prac_choice = 2; %right
                    prac_press = 2;
                    Screen('Flip', window);
                    prac_flag = 1;
                    
                elseif Resp == escape_key;
                    abort = 1;
                    ListenChar(0);
                    clear screen;
                    return;
                end
            end
        end
        if keyIsDown && prac_flag == 0;
            WaitSecs(0.2);
        end;
        
        WaitSecs(Trials.feedback);
        
        DrawFormattedText(window, '+', 'center', 'center', textcolor);
        Screen('Flip', window);
        iti_shuffle = Shuffle(Trials.iti);
        Prac.iti(t) = iti_shuffle(1); %first each time
        WaitSecs(Prac.iti(t));
        
        clear itemL; clear itemR;
    end
    
        %%%Starting Message%%%
    startingX = 0.1*screenRect(3);
    startingY = 0.4*screenRect(4);
    Screen('FillRect', window, black);
    Screen('TextStyle', window, 1);
    starting_text{1} = ['This is the end of the practice.']; 
    starting_text{2} = ['Now, you will start actual trials.'];
    starting_text{3} = ['Press SPACE once to start the tasks.'];
    
    for i = 1:length(starting_text)
    eval(['Screen(window,''DrawText'',starting_text{i},startingX,(startingY+((i-1)*3*fontSize)),textcolor);']);
    end
    Screen('Flip', window);

    while 1;
    [keyIsDown, secs, keyCode] = KbCheck;
    if keyIsDown && keyCode(go_key); %wait for start key
        break;
    end;
    end;

    %%%Record date and start time%%%
    Data.expdate   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
    Data.starttime = GetSecs;  % Reference time stamp
    
    %%%Main Loop%%%
    for t = 1:Trials.numTrials;
       
    %%take a break after finishing the half of the session.%%
        
      if t == round(0.5*Trials.numTrials)+1
         rest_text{1} = ['You just finished the half of this session.'];
         rest_text{2} = ['You can take a rest as much as you wish.'];
         rest_text{3} = ['When you are ready to start again,']; % additional explanation 
         rest_text{4} = ['Please press SPACE to continue the task.']; % additional explanation 

         for i = 1:length(rest_text)
         eval(['Screen(window,''DrawText'',rest_text{i},introX,(introY+2*fontSize+((i-1)*3*fontSize)),textcolor);']);
         end
         Screen('Flip', window);
         
         while 1;
        [keyIsDown, secs, keyCode] = KbCheck;
            if keyIsDown && keyCode(go_key); %wait for start key
            break;
            end;
         end;
     end
        
        %%%Initialization%%%
        choice_flag = 0;
        press = 0;
        
        %%%get options%%%
        combo_id = Trials.item(t);
        food_tmp = Trials.options(combo_id,:);
        food_order = Shuffle(food_tmp); %randomize left/right
        
        %%%Loading film image%%%
        %left%
        itemL{1}.name = food_file(food_order(1)).name;
        itemL{1}.imdata = food_file(food_order(1)).imdata;
        itemL{1}.imagetex = food_file(food_order(1)).imagetex;
        name_index_L = food_file(food_order(1)).name_index;
        %right%
        itemR{1}.name = food_file(food_order(2)).name;
        itemR{1}.imdata = food_file(food_order(2)).imdata;
        itemR{1}.imagetex = food_file(food_order(2)).imagetex;
        name_index_R = food_file(food_order(2)).name_index;
        Data.combo_id(t) = combo_id;
        Data.food_shown_L{t} = itemL{1}.name(name_index_L:end);
        Data.food_shown_R{t} = itemR{1}.name(name_index_R:end);
        Data.food_shown_Lid(t) = food_order(1);
        Data.food_shown_Lpath{t} = itemL{1}.name;
        Data.food_shown_Rid(t) = food_order(2);
        Data.food_shown_Rpath{t} = itemR{1}.name;
        
        %%%Image display%%%
        current_path_L = Data.food_shown_Lpath{t}; 
        current_path_R = Data.food_shown_Rpath{t}; 
        bonus_path_1 = Data_bonus.bonus_food_path_1; 
        bonus_path_2 = Data_bonus.bonus_food_path_2; 
        
        if strcmp(current_path_L, bonus_path_1) == 1
        Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L); 
        Screen('FrameRect',window,yellow,image_rect_L,15);
       elseif strcmp(current_path_L, bonus_path_2) == 1
        Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L); 
        Screen('FrameRect',window,silver,image_rect_L,15);
        else
         Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L);     
        end     
        
        if strcmp(current_path_R, bonus_path_1) == 1
        Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R); 
        Screen('FrameRect',window,yellow,image_rect_R,15);
        elseif strcmp(current_path_R, bonus_path_2) == 1
        Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R); 
        Screen('FrameRect',window,silver,image_rect_R,15);
        else
         Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R);     
        end     
        
        Screen(window,'DrawText','Which one do you prefer?',0.37*screenRect(3),0.2*screenRect(4),textcolor);
        
        %Screen('CopyWindow',window,display);
        Screen('Flip', window);
        
        %%%Choice Onset %%%
        Data.onset_item(:,t) = [GetSecs; GetSecs - Data.starttime];
        RT_start = GetSecs;
        
        %%%Choice%%%
        while ~choice_flag
            %%%Choice and fill box%%%

            [keyIsDown, secs, keyCode] = KbCheck;
            if keyIsDown
                Resp = find(keyCode==1);
                Resp = Resp(1);
                if Resp == R_key(1);
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    %Screen('CopyWindow',display,window);
                    
                    if strcmp(current_path_L, bonus_path_1) == 1
                    Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L); 
                    Screen('FrameRect',window,yellow,image_rect_L,15);
                    elseif strcmp(current_path_L, bonus_path_2) == 1
                    Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L); 
                    Screen('FrameRect',window,silver,image_rect_L,15);
                    else
                    Screen('DrawTexture', window, itemL{1}.imagetex, [], image_rect_L);     
                    end     
                    
                    Screen(window,'DrawText','Which one do you prefer?',0.37*screenRect(3),0.2*screenRect(4),textcolor);
                    
                    choice = 1; %left
                    press = 1;
                    Screen('Flip', window);
                    choice_flag = 1;
                    
                elseif Resp == R_key(2);
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    %Screen('CopyWindow',display,window);
                    
                     if strcmp(current_path_R, bonus_path_1) == 1
                     Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R); 
                     Screen('FrameRect',window,yellow,image_rect_R,15);
                     elseif strcmp(current_path_R, bonus_path_2) == 1
                     Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R); 
                     Screen('FrameRect',window,silver,image_rect_R,15);
                     else
                     Screen('DrawTexture', window, itemR{1}.imagetex, [], image_rect_R);     
                     end     
                     
                     Screen(window,'DrawText','Which one do you prefer?',0.37*screenRect(3),0.2*screenRect(4),textcolor);
                    
                    choice = 2; %right
                    press = 2;
                    Screen('Flip', window);
                    choice_flag = 1;
                    
                elseif Resp == escape_key;
                    abort = 1;
                    ListenChar(0);
                    clear screen;
                    return;
                end
            end
        end
        if keyIsDown && choice_flag == 0;
            WaitSecs(0.2);
        elseif keyIsDown && choice_flag == 1;
            Data.item(t) = Trials.item(t);
            Data.press(t) = press;
            Data.choice(t) = choice;
            Data.rt(:,t)  = GetSecs - RT_start;
        end
        
        %%%Feedback%%%
        Data.onset_feedback(:,t) = [GetSecs; GetSecs - Data.starttime];
        WaitSecs(Trials.feedback);
        
        %%% ITI %%%
        Data.onset_iti(:,t) = [GetSecs; GetSecs - Data.starttime];
        DrawFormattedText(window, '+', 'center', 'center', textcolor);
        Screen('Flip', window);
        iti_shuffle = Shuffle(Trials.iti);
        Data.iti(t) = iti_shuffle(1); %first each time
        WaitSecs(Data.iti(t));
        
        %%%clear image item%%%
        clear itemL; clear itemR;
    end
    %%%Record experiment finish time%%%
    Data.finishtime = GetSecs;
    Data.exptime    = Data.finishtime - Data.starttime;
    
    %%%Save Data%%%
    sname    = [Data.subjectID '_2afc_food.mat'];      % Main data
    baksname = [Data.subjectID '_2afc_food_bak.mat'];  % Backup data
    save(fullfile(sub_dir,sname), 'Data', 'Trials','food_file');
    save(fullfile(bak_dir,baksname));
    
    %%%Closing Message%%%
    closingX = 0.1*screenRect(3);
    closingY = 0.4*screenRect(4);
    Screen('FillRect', window, black);
    Screen('TextStyle', window, 1);
    closing_text{1} = ['This is the end of the task.']; 
    closing_text{2} = ['Please raise your hand when you finish.'];
    closing_text{3} = ['Thank you very much!'];
    for i = 1:length(closing_text)
    eval(['Screen(window,''DrawText'',closing_text{i},closingX,(closingY+((i-1)*3*fontSize)),textcolor);']);
    end
    Screen('Flip', window);
    WaitSecs(5); % changed from 10 sec to 5 sec. 
    
catch me
    msg   = me.message;
    sname = [Data.subjectID '_2afc_food_crash.mat'];
    save(fullfile(out_dir,sname));
    Screen('CloseAll');
    ListenChar(0);
end


%%%Revert to Old Settings%%%
%ShowCursor;
RestrictKeysForKbCheck([]);
%ListenChar(0);
clc;
Screen('CloseAll');