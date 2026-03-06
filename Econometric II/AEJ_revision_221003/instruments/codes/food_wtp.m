function food_wtp(subnum)
%% Willingness to Pay Experiment 
%% function food_wtp(subnum);
%% John Clithero and Jae Joon Lee
%% Last Edited: 17 May 2017

%%%Directories%%%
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
stims    = dir([pic_dir filesep 'stim_*.jpg']);
foods = {};
for i = 1:length(stims);
    foods{i,1} = stims(i).name;
end;
numFoods  = length(foods);

%%%Trial structure info%%%
Trials.numTrials = numFoods; %number of trials, rate all foods twice(x) -> once (because it's WTP experiment) 
Trials.feedback  = 1; %feedback in seconds
Trials.iti      = 1; %iti in seconds, randomly picks

% Order of items
Trials.item = [Shuffle(1:numFoods)]; %rate once 
Trials.food = foods;

%%%Data structure%%%
Data.expdate = [];  % Date and time
Data.starttime = [];  % Experiment start time
Data.finishtime = [];  % Experiment finish time
Data.exptime = [];  % Experiment time
Data.onset_item = [];  % Onset - item
Data.onset_feedback = [];
Data.onset_iti = [];  % Onset - fixation cross
Data.wtp	= [];  % Choice
Data.rt = [];  % Reaction time

Data.subjectID = num2str(subnum); %input from start ->transform numbers into strings 
sub_dir = fullfile(out_dir,Data.subjectID);
if ~exist(sub_dir)
    mkdir(sub_dir);
end

% Check subject ID
answer_key = KbName({'y' 'n'});
if exist([sub_dir filesep Data.subjectID '_wtps_food.mat'], 'file');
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
        end;
    end;
end;


%%%Keyboard preferences%%%
%%MAKE BUTTON CODES PORTABLE. ALL BUTTON CHANGES SHOULD BE HERE%%
KbName('UnifyKeyNames'); %mostly there for help with escape key
escape_key   = KbName('ESCAPE');
go_key = KbName('SPACE');
%% In this experiment, mouse click response will be used for convenience, so we don't need to set R_key(.) 
%R_key(1) = KbName('1!');
%R_key(2) = KbName('2@');
%R_key(3) = KbName('3#');
%R_key(4) = KbName('4$');
%R_key(5) = KbName('5%');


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
Screen('Preference', 'SkipSyncTests',skiptest);
screenNumber = max(Screen('Screens'));
%[window,screenRect] = Screen('OpenWindow', screenNumber, gray, [0 0 1200 800]);
[window, screenRect] = Screen('OpenWindow', screenNumber);
[centerX, centerY] = RectCenter(screenRect);  % Center of the screen
scale_res = [1.5*screenRect(3)/1280 1.5*screenRect(4)/800]; %scale everything to a resolution (not perfect%

%%%Set fonts%%%
fontSize = floor(20*scale_res(2));
Screen('TextSize', window, fontSize);
Screen('TextFont', window, 'Helvetica'); %options: 'Times New Roman', 'Arial', 'Geneva', 'Helvetica', 'sans-serif'
Screen('TextStyle', window, 1); %options: 0:normal, 1:bold, 2:italic, 4:underline, 8:outline, 32:condense, 64:extend

%%%rating circles%%% -> In this experiment, rating circles are elipses. 
adjustx = (5*scale_res(1)); %was 14 for Arial
adjusty = (23*scale_res(2)); %was 38 for Arial
rateSide = (45*scale_res(1)); %horizontal

% 2 lines will be used to display rating circles. (2*12 circles)
fromcenter_1 = (160*scale_res(2)); 
fromcenter_2 = (200*scale_res(2)); 

%%%Individual circle locations%%% ->12 rating circles in each line
rate_hpos{1} = (-330*scale_res(1));
rate_hpos{2} = (-270*scale_res(1));
rate_hpos{3} = (-210*scale_res(1));
rate_hpos{4} = (-150*scale_res(1));
rate_hpos{5} = (-90*scale_res(1));
rate_hpos{6} = (-30*scale_res(1));
rate_hpos{7} = (30*scale_res(1));
rate_hpos{8} = (90*scale_res(1));
rate_hpos{9} = (150*scale_res(1));
rate_hpos{10} = (210*scale_res(1));
rate_hpos{11} = (270*scale_res(1));
rate_hpos{12} = (330*scale_res(1));
rate_Rect = {};

%% location of 24 circles 
for i = 1:24
    if i<=12 
        rate_Rect{i} = [(((centerX) - (rateSide/2))+rate_hpos{i}) (((centerY) - (rateSide/3))+fromcenter_1) (((centerX) + (rateSide/2))+rate_hpos{i}) (((centerY) + (rateSide/3))+fromcenter_1)];
    elseif i>12 
        rate_Rect{i} = [(((centerX) - (rateSide/2))+rate_hpos{i-12}) (((centerY) - (rateSide/3))+fromcenter_2) (((centerX) + (rateSide/2))+rate_hpos{i-12}) (((centerY) + (rateSide/3))+fromcenter_2)]; 
    end
end 

%%%Get ready to start experiment%%%
try
    
AssertOpenGL;
%ListenChar(2);
Screen('FillRect', window, black);
ifi = Screen('GetFlipInterval', window);
WaitSecs(.5);

%%%Start message%%%

%%%Warning%%%%
introX = 0.1*screenRect(3);
introY = 0.35*screenRect(4);
warning_text{1} = ['Please do not press SPACE before the experimenter says you can start.'];
for i = 1:length(warning_text)
    eval(['Screen(window,''DrawText'',warning_text{i},introX,(introY+((i+1)*2*fontSize)),textcolor);']);
end
Screen('Flip', window);

while 1;
    [keyIsDown, secs, keyCode] = KbCheck;
    if keyIsDown && keyCode(go_key); %wait for start key
        break;
    end;
end;

DrawFormattedText(window, '+', 'center', 'center', textcolor);
Screen('Flip', window);

KbWait([], 1);

%%%Display instructions%%%
intro_text{1} = ['In this session, you will see a picture of a snack several times.']; % need to check English grammar 
intro_text{2} = ['You should answer how much you are willing to pay for it.'];
intro_text{3} = ['Please left click your mouse on the corresponding value.'];
intro_text{4} = ['Before starting this session, we will go over the instructions.'];
intro_text{5} = ['Please do not press SPACE before the experimenter says you can start.'];

for i = 1:length(intro_text)
    eval(['Screen(window,''DrawText'',intro_text{i},introX,(introY+((i-1)*2*fontSize)),textcolor);']);
end
%DrawFormattedText(window, start, 'center', 'center', textcolor);
%DrawFormattedText(window, instruct, centerX-150*scale_res(1), centerY+250*scale_res(2), textcolor);
Screen('Flip', window);

while 1;
    [keyIsDown, secs, keyCode] = KbCheck;
    if keyIsDown && keyCode(go_key); %wait for start key
        break;
    end;
end;


DrawFormattedText(window, '+', 'center', 'center', textcolor);
Screen('Flip', window);


%%%practice loop%%%

pracs    = dir([pic_dir filesep 'prac_*.jpg']);
prac_foods = {};
for i = 1:length(pracs);
    prac_foods{i,1} = pracs(i).name;
end; 
numPracs  = length(prac_foods); 

    for t = 1:numPracs;
      
        prac_flag = 0;
        prac_press = 0;
        
      
        item_prac{t}.name = fullfile(pic_dir,prac_foods{t});
        item_prac{t}.imdata   = imread(item_prac{t}.name ,'jpg'); %%%NEED TO CHANGE THIS (ex> png) 
        item_prac{t}.imagetex = Screen('MakeTexture', window, item_prac{t}.imdata);
        if isunix
            name_index = max(findstr(item_prac{t}.name,'/'))+1; %start index for string of name of food image
        else
            name_index = max(findstr(item_prac{t}.name,'\'))+1; %start index for string of name of food image
        end
        Prac.food_shown{t} = item_prac{t}.name(name_index:end);
        Prac.food_shown_path{t} = item_prac{t}.name;
        
   
        s          = size(item_prac{t}.imdata);
        ratio      = s(2)/s(1);
        image_rect = [centerX-100*ratio*scale_res(1) centerY-100*scale_res(2) centerX+100*ratio*scale_res(1) centerY+100*scale_res(2)];
        
        while ~prac_press
         
            current_path = Prac.food_shown_path{t}; 
              Screen('DrawTexture', window, item_prac{t}.imagetex, [], image_rect);         

            Screen(window,'DrawText','Practice: How much would you be willing to pay for this snack, in dollars?',rate_Rect{1}(1),0.2*screenRect(4),textcolor);
       
        
        
            for i=1:24
            Screen('FillOval', window, unrated_color, rate_Rect{i});
            Screen('TextStyle', window, 1);
            dollar = (i-1)*0.25;
            dollar_text = sprintf('%2.2f',dollar); 
            Screen('DrawText', window, dollar_text, rate_Rect{i}(1)+adjustx, rate_Rect{i}(4)-adjusty, textcolor);
             
            end
            
            Screen('Flip', window);
            
            while ~prac_flag

                Screen('DrawTexture', window, item_prac{t}.imagetex, [], image_rect);          
               
                Screen(window,'DrawText','Practice: How much would you be willing to pay for this snack, in dollars?',rate_Rect{1}(1),0.2*screenRect(4),textcolor);
                
                SetMouse(centerX, centerY);
                ShowCursor(10);
                [keyIsDown, secs, keyCode] = KbCheck;
                [clicks,x,y,whichButton] = GetClicks; 
                for j = 1:24
                if clicks >= 1 && (x >= rate_Rect{j}(1) && x <= rate_Rect{j}(3)) && (y >= rate_Rect{j}(2) && y <= rate_Rect{j}(4))
                    
                    dollar = (j-1)*0.25;
                    dollar_text = sprintf('%2.2f',dollar);
                    
                    Screen('FillOval', window, rated_color, rate_Rect{j});
     
                    Screen('DrawText', window, dollar_text, rate_Rect{j}(1)+adjustx, rate_Rect{j}(4)-adjusty, textcolor);
       
                    prac_press = 1;
                    Screen('Flip', window);
                    prac_flag = 1;
                end
                end
                
            end
        end
        
        if clicks && prac_flag == 0;
            WaitSecs(0.1); % 0.2 -> 0.1 
        end;
        
        WaitSecs(Trials.feedback);
        
        DrawFormattedText(window, '+', 'center', 'center', textcolor);
        Screen('Flip', window);
        WaitSecs(Trials.iti);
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

    %%%restrict resposnes%%%
RestrictKeysForKbCheck([escape_key]); %only allows for the use of escape key on the keyboard 
 
%%%Record date and start time%%%
Data.expdate   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
Data.starttime = GetSecs;  % Reference time stamp

%%%Main loop%%%

    for t = 1:Trials.numTrials;
        %%%Initialization%%%
        wtp_flag = 0;
        press = 0;
        
        %%%Loading film image%%%
        item{t}.name = fullfile(pic_dir,foods{Trials.item(t)});
        item{t}.imdata   = imread(item{t}.name ,'jpg'); %%%NEED TO CHANGE THIS (ex> png) 
        item{t}.imagetex = Screen('MakeTexture', window, item{t}.imdata);
        if isunix
            name_index = max(findstr(item{t}.name,'/'))+1; %start index for string of name of food image
        else
            name_index = max(findstr(item{t}.name,'\'))+1; %start index for string of name of food image
        end
        Data.food_shown{t} = item{t}.name(name_index:end);
        Data.food_shown_path{t} = item{t}.name;
        
        %%%Image position%%%
        s          = size(item{t}.imdata);
        ratio      = s(2)/s(1);
        image_rect = [centerX-100*ratio*scale_res(1) centerY-100*scale_res(2) centerX+100*ratio*scale_res(1) centerY+100*scale_res(2)];
      
        %%% Item Onset %%%
        %Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
        %Screen('Flip', window);
        %Data.onsitem(:,t) = [GetSecs; GetSecs - Data.starttime];
        Data.onset_item(:,t) = [GetSecs; GetSecs - Data.starttime];
        RT_start = GetSecs;
        
        while ~press
            %%%Reward Presentation %%%
            current_path = Data.food_shown_path{t}; 
            bonus_path_1 = Data_bonus.bonus_food_path_1; 
            bonus_path_2 = Data_bonus.bonus_food_path_2; 
            if strcmp(current_path, bonus_path_1) == 1
            Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);
            Screen('FrameRect',window,yellow,image_rect,15);
            elseif strcmp(current_path, bonus_path_2) == 1
            Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);
            Screen('FrameRect',window,silver,image_rect,15);
            else
              Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);          
            end
          

            Screen(window,'DrawText','How much would you be willing to pay for this snack, in dollars?',0.5*(rate_Rect{2}(1)+rate_Rect{2}(3)),0.2*screenRect(4),textcolor);
            
          
            %%%Display unrated circles%%%
            for i=1:24
            Screen('FillOval', window, unrated_color, rate_Rect{i});
            Screen('TextStyle', window, 1);
            dollar = (i-1)*0.25;
            dollar_text = sprintf('%2.2f',dollar); 
            Screen('DrawText', window, dollar_text, rate_Rect{i}(1)+adjustx, rate_Rect{i}(4)-adjusty, textcolor);
             
            end
            
            Screen('Flip', window);
            
            %%%Response for Willingness to Pay%%%
            while ~wtp_flag
                
                %%%Reward Presentation %%%
            if strcmp(current_path, bonus_path_1) == 1
                  Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);
                  Screen('FrameRect',window,yellow,image_rect,15);
            elseif strcmp(current_path, bonus_path_2) == 1
                  Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);
                  Screen('FrameRect',window,silver,image_rect,15);
            else
                  Screen('DrawTexture', window, item{t}.imagetex, [], image_rect);          
                end
                Screen(window,'DrawText','How much would you be willing to pay for this snack, in dollars?',0.5*(rate_Rect{2}(1)+rate_Rect{2}(3)),0.2*screenRect(4),textcolor);
                
                %%%WTP and Fill Circle%%%
                SetMouse(centerX, centerY);
                ShowCursor(10);
                [keyIsDown, secs, keyCode] = KbCheck;
                [clicks,x,y,whichButton] = GetClicks; 
                for j = 1:24
                if clicks >= 1 && (x >= rate_Rect{j}(1) && x <= rate_Rect{j}(3)) && (y >= rate_Rect{j}(2) && y <= rate_Rect{j}(4))
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    
                    dollar = (j-1)*0.25;
                    dollar_text = sprintf('%2.2f',dollar);
                    
                    Screen('FillOval', window, rated_color, rate_Rect{j});
     
                    Screen('DrawText', window, dollar_text, rate_Rect{j}(1)+adjustx, rate_Rect{j}(4)-adjusty, textcolor);
       
                    wtp = dollar; press = 1;
                    Screen('Flip', window);
                    wtp_flag = 1;
                end
                end
                
                if keyIsDown && find(keyCode) == escape_key;
                    abort = 1;
                    ListenChar(0);
                    clear screen;
                    return;
                end
                
            end
        end
        
        if clicks && wtp_flag == 0;
            WaitSecs(0.1); % 0.2 -> 0.1 
        elseif clicks >=1 && wtp_flag == 1;
            Data.wtp(:,t) = [Trials.item(t); wtp];
            Data.rt(:,t)  = [Trials.item(t); GetSecs - RT_start];
            %break;
        end;
        
        %%%Feedback%%%
        Data.onset_feedback(:,t) = [GetSecs; GetSecs - Data.starttime];
        WaitSecs(Trials.feedback);
        
        %%% ITI %%%
        Data.onset_iti(:,t) = [GetSecs; GetSecs - Data.starttime];
        DrawFormattedText(window, '+', 'center', 'center', textcolor);
        Screen('Flip', window);
        WaitSecs(Trials.iti);
        
        
    end;
    
    
    %%%Record experiment finish time%%%
    Data.finishtime = GetSecs;
    Data.exptime    = Data.finishtime - Data.starttime;
    
    %%%Save Data%%%
    sname    = [Data.subjectID '_wtps_food.mat'];      % Main data
    baksname = [Data.subjectID '_wtps_food_bak.mat'];  % Backup data
    save(fullfile(sub_dir,sname), 'Data', 'Trials');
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
    WaitSecs(5);

    catch me
    msg   = me.message;
    sname = [Data.subjectID '_wtps_food_crash.mat'];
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
