function food_buy(subnum);
%% Food Buy Yes/No
%% function food_buy(subnum);
%% John Clithero and Jae Joon Lee
%% Last Edited: 17 May 2017 

%%%Directories%%%
base_dir = pwd; 
pic_dir = fullfile(base_dir,'Food');
out_dir = fullfile(base_dir,'Data');
bak_dir = fullfile(base_dir,'bak');

%%%Random seed%%%
RandStream.setGlobalStream(RandStream('mt19937ar','seed',sum(100*clock))); 

%load data from 2afc experiment  
sub = num2str(subnum);
sub_data_dir = fullfile(out_dir,sub);
afc_data = [ sub '_2afc_food.mat'];
load(fullfile(sub_data_dir,afc_data));
Data_afc = Data; 
food_file_afc = food_file; 
Trials_afc = Trials; 
clear Data food_file Trials; 

%load data from bonus item selection 
bonus_data = [ sub '_bonus_food.mat'];
load(fullfile(sub_data_dir,bonus_data));
Data_bonus = Data; 
clear Data Trials; 

%load data from WTP
wtp_data = [ sub '_wtps_food.mat'];
load(fullfile(sub_data_dir,wtp_data));
Data_wtp = Data; 
clear Data Trials; 

%%%Get food pics%%%
foods = Trials_afc.food; 
numFoods  = length(foods);

%%%Trial structure info%%%
Trials.numTrials = 4*numFoods;  %number of trials, rate all foods twice(x) -> once 
Trials.feedback  = 1; %feedback in seconds
Trials.iti      = 1; %iti in seconds

% Order of items
Trials.item = [Shuffle(1:numFoods) Shuffle(1:numFoods) Shuffle(1:numFoods) Shuffle(1:numFoods)];  
Trials.food = foods;

%Get WTP for each food
fourth_price = [];
for i = 1:numFoods;
for j = 1:numFoods;
if i == Data_wtp.wtp(1,j)
fourth_price(i) = Data_wtp.wtp(2,j);
end;
end;
end;


%Generate Random prices
ran_price_mat = [];  
for i = 1:numFoods
small = [0.25 0.50 0.75 1.00];
small_sh = Shuffle(small);
med = [1.25 1.50 1.75 2.00];
med_sh = Shuffle(med);
large = [2.25 2.50 2.75 3.00 3.25 3.50 3.75 4.00 4.25 4.50 4.75 5.00 5.25 5.50 5.75]; 
large_sh = Shuffle(large);
four_price = [small_sh(1) med_sh(1) large_sh(1) fourth_price(i)]; 
four_price_sh = Shuffle(four_price);
ran_price_mat = [ran_price_mat; four_price_sh];  
end

ran_price = []; 
for i = 1:numFoods;
ran_price(i) = ran_price_mat(Trials.item(i)); 
end;
for i = (numFoods+1):2*numFoods;
ran_price(i) = ran_price_mat(Trials.item(i)+numFoods); 
end;
for i = (2*numFoods+1):3*numFoods;
ran_price(i) = ran_price_mat(Trials.item(i)+2*numFoods); 
end;
for i = (3*numFoods+1):4*numFoods;
ran_price(i) = ran_price_mat(Trials.item(i)+3*numFoods); 
end;

% Randomize YES/NO
Ans_num = [Shuffle(1:2)]; 
Yes_no = {'YES', 'N O'}; 
Left = Yes_no(Ans_num(1));
Right = Yes_no(Ans_num(2)); 
Left_code = Ans_num(1);
Right_code = Ans_num(2);
Trials.YN_shuffle = Ans_num; 

%%%Data structure%%%
Data.expdate = [];  % Date and time
Data.starttime = [];  % Experiment start time
Data.finishtime = [];  % Experiment finish time
Data.exptime = [];  % Experiment time
Data.onset_item = [];  % Onset - item
Data.onset_feedback = [];
Data.onset_iti = [];  % Onset - fixation cross
Data.answer	= [];  % Choice
Data.rt = [];  % Reaction time
Data.predicted_wtp = []; % Predicted WTP (At this moment, 3 random prices & 1 true wtp)
Data.actual_wtp = []; % actual WTP for each nth trial. 

% Getting actual wtp for each trial. 
for i = 1:Trials.numTrials;
for j = 1:numFoods;
if Trials.item(i) == Data_wtp.wtp(1,j);
Data.actual_wtp(i) = Data_wtp.wtp(2,j); 
end;
end;
end;


Data.subjectID = num2str(subnum);  %input from start
sub_dir = fullfile(out_dir,Data.subjectID);
if ~exist(sub_dir)
    mkdir(sub_dir);
end

% Check subject ID
answer_key = KbName({'y' 'n'});
if exist([sub_dir filesep Data.subjectID '_buying_food.mat'], 'file');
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
R_key(1) = KbName('c'); %%YES
R_key(2) = KbName('m'); %%NO 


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
[window, screenRect] = Screen('OpenWindow', screenNumber);
[centerX, centerY] = RectCenter(screenRect);  % Center of the screen
scale_res = [1.5*screenRect(3)/1280 1.5*screenRect(4)/800]; %scale everything to a resolution (not perfect%

%%%Set fonts%%%
fontSize = floor(20*scale_res(2));
Screen('TextSize', window, fontSize);
Screen('TextFont', window, 'Helvetica'); %options: 'Times New Roman', 'Arial', 'Geneva', 'Helvetica', 'sans-serif'
Screen('TextStyle', window, 1); %options: 0:normal, 1:bold, 2:italic, 4:underline, 8:outline, 32:condense, 64:extend

%%%rating circles%%%
adjustx = (29*scale_res(1)); %was 14 for Arial
adjusty = (34*scale_res(2)); %was 38 for Arial
rateSide = (45*scale_res(1)); %horizontal
fromcenter = (185*scale_res(2)); %vertical -- was 100

%%%Individual circle locations%%%
rate_hpos{1} = (-150*scale_res(1));
rate_hpos{2} = (150*scale_res(1));
rate_Rect{1} = [(((centerX) - (rateSide))+rate_hpos{1}) (((centerY) - (rateSide/2))+fromcenter) (((centerX) + (rateSide))+rate_hpos{1}) (((centerY) + (rateSide/2))+fromcenter)];
rate_Rect{2} = [(((centerX) - (rateSide))+rate_hpos{2}) (((centerY) - (rateSide/2))+fromcenter) (((centerX) + (rateSide))+rate_hpos{2}) (((centerY) + (rateSide/2))+fromcenter)];

%%%Get ready to start experiment%%%
try
HideCursor; 
AssertOpenGL;
Screen('FillRect', window, black);
ifi = Screen('GetFlipInterval', window);
WaitSecs(.5);

%%%Start message%%%
%%%Display instructions%%%
introX = 0.1*screenRect(3);
introY = 0.3*screenRect(4);
intro_text{1} = ['You will see one of 20 different snacks several times.']; % need to check English grammar 
intro_text{2} = ['In each trial, you should decide whether to buy a snack for a given price.'];
intro_text{3} = ['If your answer is on the left, press "c" on the keyboard.'];
intro_text{4} = ['If your answer is on the right, press "m" on the keyboard.'];
intro_text{5} = ['Before starting this session, we will go over the instructions.'];
intro_text{6} = ['Please do not press SPACE before the experimenter says you can start.'];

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

DrawFormattedText(window, '+', 'center', 'center', textcolor);
Screen('Flip', window);


%%%practice loop%%%
WaitSecs(Trials.iti);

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
        image_rect = [centerX-110*ratio*scale_res(1) centerY-170*scale_res(2) centerX+110*ratio*scale_res(1) centerY+50*scale_res(2)];
        
        while ~prac_press
         
            current_path = Prac.food_shown_path{t}; 
            Screen('DrawTexture', window, item_prac{t}.imagetex, [], image_rect); 
            
            prac_wtp_all = [1.50 0.75 3.25]; 
            prac_wtp = prac_wtp_all(t); 
            wtp_string = sprintf('%2.2f',prac_wtp);
            Screen('TextSize', window, round(1.2*fontSize));
            Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);
            Screen('FillOval', window, unrated_color, rate_Rect{1});
            Screen('FillOval', window, unrated_color, rate_Rect{2});
            Screen('TextSize', window,fontSize);
            Screen('TextStyle', window, 1);
            Screen('DrawText', window, Left{1}, rate_Rect{1}(1)+adjustx, rate_Rect{1}(4)-adjusty, textcolor);
            Screen('DrawText', window, Right{1}, rate_Rect{2}(1)+adjustx, rate_Rect{2}(4)-adjusty, textcolor);
            Screen('Flip', window);         
            
             while ~prac_flag
                
              Screen('DrawTexture', window, item_prac{t}.imagetex, [], image_rect);              
                
                [keyIsDown, secs, keyCode] = KbCheck;
                if keyIsDown && find(keyCode) == R_key(1);
                    Screen('TextSize', window, round(1.2*fontSize));
                    Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);
                    Screen('FillOval', window, rated_color, rate_Rect{1});
                    Screen('TextSize', window,fontSize);
                    Screen('DrawText', window, Left{1}, rate_Rect{1}(1)+adjustx, rate_Rect{1}(4)-adjusty, textcolor);
                    prac_rating = Left_code; prac_press = 1;
                    Screen('Flip', window);
                    prac_flag = 1;
                elseif keyIsDown && find(keyCode) == R_key(2);
                    Screen('TextSize', window, round(1.2*fontSize));
                    Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);                   
                    Screen('FillOval', window, rated_color, rate_Rect{2});
                    Screen('TextSize', window,fontSize);
                    Screen('DrawText', window, Right{1}, rate_Rect{2}(1)+adjustx, rate_Rect{2}(4)-adjusty, textcolor);
                    prac_rating = Right_code; prac_press = 1;
                    Screen('Flip', window);
                    prac_flag = 1;
               
                elseif keyIsDown && find(keyCode) == escape_key;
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
        WaitSecs(Trials.iti);
        
        clear item_prac;
        
    end;
    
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
RestrictKeysForKbCheck([escape_key R_key]); %only look for responses from these keys  

%%%Record date and start time%%%
Data.expdate   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
Data.starttime = GetSecs;  % Reference time stamp

%%%Main loop%%%

    for t = 1:Trials.numTrials;
        %%%Initialization%%%
        rating_flag = 0;
        press = 0;
        
        %%%Loading film image%%%
        item{1}.name = fullfile(pic_dir,foods{Trials.item(t)});
        item{1}.imdata   = imread(item{1}.name ,'jpg'); %%%NEED TO CHANGE THIS (ex> png) 
        item{1}.imagetex = Screen('MakeTexture', window, item{1}.imdata);
        if isunix
            name_index = max(findstr(item{1}.name,'/'))+1; %start index for string of name of food image
        else
            name_index = max(findstr(item{1}.name,'\'))+1; %start index for string of name of food image
        end
        Data.food_shown{t} = item{1}.name(name_index:end);
        Data.food_shown_path{t} = item{1}.name;
        
        %%%Image position%%%
        s          = size(item{1}.imdata);
        ratio      = s(2)/s(1);
        image_rect = [centerX-110*ratio*scale_res(1) centerY-170*scale_res(2) centerX+110*ratio*scale_res(1) centerY+50*scale_res(2)];
        
        %%% Item Onset %%%
        %Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
        %Screen('Flip', window);
        %Data.onsitem(:,t) = [GetSecs; GetSecs - Data.starttime];
        Data.onset_item(:,t) = [GetSecs; GetSecs - Data.starttime];
        RT_start = GetSecs;
        
        while ~press
            % use random price [0.25 0.50 0.75 1.00], [1.25 1.50 1.75 2.00], 2~  
            predicted_wtp = ran_price(t); 
            wtp_string = sprintf('%2.2f',predicted_wtp);
            
            %%%Reward Presentation %%%
            current_path = Data.food_shown_path{t}; 
            bonus_path_1 = Data_bonus.bonus_food_path_1; 
            bonus_path_2 = Data_bonus.bonus_food_path_2; 
            if strcmp(current_path, bonus_path_1) == 1
            Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
            Screen('FrameRect',window,yellow,image_rect,15);
            elseif strcmp(current_path, bonus_path_2) == 1
            Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
            Screen('FrameRect',window,silver,image_rect,15);
            else
              Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);          
            end         
 
            Screen('TextSize', window, round(1.2*fontSize));
            Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);
            Screen('TextSize', window,fontSize);
           
            
            
            %%%Display unrated circles%%%
            Screen('FillOval', window, unrated_color, rate_Rect{1});
            Screen('FillOval', window, unrated_color, rate_Rect{2});
            Screen('TextStyle', window, 1);
            Screen('DrawText', window, Left{1}, rate_Rect{1}(1)+adjustx, rate_Rect{1}(4)-adjusty, textcolor);
            Screen('DrawText', window, Right{1}', rate_Rect{2}(1)+adjustx, rate_Rect{2}(4)-adjusty, textcolor);
            Screen('Flip', window);
            
            %%%Rating%%%
  
              while ~rating_flag
                
            %%%Reward Presentation %%%
            if strcmp(current_path, bonus_path_1) == 1
            Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
            Screen('FrameRect',window,yellow,image_rect,15);
            elseif strcmp(current_path, bonus_path_2) == 1
            Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);
            Screen('FrameRect',window,silver,image_rect,15);
            else
              Screen('DrawTexture', window, item{1}.imagetex, [], image_rect);          
            end         
                
                %%%Rating and Fill Circle%%%
                [keyIsDown, secs, keyCode] = KbCheck;
                if keyIsDown && find(keyCode) == R_key(1);
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    
                    Screen('TextSize', window, round(1.2*fontSize));
                    Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);
                    Screen('TextSize', window,fontSize);
                    Screen('FillOval', window, rated_color, rate_Rect{1});
                    Screen('DrawText', window, Left{1}, rate_Rect{1}(1)+adjustx, rate_Rect{1}(4)-adjusty, textcolor);
                    rating = Left_code; press = 1;
                    Screen('Flip', window);
                    rating_flag = 1;
                elseif keyIsDown && find(keyCode) == R_key(2);
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    
                    Screen('TextSize', window, round(1.2*fontSize));
                    Screen(window,'DrawText',['"$' wtp_string '"'],centerX-25*ratio*scale_res(1),centerY+80*scale_res(2),textcolor);
                    Screen('TextSize', window,fontSize);
                    Screen('FillOval', window, rated_color, rate_Rect{2});
                    Screen('DrawText', window, Right{1}, rate_Rect{2}(1)+adjustx, rate_Rect{2}(4)-adjusty, textcolor);
                    rating = Right_code; press = 1;
                    Screen('Flip', window);
                    rating_flag = 1;
               
                elseif keyIsDown && find(keyCode) == escape_key;
                    abort = 1;
                    ListenChar(0);
                    clear screen;
                    return;
                end
                
            end
        end
        
        if keyIsDown && rating_flag == 0;
            WaitSecs(0.2);
        elseif keyIsDown && rating_flag == 1;
            Data.predicted_wtp(:,t) = [Trials.item(t); predicted_wtp];
            Data.answer(:,t) = [Trials.item(t); rating];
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
        
        clear item;
        
    end;
    
    %%%Record experiment finish time%%%
    Data.finishtime = GetSecs;
    Data.exptime    = Data.finishtime - Data.starttime;
    
    %%%Save Data%%%
    sname    = [Data.subjectID '_buying_food.mat'];      % Main data
    baksname = [Data.subjectID '_buying_food_bak.mat'];  % Backup data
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
    sname = [Data.subjectID '_buying_food_crash.mat'];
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
