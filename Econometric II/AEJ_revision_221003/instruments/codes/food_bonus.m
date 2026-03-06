function food_bonus(subnum)
%% Bonus item selection 
%% function food_bonus(subnum);
%% John Clithero and Jae Joon Lee 
%% Last Edited: 17 May 2017 


%%%Directories%%%
base_dir = pwd; 
pic_dir = fullfile(base_dir,'Food');
out_dir = fullfile(base_dir,'Data');
bak_dir = fullfile(base_dir,'bak');

%%%Random seed%%%
RandStream.setGlobalStream(RandStream('mt19937ar','seed',sum(100*clock))); %SetDefaultStream didn't work -> use setGlobalStream 

%%%Get food pics%%%
stims    = dir([pic_dir filesep 'stim_*.jpg']);
foods = {};
for i = 1:length(stims);
    foods{i,1} = stims(i).name;
end;
numFoods  = length(foods);

%%%Trial structure info%%%
Trials.feedback  = 1; %feedback in seconds
Trials.iti      = 1; %iti in seconds

% Order of items
Trials.item = [Shuffle(1:numFoods)]; 
Trials.food = foods;

%%%Data structure%%%
Data.expdate = [];  % Date and time
Data.starttime = [];  % Experiment start time
Data.finishtime = [];  % Experiment finish time
Data.exptime = [];  % Experiment time
Data.onset_item = [];  % Onset - item
Data.onset_feedback = [];
Data.onset_iti = [];  % Onset - fixation cross
Data.card	= [];  % Choice
Data.rt = [];  % Reaction time

Data.subjectID = num2str(subnum); %input from start ->transform numbers into strings 
sub_dir = fullfile(out_dir,Data.subjectID);
if ~exist(sub_dir)
    mkdir(sub_dir);
end

% Check subject ID
answer_key = KbName({'y' 'n'});
if exist([sub_dir filesep Data.subjectID '_bonus_food.mat'], 'file');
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
silver = [192 192 192];
yellow = [255 255 0]; 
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

%%cards%%% 
adjustx = (5*scale_res(1)); %was 14 for Arial
adjusty = (23*scale_res(2)); %was 38 for Arial
rateSide = (30*scale_res(1)); %horizontal
% 4 lines will be used to display cards. (4*10 cards)
fromcenter_1 = (-130*scale_res(2)); 
fromcenter_2 = (-20*scale_res(2)); 
fromcenter_3 = (90*scale_res(2));
fromcenter_4 = (200*scale_res(2));

%%%Individual card locations%%% ->5 cards in each line
rate_hpos{1} = (-200*scale_res(1));
rate_hpos{2} = (-100*scale_res(1));
rate_hpos{3} = (0*scale_res(1));
rate_hpos{4} = (100*scale_res(1));
rate_hpos{5} = (200*scale_res(1));
rate_Rect = {};

%% location of 20 cards
for i = 1:20 
    if i<=5
        rate_Rect{i} = [(((centerX) - (1.2*rateSide))+rate_hpos{i}) (((centerY) - (1.4*rateSide))+fromcenter_1) (((centerX) + (1.2*rateSide))+rate_hpos{i}) (((centerY) + (1.4*rateSide))+fromcenter_1)];
    elseif i>5 && i<=10
        rate_Rect{i} = [(((centerX) - (1.2*rateSide))+rate_hpos{i-5}) (((centerY) - (1.4*rateSide))+fromcenter_2) (((centerX) + (1.2*rateSide))+rate_hpos{i-5}) (((centerY) + (1.4*rateSide))+fromcenter_2)]; 
    elseif i>10 && i<=15
        rate_Rect{i} = [(((centerX) - (1.2*rateSide))+rate_hpos{i-10}) (((centerY) - (1.4*rateSide))+fromcenter_3) (((centerX) + (1.2*rateSide))+rate_hpos{i-10}) (((centerY) + (1.4*rateSide))+fromcenter_3)]; 
     elseif i>15
        rate_Rect{i} = [(((centerX) - (1.2*rateSide))+rate_hpos{i-15}) (((centerY) - (1.4*rateSide))+fromcenter_4) (((centerX) + (1.2*rateSide))+rate_hpos{i-15}) (((centerY) + (1.4*rateSide))+fromcenter_4)];   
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
%%%Display instructions%%%
introX = 0.08*screenRect(3);
introY = 0.30*screenRect(4);
intro_text{1} = ['In this session, you will choose your own bonus items.']; % need to check English grammar 
intro_text{2} = ['There are two bonus items: "Gold" and "Silver" ones. '];
intro_text{3} = ['If you get "Gold" item as your reward at the end of the experiment,'];
intro_text{4} = ['you will get "4" additional dollars as well as the item itself.'];
intro_text{5} = ['Likewise, you will get "2" additional dollars as well as the item itself for "Silver" item.'];
intro_text{6} = ['Before starting this session, we will go over the instructions.'];
intro_text{7} = ['Please do not press SPACE before the experimenter says you can start.'];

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

%%%restrict resposnes%%%
RestrictKeysForKbCheck([go_key escape_key]); 


DrawFormattedText(window, '+', 'center', 'center', textcolor);
Screen('Flip', window);

%%%Record date and start time%%%
Data.expdate   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
Data.starttime = GetSecs;  % Reference time stamp

WaitSecs(Trials.iti);
%%%Main loop%%%

for t = 1:2

        %%%Initialization%%%
       choice_flag = 0;
       press = 0;
       
        Data.onset_item(:,t) = [GetSecs; GetSecs - Data.starttime];
        RT_start = GetSecs;

        while ~press
            if t==1 
         Screen(window,'DrawText','Choose a card from a deck of 20 cards by clicking your mouse button.',0.6*rate_Rect{1}(1),0.1*screenRect(4),textcolor);
            end;
            if t==2 
           Screen(window,'DrawText','Choose one more card from a deck of 19 cards by clicking your mouse button.',0.6*rate_Rect{1}(1),0.1*screenRect(4),textcolor);
            end;
         %%%Display unrated cards%%%
            for i=1:20 
            Screen('FillRect', window, unrated_color, rate_Rect{i});
            Screen('FrameRect', window, textcolor, rate_Rect{i});
            if t==2 && i==card_loc
            Screen('FillRect', window, rated_color, rate_Rect{i});  
            Screen('FrameRect', window, textcolor, rate_Rect{i});
            end
            Screen('TextStyle', window, 1);
            card_num = i;
            card_text = sprintf('%2.0f',card_num); 
            
            Screen('DrawText', window, card_text, rate_Rect{i}(1)+5*adjustx, rate_Rect{i}(4)-2.3*adjusty, textcolor);
  
            end
 
            
            Screen('Flip', window);
            
            %%%Selection of a card%%%
            while ~choice_flag
                
                %%%Reward Presentation %%%
               if t==1 
                Screen(window,'DrawText','Choose a card from a deck of 20 cards by clicking your mouse button.',0.6*rate_Rect{1}(1),0.1*screenRect(4),textcolor);
               end;
                if t==2 
                Screen(window,'DrawText','Choose one more card from a deck of 19 cards by clicking your mouse button.',0.6*rate_Rect{1}(1),0.1*screenRect(4),textcolor);
                end;
                
                %%%Choice and Chosen Card%%%
                SetMouse(centerX, centerY);
                ShowCursor(10);
                [keyIsDown, secs, keyCode] = KbCheck;
                [clicks,x,y,whichButton] = GetClicks; 
                if t == 1
                  card_loc = 0;
                end; 
                for j = 1:20 
                if j~=card_loc
                if clicks >= 1 && (x >= rate_Rect{j}(1) && x <= rate_Rect{j}(3)) && (y >= rate_Rect{j}(2) && y <= rate_Rect{j}(4))
                    button_press_secs = GetSecs;
                    RT = button_press_secs - RT_start;
                    RT_onset = button_press_secs - Data.starttime;
                    
                    card_num = j;
                    if t==1;
                    card_loc = card_num; 
                    end; 
                    card_text = sprintf('%2.0f',card_num);
                    card_loc_tex = sprintf('%2.0f',card_loc);
                    
                    Screen('FillRect', window, rated_color, rate_Rect{j});
                    Screen('FrameRect', window, textcolor, rate_Rect{j}); 
                    Screen('DrawText', window, card_text, rate_Rect{j}(1)+5*adjustx, rate_Rect{j}(4)-2.3*adjusty, textcolor);
                    if t==2;
                    Screen('FillRect', window, rated_color, rate_Rect{card_loc});
                    Screen('FrameRect', window, textcolor, rate_Rect{card_loc}); 
                    Screen('DrawText', window, card_loc_tex, rate_Rect{card_loc}(1)+5*adjustx, rate_Rect{card_loc}(4)-2.3*adjusty, textcolor);                         
                    end; 
                    choice = card_num; press = 1;
                    Screen('Flip', window);
                    
                    choice_flag = 1;
                end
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
        
        if clicks && choice_flag == 0;
            WaitSecs(0.1); % 0.2 -> 0.1 
        elseif clicks >=1 && choice_flag == 1;
            Data.card(:,t) = choice;
            Data.rt(:,t)  = GetSecs - RT_start;
            %break;
        end;
        
        %%%Feedback%%%
        Data.onset_feedback(:,t) = [GetSecs; GetSecs - Data.starttime];
        WaitSecs(Trials.feedback);
        
        %%% ITI %%%
        Data.onset_iti(:,t) = [GetSecs; GetSecs - Data.starttime];
        
        k= choice; 
        if t == 1 
        food_file(1).name = fullfile(pic_dir,foods{Trials.item(k)});
        food_file(1).imdata    = imread(food_file(1).name,'jpg'); %%%NEED TO CHANGE THIS (ex> png) 
        food_file(1).imagetex = Screen('MakeTexture', window, food_file(1).imdata);

        name_index_1 = max(findstr(food_file(1).name,'_'))+1; %start index for string of name of food image
        name_index_2 = max(findstr(food_file(1).name,'.'))-1;
        
        Data.bonus_food_1 = food_file(1).name(name_index_1:name_index_2);
        Data.bonus_food_path_1 = food_file(1).name;
        end;
        
        if t == 2 
        food_file(2).name = fullfile(pic_dir,foods{Trials.item(k)});
        food_file(2).imdata    = imread(food_file(2).name,'jpg'); %%%NEED TO CHANGE THIS (ex> png) 
        food_file(2).imagetex = Screen('MakeTexture', window, food_file(2).imdata);

        name_index_1 = max(findstr(food_file(2).name,'_'))+1; %start index for string of name of food image
        name_index_2 = max(findstr(food_file(2).name,'.'))-1;
        
        Data.bonus_food_2 = food_file(2).name(name_index_1:name_index_2);
        Data.bonus_food_path_2 = food_file(2).name;
        end;
        
 
end;        
        %%%Image position%%%
        s          = size(food_file(1).imdata);
        ratio      = s(2)/s(1);
        image_rect_1 = [centerX-200*ratio*scale_res(1) centerY-120*scale_res(2) centerX-60*ratio*scale_res(1) centerY+20*scale_res(2)];
        image_rect_2 = [centerX+60*ratio*scale_res(1) centerY-120*scale_res(2) centerX+200*ratio*scale_res(1) centerY+20*scale_res(2)];
   
        Screen(window,'DrawText',['Your Gold item is' ' ' Data.bonus_food_1 '.'],0.1*screenRect(3),0.2*screenRect(4)-2*fontSize,textcolor);
        Screen(window,'DrawText',['Your Silver item is' ' ' Data.bonus_food_2 '.'],0.1*screenRect(3),0.2*screenRect(4),textcolor);
        Screen(window,'DrawText','During the experiment, you will see a gold or silver border around each of these items.',0.1*screenRect(3),0.6*screenRect(4),textcolor);
        Screen(window,'DrawText','If you receive Gold item as your reward, you will get 4 additional dollars.',0.1*screenRect(3),0.6*screenRect(4)+2*fontSize,textcolor);  
        Screen(window,'DrawText','If you receive Silver item as your reward, you will get 2 additional dollars.',0.1*screenRect(3),0.6*screenRect(4)+4*fontSize,textcolor);  
        Screen(window,'DrawText','Please do not forget this when you evaluate these items.',0.1*screenRect(3),0.6*screenRect(4)+6*fontSize,textcolor); 
        Screen(window,'DrawText','If you understand, please press SPACE to continue.',0.1*screenRect(3),0.6*screenRect(4)+8*fontSize,textcolor); 
        
        Screen('DrawTexture', window, food_file(1).imagetex, [], image_rect_1);
        Screen('FrameRect',window,yellow,image_rect_1,15);
        Screen('DrawTexture', window, food_file(2).imagetex, [], image_rect_2);
        Screen('FrameRect',window,silver,image_rect_2,15);    
   
        Screen('Flip', window);
        
        
        while 1;
    [keyIsDown, secs, keyCode] = KbCheck;
    if keyIsDown && keyCode(go_key); %wait for pressing SPACE. 
        break;
    end;
        end;
   
    %end;
    
    
    %%%Record experiment finish time%%%
    Data.finishtime = GetSecs;
    Data.exptime    = Data.finishtime - Data.starttime;
    
    %%%Save Data%%%
    sname    = [Data.subjectID '_bonus_food.mat'];      % Main data
    baksname = [Data.subjectID '_bonus_food_bak.mat'];  % Backup data
    save(fullfile(sub_dir,sname), 'Data', 'Trials');
    save(fullfile(bak_dir,baksname));
    
    %%%Closing Message%%%
    
    closingX = 0.1*screenRect(3);
    closingY = 0.45*screenRect(4);
    Screen('FillRect', window, black);
    Screen('TextStyle', window, 1);
    closing_text{1} = ['This is the end of the bonus item selection.']; 
    closing_text{2} = ['Thank you very much!'];
    
    for i = 1:length(closing_text)
    eval(['Screen(window,''DrawText'',closing_text{i},closingX,(closingY+((i-1)*3*fontSize)),textcolor);']);
    end
    Screen('Flip', window);
    WaitSecs(3);

    catch me
    msg   = me.message;
    sname = [Data.subjectID '_bonus_food_crash.mat'];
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
