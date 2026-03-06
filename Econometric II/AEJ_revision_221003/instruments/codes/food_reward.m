function food_reward(subnum);
%%function food_reward(subnum);
%%John Clithero and Jae Joon Lee
%Updated: 18 May 2017


%%%Directories%%%
base_dir = pwd; 
pic_dir = fullfile(base_dir,'Food');
data_dir = fullfile(base_dir,'Data');
bak_dir = fullfile(base_dir,'bak');
sub = num2str(subnum);
sub_data_dir = fullfile(data_dir,sub);

%load data from bonus item selection 
bonus_data = [ sub '_bonus_food.mat'];
load(fullfile(sub_data_dir,bonus_data));
Data_bonus = Data; 
clear Data Trials; 

%%%Random seed%%%
RandStream.setGlobalStream(RandStream('mt19937ar','seed',sum(100*clock)));


% Choosing a session 
disp(' ');
fprintf('Now you will get a reward for this experiment.\n'); 
fprintf('Please roll the dice in front of you. \n\n'); 
fprintf('If you get 1 or 2, you will receive the reward on your willingness-to-pay for a snack in the 1st session. \n'); 
fprintf('If you get 3 or 4, you will receive the reward on your binary choice in the 2nd session. \n'); 
fprintf('If you get 5 or 6, you will receive the reward on your buy/no buy decision in the 3rd session. \n\n'); 
session = input(['Which number did you get on your dice?' ':  ']); 
while ~ (session <= 6) 
    session = input(['You chose the wrong number. Please select again:']);
end


%load task data for WTP %
if or (session == 1, session == 2);
wtp_data = [ sub '_wtps_food.mat'];
load(fullfile(sub_data_dir,wtp_data));

% Choosing a trial in WTP session 
range_1 = num2str(Trials.numTrials); % define the number range to pick 
disp(' ');
fprintf('You will get a reward on your willingness-to-pay for a snack in the 1st session.\n'); 
num.trial_1 = input(['Draw a number from the bag (from 1 to ' range_1 '). (This will decide on which trial you will get a reward.): ']); % show the number range to pick 
while ~ (num.trial_1 <= Trials.numTrials) 
    num.trial_1 = input(['You chose the wrong number. Please select again:']);
end

% Draw a random price 
num.card_1 = input('Next, choose a card from 1 to 10. (This will generate a random price.):  '); % make a subject to choose a random number 
while ~ (num.card_1 <= 10)
    num.card_1 = input(['You chose the wrong number. Please select again:']);
end
payment.ran_num = 0.25*randi(24,10,1); %*** if maximum WTP is over $6, it should be modified % 
payment.rand_price_1 = payment.ran_num(num.card_1); 
disp(' ');

% food & wtp in a chosen trial 
payment.time   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
payment.data = wtp_data;
payment.food_1 = Data.food_shown{num.trial_1};
I1=strfind(payment.food_1,'_');
I2=strfind(payment.food_1,'.');
payment.foodname_1 = payment.food_1(I1+1:I2-1);
payment.wtp_1 = Data.wtp(2,num.trial_1); 
rand_price_1_str = sprintf('%2.2f',payment.rand_price_1);
wtp_1_str  = sprintf('%2.2f',payment.wtp_1);
 
% wtp <= random price : give money, wtp>random price: give snack 
    disp(['The decision selected was a willingness-to-pay for ' payment.foodname_1 '.']); 
    disp(['The random price was $' rand_price_1_str '.']); 
    disp(['You stated a willingness-to-pay of $' wtp_1_str '.']);  
    
if payment.wtp_1 < payment.rand_price_1
   disp(['Therefore you do not buy the ' payment.foodname_1 '.']); 
   disp(['You will now sit and wait while other people eat their food item.']); 
   payment.first = 'none'; 
else
    disp(['Therefore you buy the ' payment.foodname_1 '.']); 
    if strcmp(payment.foodname_1,Data_bonus.bonus_food_1) == 1;     
    disp([payment.foodname_1 ' is your Gold item.']);
    disp(['By paying $' rand_price_1_str ',']);  
    disp(['You will receive $4 as well as' ' ' payment.foodname_1 '.']);
    disp(['You must eat it before you leave the experiment.']);
    payment.first = [payment.foodname_1 '+$4' '-$' rand_price_1_str];
    elseif strcmp(payment.foodname_1,Data_bonus.bonus_food_2) == 1;     
    disp([payment.foodname_1 ' is your Silver item.']);
    disp(['By paying $' rand_price_1_str ',']);  
    disp(['You will receive $2 as well as' ' ' payment.foodname_1 '.']);
    disp(['You must eat it before you leave the experiment.']);
    payment.first = [payment.foodname_1 '+$2' '-$' rand_price_1_str];
    else
    disp(['By paying $' rand_price_1_str ',']);  
    disp(['You will receive ' payment.foodname_1 '.']);
    disp(['You must eat it before you leave the experiment.']);   
    payment.first = [payment.foodname_1 '-$' rand_price_1_str];       
    end
end


%load task data for 2AFC %
elseif or (session == 3, session == 4);
 
afc_data = [ sub '_2afc_food.mat'];
load(fullfile(sub_data_dir,afc_data));

disp(' ');
fprintf('You will get a reward on a binary choice in the 2nd session.\n');  
range_2 = num2str(Trials.numTrials); % define the number range to pick 

% Choosing a trial in 2afc session 
num.trial_2 = input(['Draw a number from the bag (from 1 to ' range_2 '). (This will decide on which trial you will get a reward.): ']); % show the number range to pick 
while ~(num.trial_2 <= Trials.numTrials) 
    num.trial_2 = input(['You chose the wrong number. Please select again:']);
end
disp(' ');
payment.time   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
payment.data = afc_data;

payment.food_L_2 = Data.food_shown_L{num.trial_2};
I1=strfind(payment.food_L_2,'_');
I2=strfind(payment.food_L_2,'.');
payment.food_L_2_str = payment.food_L_2(I1+1:I2-1);

payment.food_R_2 = Data.food_shown_R{num.trial_2};
r1=strfind(payment.food_R_2,'_');
r2=strfind(payment.food_R_2,'.');
payment.food_R_2_str = payment.food_R_2(r1+1:r2-1);

payment.choice_2 = Data.choice(num.trial_2);

disp(['The decision selected was between the ' payment.food_L_2_str ' and the ' payment.food_R_2_str '.' ]); 

if payment.choice_2 == 1 
disp(['You chose the ' payment.food_L_2_str '.' ]); 
     if strcmp(payment.food_L_2_str,Data_bonus.bonus_food_1) == 1;
     disp(['This is your Gold item.' ]); 
     disp(['As a result, You will receive your food item as well as $4 now.']);  
     payment.second = [payment.food_L_2_str '+$4'];
     elseif strcmp(payment.food_L_2_str,Data_bonus.bonus_food_2) == 1;
     disp(['This is your Silver item.' ]); 
     disp(['As a result, You will receive your food item as well as $2 now.']);  
     payment.second = [payment.food_L_2_str '+$2'];  
     else
     disp(['You will receive your food item now.' ]); 
     payment.second = payment.food_L_2_str;
     end
disp(['You must eat it before you leave the experiment.' ]);

elseif payment.choice_2 == 2 
    disp(['You chose the ' payment.food_R_2_str '.' ]); 
     if strcmp(payment.food_R_2_str,Data_bonus.bonus_food_1) == 1;
     disp(['This is your Gold item.' ]); 
     disp(['As a result, You will receive your food item as well as $4 now.']);  
     payment.second = [payment.food_R_2_str '+$4'];
     elseif strcmp(payment.food_R_2_str,Data_bonus.bonus_food_2) == 1;
     disp(['This is your Silver item.' ]); 
     disp(['As a result, You will receive your food item as well as $2 now.']);  
     payment.second = [payment.food_R_2_str '+$2'];
     else
     disp(['You will receive your food item now.' ]); 
     payment.second = payment.food_R_2_str;
     end
disp(['You must eat it before you leave the experiment.' ]);

end


%load task data for BUY session %
else
    
buy_data = [ sub '_buying_food.mat'];
load(fullfile(sub_data_dir,buy_data));

disp(' ');
fprintf('You will get a reward on your buy/no buy decision in the 3rd session.\n');  
range_3 = num2str(Trials.numTrials); % define the number range to pick 

% Choosing a trial in BUY session 
num.trial_3 = input(['Draw a number from the bag (from 1 to ' range_3 '). (This will decide on which trial you will get a reward.): ']); % show the number range to pick 
while ~(num.trial_3 <= Trials.numTrials) 
    num.trial_3 = input(['You chose the wrong number. Please select again:']);
end
payment.time   = datestr(now, 'yyyy-mm-dd HH:MM:SS:FFF');
payment.data = buy_data;
payment.food_3 = Data.food_shown{num.trial_3};
I1=strfind(payment.food_3,'_');
I2=strfind(payment.food_3,'.');
payment.foodname_3 = payment.food_3(I1+1:I2-1);
payment.price = Data.predicted_wtp(2,num.trial_3); 
payment.choice_3 = Data.answer(2,num.trial_3);
price_3_str = sprintf('%2.2f',payment.price);
disp('');
disp(['The decision selected was the option to buy the ' payment.foodname_3 ' at $' price_3_str '.' ]); 

if payment.choice_3 == 1 %yes
 disp(['You chose yes.' ]);  
 
    if strcmp(payment.foodname_3,Data_bonus.bonus_food_1) == 1;
    disp([payment.foodname_3 ' is your Gold item.']);
    disp(['By paying $' price_3_str ',']);  
    disp(['You will receive $4 as well as' ' the ' payment.foodname_3 '.']);
    disp(['You must eat it before you leave the experiment.']);      
    payment.third = [payment.foodname_3 '+$4' '-$' price_3_str];
    
    elseif strcmp(payment.foodname_3,Data_bonus.bonus_food_2) == 1;
    disp([payment.foodname_3 ' is your Silver item.']);
    disp(['By paying $' price_3_str ',']);  
    disp(['You will receive $2 as well as' ' the ' payment.foodname_3 '.']);
    disp(['You must eat it before you leave the experiment.']);      
    payment.third = [payment.foodname_3 '+$2' '-$' price_3_str];

    else
    disp(['Therefore $' price_3_str ' will be deducted from your earnings.']);     
    disp(['You will receive your food item now,']);
    disp(['and you must eat it before you leave the experiment.']);      
    payment.third = [payment.foodname_3 '-$' price_3_str];
    
    end
    
elseif payment.choice_3 == 2 %no
   disp(['You chose no.' ]);  
   disp(['Therefore you do not buy the ' payment.foodname_3 '.']); 
   disp(['You will now sit and wait while other people eat their food item.']); 
   payment.third = 'none'; 

end


end

disp(' ');

disp('THANK YOU FOR YOUR PARTICIPATION!');

disp(' ');

WaitSecs(5);

%%%save%%%
sname = [sub '_reward'];
fname = fullfile(sub_data_dir,sname);
while exist([fname '.mat']) %don't overwrite existing file if accidently use same subnum
    fname = [fname '+'];
end
save(fname,'num','payment');

