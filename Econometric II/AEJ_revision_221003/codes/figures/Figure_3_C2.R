##Before running the matlab part (Figure3_C2_Matlab_part), please run this R part first. 

##Figure 3

#If you have not installed dplyr, please install it first
#install.packages(dplyr)
library(dplyr)

#Data loading 
mydata = read.csv("combined_main_data.csv")
mydata$wtp_minus_price<-(mydata$wtp-mydata$price)

summary <-mydata %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))


write.csv(summary,"summary_fig3.csv")


##Figure C2

#If you have not installed dplyr, please install it first
#install.packages(dplyr)
library(dplyr)

#Data loading 
mydata = read.csv("combined_main_data.csv")
mydata$wtp_minus_price<-(mydata$wtp-mydata$price)

#item (a)

mydata1 <- subset(mydata, item_id ==1)

summary1 <-mydata1 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary1,"summary_c2_a.csv")

#item (b)

mydata2 <- subset(mydata, item_id ==2)

summary2 <-mydata2 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary2,"summary_c2_b.csv")

#item (c)

mydata3 <- subset(mydata, item_id ==3)

summary3 <-mydata3 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary3,"summary_c2_c.csv")

#item (d)

mydata4 <- subset(mydata, item_id ==4)

summary4 <-mydata4 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary4,"summary_c2_d.csv")

#item (e)

mydata5 <- subset(mydata, item_id ==5)

summary5 <-mydata5 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary5,"summary_c2_e.csv")

#item (f)

mydata6 <- subset(mydata, item_id ==6)

summary6 <-mydata6 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary6,"summary_c2_f.csv")

#item (g)

mydata7 <- subset(mydata, item_id ==7)

summary7 <-mydata7 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary7,"summary_c2_g.csv")

#item (h)

mydata8 <- subset(mydata, item_id ==8)

summary8 <-mydata8 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary8,"summary_c2_h.csv")

#item (i)

mydata9 <- subset(mydata, item_id ==9)

summary9 <-mydata9 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary9,"summary_c2_i.csv")

#item (j)

mydata10 <- subset(mydata, item_id ==10)

summary10 <-mydata10 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary10,"summary_c2_j.csv")

#item (k)

mydata11 <- subset(mydata, item_id ==11)

summary11 <-mydata11 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary11,"summary_c2_k.csv")


#item (l)

mydata12 <- subset(mydata, item_id ==12)

summary12 <-mydata12 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary12,"summary_c2_l.csv")


#item (m)

mydata13 <- subset(mydata, item_id ==13)

summary13 <-mydata13 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary13,"summary_c2_m.csv")

#item (n)

mydata14 <- subset(mydata, item_id ==14)

summary14 <-mydata14 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary14,"summary_c2_n.csv")


#item (o)

mydata15 <- subset(mydata, item_id ==15)

summary15 <-mydata15 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary15,"summary_c2_o.csv")

#item (p)

mydata16 <- subset(mydata, item_id ==16)

summary16 <-mydata16 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary16,"summary_c2_p.csv")

#item (q)

mydata17 <- subset(mydata, item_id ==17)

summary17 <-mydata17 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary17,"summary_c2_q.csv")

#item (r)

mydata18 <- subset(mydata, item_id ==18)

summary18 <-mydata18 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary18,"summary_c2_r.csv")

#item (s)

mydata19 <- subset(mydata, item_id ==19)

summary19 <-mydata19 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary19,"summary_c2_s.csv")


#item (t)

mydata20 <- subset(mydata, item_id ==20)

summary20 <-mydata20 %>%
  group_by(wtp_minus_price) %>%
  summarise(mean_response = mean(response_buy))

write.csv(summary20,"summary_c2_t.csv")



#create a MATLAB script containing an evaluation function 

matlab.lines <- c(
  "function sse = sseval(z,x,y)",
  "L = z(1);",
  "k = z(2);",
  "x_0 = z(3);",
  "sse = sum((y - L ./ (1+exp(-k*(x-x_0)))).^2);",
  "end")

writeLines(matlab.lines, con="C:/Users/JAE JOON LEE/Documents/sseval.m")

#create a MATLAB script containing all the commands for figure 3 

matlab.fig3 <- c(
  "T = readtable('summary_fig3.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_3','pdf');",
  
  "clf",
  "T = readtable('summary_c2_a.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_a','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_b.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_b','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_c.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_c','pdf');", 
 
  "clf",
  "T = readtable('summary_c2_d.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_d','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_e.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_e','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_f.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_f','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_g.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_g','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_h.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_h','pdf');", 
  
  "clf",
  "T = readtable('summary_c2_i.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_i','pdf');",
  
  "clf",
  "T = readtable('summary_c2_j.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_j','pdf');",
  
  "clf",
  "T = readtable('summary_c2_k.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_k','pdf');",
  
  "clf",
  "T = readtable('summary_c2_l.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_l','pdf');",
  
  "clf",
  "T = readtable('summary_c2_m.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_m','pdf');",
  
  "clf",
  "T = readtable('summary_c2_n.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_n','pdf');",
  
  "clf",
  "T = readtable('summary_c2_o.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_o','pdf');",
  
  "clf",
  "T = readtable('summary_c2_p.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_p','pdf');",
  
  "clf",
  "T = readtable('summary_c2_q.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_q','pdf');",
  
  "clf",
  "T = readtable('summary_c2_r.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_r','pdf');",
  
  "clf",
  "T = readtable('summary_c2_s.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_s','pdf');",  
  
  "clf",
  "T = readtable('summary_c2_t.csv');",
  "T = T{:,:};",
  "x=transpose(T(:,2));",
  "y=transpose(T(:,3));",
  "z0 = rand(3,1);",
  "funct = @(z)sseval(z,x,y);",
  "best_para = fminsearch(funct, z0);",
  "a = [-4 0 4];",
  "b = [0 1 1];",
  "c = 0:.01:1;",
  "d = exp(c) ./ (1 + exp(c));",
  "e = [0.1136 0.8864 0.8864];",
  "scatter(x,y);",
  "hold on;",
  "fplot(@(i) best_para(1) ./ (1+exp(-best_para(2)*(i-best_para(3)))), [-4 4]);",
  "hold on;",
  "stairs(a,b);",
  "hold on;",
  "stairs(a,e);",
  "legend('Actual Reponses','Best Fit Logistic Function','BDM Prediction','BDM GoS Prediction','Location','Best');",
  "xlabel('WTP - Price');",
  "ylabel('% of Purchase');",
  "ylim([0 1]);",
  "xlim([-4 4]);",
  "saveas(gcf,'Figure_C2_t','pdf');")

writeLines(matlab.fig3, con="C:/Users/JAE JOON LEE/Documents/fig3.m")


#run our MATLAB script
system("matlab -nodisplay -r \"run('C:/Users/JAE JOON LEE/Documents/fig3.m'); exit\"")

