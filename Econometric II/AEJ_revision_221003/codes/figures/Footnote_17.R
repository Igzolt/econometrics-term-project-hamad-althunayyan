## Footnote 17 as the robustness checks for section 8 
# Please run the code for Figure 8 first. 

#MSE of Boosted(WOB)

#Data loading 
mydata = read.csv("combined_main_data.csv")
mydata$response_buy2 <- ifelse(mydata$response_buy==1,'yes','nope')
mydata$response_buy2 <- as.factor(mydata$response_buy2)
mydata$item_id.f <- factor(mydata$item_id)
mydata$subj_idx.f <- factor(mydata$subj_idx)
mydata$wtp2 <- mydata$wtp^2
mydata$wtp3 <- mydata$wtp^3
mydata$surplus <- mydata$wtp - mydata$price
mydata$surplus2 <- mydata$surplus^2
mydata$surplus3 <- mydata$surplus^3
options(scipen = 999)
options(digits=5)

#If you have not installed any packages given below, please install first:
#install.packages("caret")
#install.packages("glmnet")
#install.packages("randomForest")
#install.packages("pROC")
#install.packages("dismo")
#install.packages("gbm")
#install.packages("InformationValue")
#install.packages("plotrix") 

library(caret)
library(glmnet)
library(randomForest)
library(pROC)
library(dismo)
library(gbm)
library(InformationValue)
library("plotrix") 

q_yes_val_buy = mean(mydata$response_buy)

#Sampling from 5 stratification based on % of Buy decisions 

mydata_1<- subset(mydata, yes_percent <= 0.4125)
mydata_2<- subset(mydata, (yes_percent > 0.4125)&(yes_percent <= 0.5376))
mydata_3<- subset(mydata, (yes_percent > 0.5376)&(yes_percent <= 0.6100))
mydata_4<- subset(mydata, (yes_percent > 0.6100)&(yes_percent <= 0.6900))
mydata_5<- subset(mydata,yes_percent > 0.6900)


mse_Boosted_WOB <- matrix(0,50,1)


#Spliting into the train/test sample 

for (i in 1:50) {
  set.seed(i)
  #stratified sampling
  
  train_1=sample (1040,936)
  train_1.data=mydata_1[train_1,]
  test_1.data=mydata_1[-train_1,]
  
  train_2=sample (800,720)
  train_2.data=mydata_2[train_2,]
  test_2.data=mydata_2[-train_2,]
  
  train_3=sample (800,720)
  train_3.data=mydata_3[train_3,]
  test_3.data=mydata_3[-train_3,]
  
  train_4=sample (880,792)
  train_4.data=mydata_4[train_4,]
  test_4.data=mydata_4[-train_4,]
  
  train_5=sample (880,792)
  train_5.data=mydata_5[train_5,]
  test_5.data=mydata_5[-train_5,]
  
  train_6.data <- rbind(train_1.data, train_2.data)
  test_6.data <- rbind(test_1.data, test_2.data)
  
  train_7.data <- rbind(train_6.data, train_3.data)
  test_7.data <- rbind(test_6.data, test_3.data)
  
  train_8.data <- rbind(train_7.data, train_4.data)
  test_8.data <- rbind(test_7.data, test_4.data)
  
  train_9.data <- rbind(train_8.data, train_5.data)
  test.data <- rbind(test_8.data, test_5.data)
  
  #Firstly, take the largest training set and estimate & predict the model. 
  ## For N=3960  (largest training set)
  train.data<-train_9.data[sample(nrow(train_9.data),3960), ] 
  test_j.data <-rbind(train.data, test.data)
  
  #Calculate how many times each food was chosen at the subject level. 
  #For some reasons, for-loop did not work well, so I simply listed each iteration. 
  
  train_manu <- aggregate(train.data$choice_replace1, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_1 <-train.data$x
  train.data$x<-NULL
  train_manu <- aggregate(train.data$choice_replace2, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_2 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace3, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_3 <-train.data$x
  train.data$x<-NULL
  train_manu <- aggregate(train.data$choice_replace4, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_4 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace5, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_5 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace6, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_6 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace7, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_7 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace8, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_8 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace9, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_9 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace10, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_10 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace11, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_11<-train.data$x
  train.data$x<-NULL
  train_manu <- aggregate(train.data$choice_replace12, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_12 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace13, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_13 <-train.data$x
  train.data$x<-NULL
  train_manu <- aggregate(train.data$choice_replace14, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_14 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace15, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_15 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace16, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_16 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace17, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_17 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace18, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_18 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace19, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_19 <-train.data$x
  train.data$x<-NULL  
  train_manu <- aggregate(train.data$choice_replace20, by=list(subj_idx=train.data$subj_idx), FUN=sum)
  train.data <- merge(train.data, train_manu, all=TRUE)
  train.data$choice_re_20 <-train.data$x
  train.data$x<-NULL  
  train.data$sums <- train.data$choice_re_1+train.data$choice_re_2+train.data$choice_re_3+train.data$choice_re_4+train.data$choice_re_5+train.data$choice_re_6+train.data$choice_re_7+train.data$choice_re_8+train.data$choice_re_9+train.data$choice_re_10+train.data$choice_re_11+train.data$choice_re_12+train.data$choice_re_13+train.data$choice_re_14+train.data$choice_re_15+train.data$choice_re_16+train.data$choice_re_17+train.data$choice_re_18+train.data$choice_re_19+train.data$choice_re_20
  
  
  #Calculate and generate the fraction variables 
  
  train.data$chosen_number1 <- train.data$choice_re_1/train.data$sums
  train.data$chosen_number2 <- train.data$choice_re_2/train.data$sums 
  train.data$chosen_number3 <- train.data$choice_re_3/train.data$sums  
  train.data$chosen_number4 <- train.data$choice_re_4/train.data$sums 
  train.data$chosen_number5 <- train.data$choice_re_5/train.data$sums   
  train.data$chosen_number6 <- train.data$choice_re_6/train.data$sums
  train.data$chosen_number7 <- train.data$choice_re_7/train.data$sums 
  train.data$chosen_number8 <- train.data$choice_re_8/train.data$sums  
  train.data$chosen_number9 <- train.data$choice_re_9/train.data$sums 
  train.data$chosen_number10 <- train.data$choice_re_10/train.data$sums   
  train.data$chosen_number11 <- train.data$choice_re_11/train.data$sums
  train.data$chosen_number12 <- train.data$choice_re_12/train.data$sums 
  train.data$chosen_number13 <- train.data$choice_re_13/train.data$sums  
  train.data$chosen_number14 <- train.data$choice_re_14/train.data$sums 
  train.data$chosen_number15 <- train.data$choice_re_15/train.data$sums   
  train.data$chosen_number16 <- train.data$choice_re_16/train.data$sums
  train.data$chosen_number17 <- train.data$choice_re_17/train.data$sums 
  train.data$chosen_number18 <- train.data$choice_re_18/train.data$sums  
  train.data$chosen_number19 <- train.data$choice_re_19/train.data$sums 
  train.data$chosen_number20 <- train.data$choice_re_20/train.data$sums  
  train.data$priceXcount1 <- train.data$chosen_number1*train.data$price
  train.data$priceXcount2 <- train.data$chosen_number2*train.data$price 
  train.data$priceXcount3 <- train.data$chosen_number3*train.data$price   
  train.data$priceXcount4 <- train.data$chosen_number4*train.data$price   
  train.data$priceXcount5 <- train.data$chosen_number5*train.data$price 
  train.data$priceXcount6 <- train.data$chosen_number6*train.data$price  
  train.data$priceXcount7 <- train.data$chosen_number7*train.data$price   
  train.data$priceXcount8 <- train.data$chosen_number8*train.data$price   
  train.data$priceXcount9 <- train.data$chosen_number9*train.data$price   
  train.data$priceXcount10 <- train.data$chosen_number10*train.data$price   
  train.data$priceXcount11 <- train.data$chosen_number11*train.data$price
  train.data$priceXcount12 <- train.data$chosen_number12*train.data$price 
  train.data$priceXcount13 <- train.data$chosen_number13*train.data$price   
  train.data$priceXcount14 <- train.data$chosen_number14*train.data$price   
  train.data$priceXcount15 <- train.data$chosen_number15*train.data$price 
  train.data$priceXcount16 <- train.data$chosen_number16*train.data$price  
  train.data$priceXcount17 <- train.data$chosen_number17*train.data$price   
  train.data$priceXcount18 <- train.data$chosen_number18*train.data$price   
  train.data$priceXcount19 <- train.data$chosen_number19*train.data$price   
  train.data$priceXcount20 <- train.data$chosen_number10*train.data$price   
  
  chosen_variables <- paste("chosen_number", 1:20, sep="")
  
  for (p in 1:nrow(train.data)) {
    train.data$chosen_number[p]<-train.data[chosen_variables[train.data$item_id][p]][p,]
  }
  
  chosen_set <- train.data[chosen_variables]
  train.data$stdCount <-apply(chosen_set,1,sd)
  train.data$stdCount_2 <- train.data$stdCount^2
  train.data$stdCount_3 <- train.data$stdCount^3 
  
  #Generate the rank variable from the fraction variables 
  
  chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
  train.data$rank1 <- chosen_set$chosen_number1.1
  train.data$rank2 <- chosen_set$chosen_number2.1 
  train.data$rank3 <- chosen_set$chosen_number3.1
  train.data$rank4 <- chosen_set$chosen_number4.1  
  train.data$rank5 <- chosen_set$chosen_number5.1
  train.data$rank6 <- chosen_set$chosen_number6.1 
  train.data$rank7 <- chosen_set$chosen_number7.1
  train.data$rank8 <- chosen_set$chosen_number8.1  
  train.data$rank9 <- chosen_set$chosen_number9.1
  train.data$rank10 <- chosen_set$chosen_number10.1 
  train.data$rank11 <- chosen_set$chosen_number11.1
  train.data$rank12 <- chosen_set$chosen_number12.1 
  train.data$rank13 <- chosen_set$chosen_number13.1
  train.data$rank14 <- chosen_set$chosen_number14.1  
  train.data$rank15 <- chosen_set$chosen_number15.1
  train.data$rank16 <- chosen_set$chosen_number16.1 
  train.data$rank17 <- chosen_set$chosen_number17.1
  train.data$rank18 <- chosen_set$chosen_number18.1  
  train.data$rank19 <- chosen_set$chosen_number19.1
  train.data$rank20 <- chosen_set$chosen_number20.1 
  
  rank_variables <- paste("rank", 1:20, sep="")
  for (q in 1:nrow(train.data)) {
    train.data$rank[q]<-train.data[rank_variables[train.data$item_id][q]][q,]
  }
  
  
  ##Repeat the same procedure for the test set (The fraction & ranks are caculated based on both the training & the test set for the test.) 
  
  test_manu <- aggregate(test_j.data$choice_replace1, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_1 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace2, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_2 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace3, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_3 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace4, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_4 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace5, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_5 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace6, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_6 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace7, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_7 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace8, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_8 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace9, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_9 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace10, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_10 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace11, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_11 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace12, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_12 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace13, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_13 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace14, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_14 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace15, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_15 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace16, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_16 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace17, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_17 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace18, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_18 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace19, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_19 <-test.data$x
  test.data$x<-NULL
  test_manu <- aggregate(test_j.data$choice_replace20, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
  test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
  test.data$choice_re_20 <-test.data$x
  test.data$x<-NULL
  test.data$sums <- test.data$choice_re_1+test.data$choice_re_2+test.data$choice_re_3+test.data$choice_re_4+test.data$choice_re_5+test.data$choice_re_6+test.data$choice_re_7+test.data$choice_re_8+test.data$choice_re_9+test.data$choice_re_10+test.data$choice_re_11+test.data$choice_re_12+test.data$choice_re_13+test.data$choice_re_14+test.data$choice_re_15+test.data$choice_re_16+test.data$choice_re_17+test.data$choice_re_18+test.data$choice_re_19+test.data$choice_re_20
  test.data$chosen_number1 <- test.data$choice_re_1/test.data$sums  
  test.data$chosen_number2 <- test.data$choice_re_2/test.data$sums     
  test.data$chosen_number3 <- test.data$choice_re_3/test.data$sums   
  test.data$chosen_number4 <- test.data$choice_re_4/test.data$sums  
  test.data$chosen_number5 <- test.data$choice_re_5/test.data$sums   
  test.data$chosen_number6 <- test.data$choice_re_6/test.data$sums  
  test.data$chosen_number7 <- test.data$choice_re_7/test.data$sums   
  test.data$chosen_number8 <- test.data$choice_re_8/test.data$sums  
  test.data$chosen_number9 <- test.data$choice_re_9/test.data$sums  
  test.data$chosen_number10 <- test.data$choice_re_10/test.data$sums  
  test.data$chosen_number11 <- test.data$choice_re_11/test.data$sums  
  test.data$chosen_number12 <- test.data$choice_re_12/test.data$sums     
  test.data$chosen_number13 <- test.data$choice_re_13/test.data$sums   
  test.data$chosen_number14 <- test.data$choice_re_14/test.data$sums  
  test.data$chosen_number15 <- test.data$choice_re_15/test.data$sums   
  test.data$chosen_number16 <- test.data$choice_re_16/test.data$sums  
  test.data$chosen_number17 <- test.data$choice_re_17/test.data$sums   
  test.data$chosen_number18 <- test.data$choice_re_18/test.data$sums  
  test.data$chosen_number19 <- test.data$choice_re_19/test.data$sums  
  test.data$chosen_number20 <- test.data$choice_re_20/test.data$sums   
  
  test.data$priceXcount1 <- test.data$chosen_number1*test.data$price
  test.data$priceXcount2 <- test.data$chosen_number2*test.data$price
  test.data$priceXcount3 <- test.data$chosen_number3*test.data$price
  test.data$priceXcount4 <- test.data$chosen_number4*test.data$price
  test.data$priceXcount5 <- test.data$chosen_number5*test.data$price
  test.data$priceXcount6 <- test.data$chosen_number6*test.data$price
  test.data$priceXcount7 <- test.data$chosen_number7*test.data$price
  test.data$priceXcount8 <- test.data$chosen_number8*test.data$price
  test.data$priceXcount9 <- test.data$chosen_number9*test.data$price
  test.data$priceXcount10 <- test.data$chosen_number10*test.data$price 
  test.data$priceXcount11 <- test.data$chosen_number11*test.data$price
  test.data$priceXcount12 <- test.data$chosen_number12*test.data$price
  test.data$priceXcount13 <- test.data$chosen_number13*test.data$price
  test.data$priceXcount14 <- test.data$chosen_number14*test.data$price
  test.data$priceXcount15 <- test.data$chosen_number15*test.data$price
  test.data$priceXcount16 <- test.data$chosen_number16*test.data$price
  test.data$priceXcount17 <- test.data$chosen_number17*test.data$price
  test.data$priceXcount18 <- test.data$chosen_number18*test.data$price
  test.data$priceXcount19 <- test.data$chosen_number19*test.data$price
  test.data$priceXcount20 <- test.data$chosen_number20*test.data$price 
  
  chosen_variables <- paste("chosen_number", 1:20, sep="")
  
  for (s in 1:nrow(test.data)) {
    test.data$chosen_number[s]<-test.data[chosen_variables[test.data$item_id][s]][s,]
  }
  
  chosen_set <- test.data[chosen_variables]
  test.data$stdCount <-apply(chosen_set,1,sd)
  test.data$stdCount_2 <- test.data$stdCount^2
  test.data$stdCount_3 <- test.data$stdCount^3 
  
  chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
  test.data$rank1 <- chosen_set$chosen_number1.1
  test.data$rank2 <- chosen_set$chosen_number2.1
  test.data$rank3 <- chosen_set$chosen_number3.1
  test.data$rank4 <- chosen_set$chosen_number4.1  
  test.data$rank5 <- chosen_set$chosen_number5.1
  test.data$rank6 <- chosen_set$chosen_number6.1
  test.data$rank7 <- chosen_set$chosen_number7.1
  test.data$rank8 <- chosen_set$chosen_number8.1    
  test.data$rank9 <- chosen_set$chosen_number9.1
  test.data$rank10 <- chosen_set$chosen_number10.1    
  test.data$rank11 <- chosen_set$chosen_number11.1
  test.data$rank12 <- chosen_set$chosen_number12.1
  test.data$rank13 <- chosen_set$chosen_number13.1
  test.data$rank14 <- chosen_set$chosen_number14.1  
  test.data$rank15 <- chosen_set$chosen_number15.1
  test.data$rank16 <- chosen_set$chosen_number16.1
  test.data$rank17 <- chosen_set$chosen_number17.1
  test.data$rank18 <- chosen_set$chosen_number18.1    
  test.data$rank19 <- chosen_set$chosen_number19.1
  test.data$rank20 <- chosen_set$chosen_number20.1    
  
  rank_variables <- paste("rank", 1:20, sep="")
  for (u in 1:nrow(test.data)) {
    test.data$rank[u]<-test.data[rank_variables[test.data$item_id][u]][u,]
  }
  
  
  #Boosted(WOB)
  objControl_2 <- trainControl(method='cv', number=5, returnResamp='none', summaryFunction = twoClassSummary, classProbs = TRUE)
  objModel <- train(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, method='gbm', trControl=objControl_2, metric = "ROC",preProc = c("center", "scale"))
  predictions <- predict(object=objModel, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_Boosted_WOB[i,1] = mean((predictions$yes-y_test)^2)
  
  
}

colMeans(mse_Boosted_WOB)



###optimal pricing ###

mydata = read.csv("combined_main_data.csv")
newdata = read.csv("reduced_data.csv")
mydata$response_buy2 <- ifelse(mydata$response_buy==1,'yes','nope')
mydata$response_buy2 <- as.factor(mydata$response_buy2)
mydata$item_id.f <- factor(mydata$item_id)
mydata$subj_idx.f <- factor(mydata$subj_idx)
mydata$wtp2 <- mydata$wtp^2
mydata$wtp3 <- mydata$wtp^3
mydata$surplus <- mydata$wtp - mydata$price
options(scipen = 999)
options(digits=5)
library(caret)
library(glmnet)
library(randomForest)
library(pROC)
library(dismo)
library(gbm)

train.data <-mydata
test.data <- mydata
test_j.data <-train.data

train_manu <- aggregate(train.data$choice_replace1, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_1 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace2, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_2 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace3, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_3 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace4, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_4 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace5, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_5 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace6, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_6 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace7, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_7 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace8, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_8 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace9, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_9 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace10, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_10 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace11, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_11<-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace12, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_12 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace13, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_13 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace14, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_14 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace15, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_15 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace16, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_16 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace17, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_17 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace18, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_18 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace19, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_19 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace20, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_20 <-train.data$x
train.data$x<-NULL  
train.data$sums <- train.data$choice_re_1+train.data$choice_re_2+train.data$choice_re_3+train.data$choice_re_4+train.data$choice_re_5+train.data$choice_re_6+train.data$choice_re_7+train.data$choice_re_8+train.data$choice_re_9+train.data$choice_re_10+train.data$choice_re_11+train.data$choice_re_12+train.data$choice_re_13+train.data$choice_re_14+train.data$choice_re_15+train.data$choice_re_16+train.data$choice_re_17+train.data$choice_re_18+train.data$choice_re_19+train.data$choice_re_20


#Calculate and generate the fraction variables 

train.data$chosen_number1 <- train.data$choice_re_1/train.data$sums
train.data$chosen_number2 <- train.data$choice_re_2/train.data$sums 
train.data$chosen_number3 <- train.data$choice_re_3/train.data$sums  
train.data$chosen_number4 <- train.data$choice_re_4/train.data$sums 
train.data$chosen_number5 <- train.data$choice_re_5/train.data$sums   
train.data$chosen_number6 <- train.data$choice_re_6/train.data$sums
train.data$chosen_number7 <- train.data$choice_re_7/train.data$sums 
train.data$chosen_number8 <- train.data$choice_re_8/train.data$sums  
train.data$chosen_number9 <- train.data$choice_re_9/train.data$sums 
train.data$chosen_number10 <- train.data$choice_re_10/train.data$sums   
train.data$chosen_number11 <- train.data$choice_re_11/train.data$sums
train.data$chosen_number12 <- train.data$choice_re_12/train.data$sums 
train.data$chosen_number13 <- train.data$choice_re_13/train.data$sums  
train.data$chosen_number14 <- train.data$choice_re_14/train.data$sums 
train.data$chosen_number15 <- train.data$choice_re_15/train.data$sums   
train.data$chosen_number16 <- train.data$choice_re_16/train.data$sums
train.data$chosen_number17 <- train.data$choice_re_17/train.data$sums 
train.data$chosen_number18 <- train.data$choice_re_18/train.data$sums  
train.data$chosen_number19 <- train.data$choice_re_19/train.data$sums 
train.data$chosen_number20 <- train.data$choice_re_20/train.data$sums  
train.data$priceXcount1 <- train.data$chosen_number1*train.data$price
train.data$priceXcount2 <- train.data$chosen_number2*train.data$price 
train.data$priceXcount3 <- train.data$chosen_number3*train.data$price   
train.data$priceXcount4 <- train.data$chosen_number4*train.data$price   
train.data$priceXcount5 <- train.data$chosen_number5*train.data$price 
train.data$priceXcount6 <- train.data$chosen_number6*train.data$price  
train.data$priceXcount7 <- train.data$chosen_number7*train.data$price   
train.data$priceXcount8 <- train.data$chosen_number8*train.data$price   
train.data$priceXcount9 <- train.data$chosen_number9*train.data$price   
train.data$priceXcount10 <- train.data$chosen_number10*train.data$price   
train.data$priceXcount11 <- train.data$chosen_number11*train.data$price
train.data$priceXcount12 <- train.data$chosen_number12*train.data$price 
train.data$priceXcount13 <- train.data$chosen_number13*train.data$price   
train.data$priceXcount14 <- train.data$chosen_number14*train.data$price   
train.data$priceXcount15 <- train.data$chosen_number15*train.data$price 
train.data$priceXcount16 <- train.data$chosen_number16*train.data$price  
train.data$priceXcount17 <- train.data$chosen_number17*train.data$price   
train.data$priceXcount18 <- train.data$chosen_number18*train.data$price   
train.data$priceXcount19 <- train.data$chosen_number19*train.data$price   
train.data$priceXcount20 <- train.data$chosen_number10*train.data$price   

chosen_variables <- paste("chosen_number", 1:20, sep="")

for (p in 1:nrow(train.data)) {
  train.data$chosen_number[p]<-train.data[chosen_variables[train.data$item_id][p]][p,]
}

chosen_set <- train.data[chosen_variables]
train.data$stdCount <-apply(chosen_set,1,sd)
train.data$stdCount_2 <- train.data$stdCount^2
train.data$stdCount_3 <- train.data$stdCount^3 

#Generate the rank variable from the fraction variables 

chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
train.data$rank1 <- chosen_set$chosen_number1.1
train.data$rank2 <- chosen_set$chosen_number2.1 
train.data$rank3 <- chosen_set$chosen_number3.1
train.data$rank4 <- chosen_set$chosen_number4.1  
train.data$rank5 <- chosen_set$chosen_number5.1
train.data$rank6 <- chosen_set$chosen_number6.1 
train.data$rank7 <- chosen_set$chosen_number7.1
train.data$rank8 <- chosen_set$chosen_number8.1  
train.data$rank9 <- chosen_set$chosen_number9.1
train.data$rank10 <- chosen_set$chosen_number10.1 
train.data$rank11 <- chosen_set$chosen_number11.1
train.data$rank12 <- chosen_set$chosen_number12.1 
train.data$rank13 <- chosen_set$chosen_number13.1
train.data$rank14 <- chosen_set$chosen_number14.1  
train.data$rank15 <- chosen_set$chosen_number15.1
train.data$rank16 <- chosen_set$chosen_number16.1 
train.data$rank17 <- chosen_set$chosen_number17.1
train.data$rank18 <- chosen_set$chosen_number18.1  
train.data$rank19 <- chosen_set$chosen_number19.1
train.data$rank20 <- chosen_set$chosen_number20.1 

rank_variables <- paste("rank", 1:20, sep="")
for (q in 1:nrow(train.data)) {
  train.data$rank[q]<-train.data[rank_variables[train.data$item_id][q]][q,]
}


##Repeat the same procedure for the test set (The fractions & ranks are caculated based on both the training & the test set for the test.) 

test_manu <- aggregate(test_j.data$choice_replace1, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_1 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace2, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_2 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace3, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_3 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace4, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_4 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace5, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_5 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace6, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_6 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace7, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_7 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace8, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_8 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace9, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_9 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace10, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_10 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace11, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_11 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace12, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_12 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace13, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_13 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace14, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_14 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace15, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_15 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace16, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_16 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace17, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_17 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace18, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_18 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace19, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_19 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace20, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_20 <-test.data$x
test.data$x<-NULL
test.data$sums <- test.data$choice_re_1+test.data$choice_re_2+test.data$choice_re_3+test.data$choice_re_4+test.data$choice_re_5+test.data$choice_re_6+test.data$choice_re_7+test.data$choice_re_8+test.data$choice_re_9+test.data$choice_re_10+test.data$choice_re_11+test.data$choice_re_12+test.data$choice_re_13+test.data$choice_re_14+test.data$choice_re_15+test.data$choice_re_16+test.data$choice_re_17+test.data$choice_re_18+test.data$choice_re_19+test.data$choice_re_20
test.data$chosen_number1 <- test.data$choice_re_1/test.data$sums  
test.data$chosen_number2 <- test.data$choice_re_2/test.data$sums     
test.data$chosen_number3 <- test.data$choice_re_3/test.data$sums   
test.data$chosen_number4 <- test.data$choice_re_4/test.data$sums  
test.data$chosen_number5 <- test.data$choice_re_5/test.data$sums   
test.data$chosen_number6 <- test.data$choice_re_6/test.data$sums  
test.data$chosen_number7 <- test.data$choice_re_7/test.data$sums   
test.data$chosen_number8 <- test.data$choice_re_8/test.data$sums  
test.data$chosen_number9 <- test.data$choice_re_9/test.data$sums  
test.data$chosen_number10 <- test.data$choice_re_10/test.data$sums  
test.data$chosen_number11 <- test.data$choice_re_11/test.data$sums  
test.data$chosen_number12 <- test.data$choice_re_12/test.data$sums     
test.data$chosen_number13 <- test.data$choice_re_13/test.data$sums   
test.data$chosen_number14 <- test.data$choice_re_14/test.data$sums  
test.data$chosen_number15 <- test.data$choice_re_15/test.data$sums   
test.data$chosen_number16 <- test.data$choice_re_16/test.data$sums  
test.data$chosen_number17 <- test.data$choice_re_17/test.data$sums   
test.data$chosen_number18 <- test.data$choice_re_18/test.data$sums  
test.data$chosen_number19 <- test.data$choice_re_19/test.data$sums  
test.data$chosen_number20 <- test.data$choice_re_20/test.data$sums   

test.data$priceXcount1 <- test.data$chosen_number1*test.data$price
test.data$priceXcount2 <- test.data$chosen_number2*test.data$price
test.data$priceXcount3 <- test.data$chosen_number3*test.data$price
test.data$priceXcount4 <- test.data$chosen_number4*test.data$price
test.data$priceXcount5 <- test.data$chosen_number5*test.data$price
test.data$priceXcount6 <- test.data$chosen_number6*test.data$price
test.data$priceXcount7 <- test.data$chosen_number7*test.data$price
test.data$priceXcount8 <- test.data$chosen_number8*test.data$price
test.data$priceXcount9 <- test.data$chosen_number9*test.data$price
test.data$priceXcount10 <- test.data$chosen_number10*test.data$price 
test.data$priceXcount11 <- test.data$chosen_number11*test.data$price
test.data$priceXcount12 <- test.data$chosen_number12*test.data$price
test.data$priceXcount13 <- test.data$chosen_number13*test.data$price
test.data$priceXcount14 <- test.data$chosen_number14*test.data$price
test.data$priceXcount15 <- test.data$chosen_number15*test.data$price
test.data$priceXcount16 <- test.data$chosen_number16*test.data$price
test.data$priceXcount17 <- test.data$chosen_number17*test.data$price
test.data$priceXcount18 <- test.data$chosen_number18*test.data$price
test.data$priceXcount19 <- test.data$chosen_number19*test.data$price
test.data$priceXcount20 <- test.data$chosen_number20*test.data$price 

chosen_variables <- paste("chosen_number", 1:20, sep="")

for (s in 1:nrow(test.data)) {
  test.data$chosen_number[s]<-test.data[chosen_variables[test.data$item_id][s]][s,]
}

chosen_set <- test.data[chosen_variables]
test.data$stdCount <-apply(chosen_set,1,sd)
test.data$stdCount_2 <- test.data$stdCount^2
test.data$stdCount_3 <- test.data$stdCount^3 

chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
test.data$rank1 <- chosen_set$chosen_number1.1
test.data$rank2 <- chosen_set$chosen_number2.1
test.data$rank3 <- chosen_set$chosen_number3.1
test.data$rank4 <- chosen_set$chosen_number4.1  
test.data$rank5 <- chosen_set$chosen_number5.1
test.data$rank6 <- chosen_set$chosen_number6.1
test.data$rank7 <- chosen_set$chosen_number7.1
test.data$rank8 <- chosen_set$chosen_number8.1    
test.data$rank9 <- chosen_set$chosen_number9.1
test.data$rank10 <- chosen_set$chosen_number10.1    
test.data$rank11 <- chosen_set$chosen_number11.1
test.data$rank12 <- chosen_set$chosen_number12.1
test.data$rank13 <- chosen_set$chosen_number13.1
test.data$rank14 <- chosen_set$chosen_number14.1  
test.data$rank15 <- chosen_set$chosen_number15.1
test.data$rank16 <- chosen_set$chosen_number16.1
test.data$rank17 <- chosen_set$chosen_number17.1
test.data$rank18 <- chosen_set$chosen_number18.1    
test.data$rank19 <- chosen_set$chosen_number19.1
test.data$rank20 <- chosen_set$chosen_number20.1    

rank_variables <- paste("rank", 1:20, sep="")
for (u in 1:nrow(test.data)) {
  test.data$rank[u]<-test.data[rank_variables[test.data$item_id][u]][u,]
}


#estimate rf(WO) model 

#RF_Core + WTP	

rfx3 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)


# prediction from the estimated rf(WO) model 
library(dplyr)
newdata$item_id.f <- factor(newdata$item_id)
newdata$subj_idx.f <- factor(newdata$subj_idx)

profit_mat_5 <- matrix(0,1100,5751)
for (i in 1:5751) {
  a=(i-1)/1000
  newdata$price <- a
  newdata$price2 <- newdata$price^2
  newdata$price3 <- newdata$price^3
  newdata$price4 <- newdata$price^4
  
  predictions <- predict(object=rf, newdata, type='prob')
  
  profit_mat_5[,i] = a*predictions[,2]
}

price_mat_5 <- matrix(0,1100,2)
for (j in 1:1100) {
  price_mat_5[j,1] = (which.max(profit_mat_5[j,])-1)/1000
}

price_mat_5[,2] <-newdata$wtp

write.csv(price_mat_5, "price_mat_footnote_17.csv")
FIGURE8a <-price_mat_5
colnames(FIGURE8a)<-c("rf_WO","WTP")
FIGURE8a <-as.data.frame(FIGURE8a)

#Expected revenue

mydata = read.csv("combined_main_data.csv")
mydata$response_buy2 <- ifelse(mydata$response_buy==1,'yes','nope')
mydata$response_buy2 <- as.factor(mydata$response_buy2)
mydata$item_id.f <- factor(mydata$item_id)
mydata$subj_idx.f <- factor(mydata$subj_idx)
mydata$wtp2 <- mydata$wtp^2
mydata$wtp3 <- mydata$wtp^3
mydata$surplus <- mydata$wtp - mydata$price
options(scipen = 999)
options(digits=5)
library(caret)
library(glmnet)
library(randomForest)
library(pROC)
library(dismo)
library(gbm)

train.data <-mydata
test.data <- mydata
test_j.data <-train.data

train_manu <- aggregate(train.data$choice_replace1, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_1 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace2, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_2 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace3, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_3 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace4, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_4 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace5, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_5 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace6, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_6 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace7, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_7 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace8, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_8 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace9, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_9 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace10, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_10 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace11, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_11<-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace12, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_12 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace13, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_13 <-train.data$x
train.data$x<-NULL
train_manu <- aggregate(train.data$choice_replace14, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_14 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace15, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_15 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace16, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_16 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace17, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_17 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace18, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_18 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace19, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_19 <-train.data$x
train.data$x<-NULL  
train_manu <- aggregate(train.data$choice_replace20, by=list(subj_idx=train.data$subj_idx), FUN=sum)
train.data <- merge(train.data, train_manu, all=TRUE)
train.data$choice_re_20 <-train.data$x
train.data$x<-NULL  
train.data$sums <- train.data$choice_re_1+train.data$choice_re_2+train.data$choice_re_3+train.data$choice_re_4+train.data$choice_re_5+train.data$choice_re_6+train.data$choice_re_7+train.data$choice_re_8+train.data$choice_re_9+train.data$choice_re_10+train.data$choice_re_11+train.data$choice_re_12+train.data$choice_re_13+train.data$choice_re_14+train.data$choice_re_15+train.data$choice_re_16+train.data$choice_re_17+train.data$choice_re_18+train.data$choice_re_19+train.data$choice_re_20


#Calculate and generate the fraction variables 

train.data$chosen_number1 <- train.data$choice_re_1/train.data$sums
train.data$chosen_number2 <- train.data$choice_re_2/train.data$sums 
train.data$chosen_number3 <- train.data$choice_re_3/train.data$sums  
train.data$chosen_number4 <- train.data$choice_re_4/train.data$sums 
train.data$chosen_number5 <- train.data$choice_re_5/train.data$sums   
train.data$chosen_number6 <- train.data$choice_re_6/train.data$sums
train.data$chosen_number7 <- train.data$choice_re_7/train.data$sums 
train.data$chosen_number8 <- train.data$choice_re_8/train.data$sums  
train.data$chosen_number9 <- train.data$choice_re_9/train.data$sums 
train.data$chosen_number10 <- train.data$choice_re_10/train.data$sums   
train.data$chosen_number11 <- train.data$choice_re_11/train.data$sums
train.data$chosen_number12 <- train.data$choice_re_12/train.data$sums 
train.data$chosen_number13 <- train.data$choice_re_13/train.data$sums  
train.data$chosen_number14 <- train.data$choice_re_14/train.data$sums 
train.data$chosen_number15 <- train.data$choice_re_15/train.data$sums   
train.data$chosen_number16 <- train.data$choice_re_16/train.data$sums
train.data$chosen_number17 <- train.data$choice_re_17/train.data$sums 
train.data$chosen_number18 <- train.data$choice_re_18/train.data$sums  
train.data$chosen_number19 <- train.data$choice_re_19/train.data$sums 
train.data$chosen_number20 <- train.data$choice_re_20/train.data$sums  
train.data$priceXcount1 <- train.data$chosen_number1*train.data$price
train.data$priceXcount2 <- train.data$chosen_number2*train.data$price 
train.data$priceXcount3 <- train.data$chosen_number3*train.data$price   
train.data$priceXcount4 <- train.data$chosen_number4*train.data$price   
train.data$priceXcount5 <- train.data$chosen_number5*train.data$price 
train.data$priceXcount6 <- train.data$chosen_number6*train.data$price  
train.data$priceXcount7 <- train.data$chosen_number7*train.data$price   
train.data$priceXcount8 <- train.data$chosen_number8*train.data$price   
train.data$priceXcount9 <- train.data$chosen_number9*train.data$price   
train.data$priceXcount10 <- train.data$chosen_number10*train.data$price   
train.data$priceXcount11 <- train.data$chosen_number11*train.data$price
train.data$priceXcount12 <- train.data$chosen_number12*train.data$price 
train.data$priceXcount13 <- train.data$chosen_number13*train.data$price   
train.data$priceXcount14 <- train.data$chosen_number14*train.data$price   
train.data$priceXcount15 <- train.data$chosen_number15*train.data$price 
train.data$priceXcount16 <- train.data$chosen_number16*train.data$price  
train.data$priceXcount17 <- train.data$chosen_number17*train.data$price   
train.data$priceXcount18 <- train.data$chosen_number18*train.data$price   
train.data$priceXcount19 <- train.data$chosen_number19*train.data$price   
train.data$priceXcount20 <- train.data$chosen_number10*train.data$price   

chosen_variables <- paste("chosen_number", 1:20, sep="")

for (p in 1:nrow(train.data)) {
  train.data$chosen_number[p]<-train.data[chosen_variables[train.data$item_id][p]][p,]
}

chosen_set <- train.data[chosen_variables]
train.data$stdCount <-apply(chosen_set,1,sd)
train.data$stdCount_2 <- train.data$stdCount^2
train.data$stdCount_3 <- train.data$stdCount^3 

#Generate the rank variable from the fraction variables 

chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
train.data$rank1 <- chosen_set$chosen_number1.1
train.data$rank2 <- chosen_set$chosen_number2.1 
train.data$rank3 <- chosen_set$chosen_number3.1
train.data$rank4 <- chosen_set$chosen_number4.1  
train.data$rank5 <- chosen_set$chosen_number5.1
train.data$rank6 <- chosen_set$chosen_number6.1 
train.data$rank7 <- chosen_set$chosen_number7.1
train.data$rank8 <- chosen_set$chosen_number8.1  
train.data$rank9 <- chosen_set$chosen_number9.1
train.data$rank10 <- chosen_set$chosen_number10.1 
train.data$rank11 <- chosen_set$chosen_number11.1
train.data$rank12 <- chosen_set$chosen_number12.1 
train.data$rank13 <- chosen_set$chosen_number13.1
train.data$rank14 <- chosen_set$chosen_number14.1  
train.data$rank15 <- chosen_set$chosen_number15.1
train.data$rank16 <- chosen_set$chosen_number16.1 
train.data$rank17 <- chosen_set$chosen_number17.1
train.data$rank18 <- chosen_set$chosen_number18.1  
train.data$rank19 <- chosen_set$chosen_number19.1
train.data$rank20 <- chosen_set$chosen_number20.1 

rank_variables <- paste("rank", 1:20, sep="")
for (q in 1:nrow(train.data)) {
  train.data$rank[q]<-train.data[rank_variables[train.data$item_id][q]][q,]
}


##Repeat the same procedure for the test set (The fraction & ranks are caculated based on both the training & the test set for the test.) 

test_manu <- aggregate(test_j.data$choice_replace1, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_1 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace2, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_2 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace3, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_3 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace4, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_4 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace5, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_5 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace6, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_6 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace7, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_7 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace8, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_8 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace9, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_9 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace10, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_10 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace11, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_11 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace12, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_12 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace13, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_13 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace14, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_14 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace15, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_15 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace16, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_16 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace17, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_17 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace18, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_18 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace19, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_19 <-test.data$x
test.data$x<-NULL
test_manu <- aggregate(test_j.data$choice_replace20, by=list(subj_idx=test_j.data$subj_idx), FUN=sum)
test.data <- merge(x=test.data, y=test_manu, all.x=TRUE)
test.data$choice_re_20 <-test.data$x
test.data$x<-NULL
test.data$sums <- test.data$choice_re_1+test.data$choice_re_2+test.data$choice_re_3+test.data$choice_re_4+test.data$choice_re_5+test.data$choice_re_6+test.data$choice_re_7+test.data$choice_re_8+test.data$choice_re_9+test.data$choice_re_10+test.data$choice_re_11+test.data$choice_re_12+test.data$choice_re_13+test.data$choice_re_14+test.data$choice_re_15+test.data$choice_re_16+test.data$choice_re_17+test.data$choice_re_18+test.data$choice_re_19+test.data$choice_re_20
test.data$chosen_number1 <- test.data$choice_re_1/test.data$sums  
test.data$chosen_number2 <- test.data$choice_re_2/test.data$sums     
test.data$chosen_number3 <- test.data$choice_re_3/test.data$sums   
test.data$chosen_number4 <- test.data$choice_re_4/test.data$sums  
test.data$chosen_number5 <- test.data$choice_re_5/test.data$sums   
test.data$chosen_number6 <- test.data$choice_re_6/test.data$sums  
test.data$chosen_number7 <- test.data$choice_re_7/test.data$sums   
test.data$chosen_number8 <- test.data$choice_re_8/test.data$sums  
test.data$chosen_number9 <- test.data$choice_re_9/test.data$sums  
test.data$chosen_number10 <- test.data$choice_re_10/test.data$sums  
test.data$chosen_number11 <- test.data$choice_re_11/test.data$sums  
test.data$chosen_number12 <- test.data$choice_re_12/test.data$sums     
test.data$chosen_number13 <- test.data$choice_re_13/test.data$sums   
test.data$chosen_number14 <- test.data$choice_re_14/test.data$sums  
test.data$chosen_number15 <- test.data$choice_re_15/test.data$sums   
test.data$chosen_number16 <- test.data$choice_re_16/test.data$sums  
test.data$chosen_number17 <- test.data$choice_re_17/test.data$sums   
test.data$chosen_number18 <- test.data$choice_re_18/test.data$sums  
test.data$chosen_number19 <- test.data$choice_re_19/test.data$sums  
test.data$chosen_number20 <- test.data$choice_re_20/test.data$sums   

test.data$priceXcount1 <- test.data$chosen_number1*test.data$price
test.data$priceXcount2 <- test.data$chosen_number2*test.data$price
test.data$priceXcount3 <- test.data$chosen_number3*test.data$price
test.data$priceXcount4 <- test.data$chosen_number4*test.data$price
test.data$priceXcount5 <- test.data$chosen_number5*test.data$price
test.data$priceXcount6 <- test.data$chosen_number6*test.data$price
test.data$priceXcount7 <- test.data$chosen_number7*test.data$price
test.data$priceXcount8 <- test.data$chosen_number8*test.data$price
test.data$priceXcount9 <- test.data$chosen_number9*test.data$price
test.data$priceXcount10 <- test.data$chosen_number10*test.data$price 
test.data$priceXcount11 <- test.data$chosen_number11*test.data$price
test.data$priceXcount12 <- test.data$chosen_number12*test.data$price
test.data$priceXcount13 <- test.data$chosen_number13*test.data$price
test.data$priceXcount14 <- test.data$chosen_number14*test.data$price
test.data$priceXcount15 <- test.data$chosen_number15*test.data$price
test.data$priceXcount16 <- test.data$chosen_number16*test.data$price
test.data$priceXcount17 <- test.data$chosen_number17*test.data$price
test.data$priceXcount18 <- test.data$chosen_number18*test.data$price
test.data$priceXcount19 <- test.data$chosen_number19*test.data$price
test.data$priceXcount20 <- test.data$chosen_number20*test.data$price 

chosen_variables <- paste("chosen_number", 1:20, sep="")

for (s in 1:nrow(test.data)) {
  test.data$chosen_number[s]<-test.data[chosen_variables[test.data$item_id][s]][s,]
}

chosen_set <- test.data[chosen_variables]
test.data$stdCount <-apply(chosen_set,1,sd)
test.data$stdCount_2 <- test.data$stdCount^2
test.data$stdCount_3 <- test.data$stdCount^3 

chosen_set<-data.frame(chosen_set, t(apply(-chosen_set, 1, rank, ties.method='min')))
test.data$rank1 <- chosen_set$chosen_number1.1
test.data$rank2 <- chosen_set$chosen_number2.1
test.data$rank3 <- chosen_set$chosen_number3.1
test.data$rank4 <- chosen_set$chosen_number4.1  
test.data$rank5 <- chosen_set$chosen_number5.1
test.data$rank6 <- chosen_set$chosen_number6.1
test.data$rank7 <- chosen_set$chosen_number7.1
test.data$rank8 <- chosen_set$chosen_number8.1    
test.data$rank9 <- chosen_set$chosen_number9.1
test.data$rank10 <- chosen_set$chosen_number10.1    
test.data$rank11 <- chosen_set$chosen_number11.1
test.data$rank12 <- chosen_set$chosen_number12.1
test.data$rank13 <- chosen_set$chosen_number13.1
test.data$rank14 <- chosen_set$chosen_number14.1  
test.data$rank15 <- chosen_set$chosen_number15.1
test.data$rank16 <- chosen_set$chosen_number16.1
test.data$rank17 <- chosen_set$chosen_number17.1
test.data$rank18 <- chosen_set$chosen_number18.1    
test.data$rank19 <- chosen_set$chosen_number19.1
test.data$rank20 <- chosen_set$chosen_number20.1    

rank_variables <- paste("rank", 1:20, sep="")
for (u in 1:nrow(test.data)) {
  test.data$rank[u]<-test.data[rank_variables[test.data$item_id][u]][u,]
}


# Estimate Boosted(WOB) as a base model 
objControl_2 <- trainControl(method='cv', number=5, returnResamp='none', summaryFunction = twoClassSummary, classProbs = TRUE)
objModel <- train(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, method='gbm', trControl=objControl_2, metric = "ROC",preProc = c("center", "scale"))


#expected revenue from BDM 
library(dplyr)
newdata = read.csv("reduced_data.csv")
newdata$item_id.f <- factor(newdata$item_id)
newdata$subj_idx.f <- factor(newdata$subj_idx)

profit_BDM <- matrix(0,1100,1)

newdata$price <- FIGURE8a$WTP
newdata$price2 <- newdata$price^2
newdata$price3 <- newdata$price^3
newdata$price4 <- newdata$price^4
newdata$priceXrt1 <-newdata$price * newdata$rt1
newdata$priceXrt2 <-newdata$price * newdata$rt2
newdata$priceXrt3 <-newdata$price * newdata$rt3
newdata$priceXrt4 <-newdata$price * newdata$rt4
newdata$priceXrt5 <-newdata$price * newdata$rt5
newdata$priceXrt6 <-newdata$price * newdata$rt6
newdata$priceXrt7 <-newdata$price * newdata$rt7
newdata$priceXrt8 <-newdata$price * newdata$rt8
newdata$priceXrt9 <-newdata$price * newdata$rt9
newdata$priceXrt10 <-newdata$price * newdata$rt10
newdata$priceXrt11 <-newdata$price * newdata$rt11
newdata$priceXrt12 <-newdata$price * newdata$rt12
newdata$priceXrt13 <-newdata$price * newdata$rt13
newdata$priceXrt14 <-newdata$price * newdata$rt14
newdata$priceXrt15 <-newdata$price * newdata$rt15
newdata$priceXrt16 <-newdata$price * newdata$rt16
newdata$priceXrt17 <-newdata$price * newdata$rt17
newdata$priceXrt18 <-newdata$price * newdata$rt18
newdata$priceXrt19 <-newdata$price * newdata$rt19
newdata$priceXrt20 <-newdata$price * newdata$rt20

newdata$priceXcount1 <-newdata$price * newdata$chosen_number1
newdata$priceXcount2 <-newdata$price * newdata$chosen_number2
newdata$priceXcount3 <-newdata$price * newdata$chosen_number3
newdata$priceXcount4 <-newdata$price * newdata$chosen_number4
newdata$priceXcount5 <-newdata$price * newdata$chosen_number5
newdata$priceXcount6 <-newdata$price * newdata$chosen_number6
newdata$priceXcount7 <-newdata$price * newdata$chosen_number7
newdata$priceXcount8 <-newdata$price * newdata$chosen_number8
newdata$priceXcount9 <-newdata$price * newdata$chosen_number9
newdata$priceXcount10 <-newdata$price * newdata$chosen_number10
newdata$priceXcount11 <-newdata$price * newdata$chosen_number11
newdata$priceXcount12 <-newdata$price * newdata$chosen_number12
newdata$priceXcount13 <-newdata$price * newdata$chosen_number13
newdata$priceXcount14 <-newdata$price * newdata$chosen_number14
newdata$priceXcount15 <-newdata$price * newdata$chosen_number15
newdata$priceXcount16 <-newdata$price * newdata$chosen_number16
newdata$priceXcount17 <-newdata$price * newdata$chosen_number17
newdata$priceXcount18 <-newdata$price * newdata$chosen_number18
newdata$priceXcount19 <-newdata$price * newdata$chosen_number19
newdata$priceXcount20 <-newdata$price * newdata$chosen_number20
a <- newdata$price

predictions <- predict(object=objModel, newdata, type='prob')
profit_BDM[,1] = a*predictions[,2]


# Expected revenue from rf(WO)

library(dplyr)
newdata = read.csv("reduced_data.csv")
newdata$item_id.f <- factor(newdata$item_id)
newdata$subj_idx.f <- factor(newdata$subj_idx)

profit_RF <- matrix(0,1100,1)

newdata$price <- FIGURE8a$rf_WO

newdata$price2 <- newdata$price^2
newdata$price3 <- newdata$price^3
newdata$price4 <- newdata$price^4
newdata$priceXrt1 <-newdata$price * newdata$rt1
newdata$priceXrt2 <-newdata$price * newdata$rt2
newdata$priceXrt3 <-newdata$price * newdata$rt3
newdata$priceXrt4 <-newdata$price * newdata$rt4
newdata$priceXrt5 <-newdata$price * newdata$rt5
newdata$priceXrt6 <-newdata$price * newdata$rt6
newdata$priceXrt7 <-newdata$price * newdata$rt7
newdata$priceXrt8 <-newdata$price * newdata$rt8
newdata$priceXrt9 <-newdata$price * newdata$rt9
newdata$priceXrt10 <-newdata$price * newdata$rt10
newdata$priceXrt11 <-newdata$price * newdata$rt11
newdata$priceXrt12 <-newdata$price * newdata$rt12
newdata$priceXrt13 <-newdata$price * newdata$rt13
newdata$priceXrt14 <-newdata$price * newdata$rt14
newdata$priceXrt15 <-newdata$price * newdata$rt15
newdata$priceXrt16 <-newdata$price * newdata$rt16
newdata$priceXrt17 <-newdata$price * newdata$rt17
newdata$priceXrt18 <-newdata$price * newdata$rt18
newdata$priceXrt19 <-newdata$price * newdata$rt19
newdata$priceXrt20 <-newdata$price * newdata$rt20

newdata$priceXcount1 <-newdata$price * newdata$chosen_number1
newdata$priceXcount2 <-newdata$price * newdata$chosen_number2
newdata$priceXcount3 <-newdata$price * newdata$chosen_number3
newdata$priceXcount4 <-newdata$price * newdata$chosen_number4
newdata$priceXcount5 <-newdata$price * newdata$chosen_number5
newdata$priceXcount6 <-newdata$price * newdata$chosen_number6
newdata$priceXcount7 <-newdata$price * newdata$chosen_number7
newdata$priceXcount8 <-newdata$price * newdata$chosen_number8
newdata$priceXcount9 <-newdata$price * newdata$chosen_number9
newdata$priceXcount10 <-newdata$price * newdata$chosen_number10
newdata$priceXcount11 <-newdata$price * newdata$chosen_number11
newdata$priceXcount12 <-newdata$price * newdata$chosen_number12
newdata$priceXcount13 <-newdata$price * newdata$chosen_number13
newdata$priceXcount14 <-newdata$price * newdata$chosen_number14
newdata$priceXcount15 <-newdata$price * newdata$chosen_number15
newdata$priceXcount16 <-newdata$price * newdata$chosen_number16
newdata$priceXcount17 <-newdata$price * newdata$chosen_number17
newdata$priceXcount18 <-newdata$price * newdata$chosen_number18
newdata$priceXcount19 <-newdata$price * newdata$chosen_number19
newdata$priceXcount20 <-newdata$price * newdata$chosen_number20
a <- newdata$price

predictions <- predict(object=objModel, newdata, type='prob')
profit_RF[,1] = a*predictions[,2]

write.csv(profit_RF,"profit_RF_foot_17.csv")
write.csv(profit_BDM,"profit_BDM_foot_17.csv")

mean(profit_BDM)
mean(profit_RF)
(mean(profit_RF)-mean(profit_BDM))/mean(profit_BDM)
difference<- profit_RF - profit_BDM

sum(difference > 0, na.rm=TRUE)/1100
