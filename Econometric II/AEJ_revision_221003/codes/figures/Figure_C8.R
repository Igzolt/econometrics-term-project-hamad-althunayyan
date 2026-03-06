
#Data loading 
mydata = read.csv("combined_main_data.csv")
mydata$response_buy2 <- ifelse(mydata$response_buy==1,'yes','nope')
mydata$response_buy2 <- as.factor(mydata$response_buy2)
mydata$item_id.f <- factor(mydata$item_id)
mydata$wtp2 <- mydata$wtp^2
mydata$wtp3 <- mydata$wtp^3
mydata$surplus <- mydata$wtp - mydata$price
mydata$surplus2 <- mydata$surplus^2
mydata$surplus3 <- mydata$surplus^3
options(scipen = 999)
options(digits=5)

library(caret)
library(glmnet)
library(randomForest)
library(pROC)
library(dismo)
library(gbm)
library(InformationValue)

q_yes_val_buy = mean(mydata$response_buy)

mydata_1<- subset(mydata, yes_percent <= 0.4125)
mydata_2<- subset(mydata, (yes_percent > 0.4125)&(yes_percent <= 0.5376))
mydata_3<- subset(mydata, (yes_percent > 0.5376)&(yes_percent <= 0.6100))
mydata_4<- subset(mydata, (yes_percent > 0.6100)&(yes_percent <= 0.6900))
mydata_5<- subset(mydata,yes_percent > 0.6900)


mse_rf_WOB_2<- matrix(0,1000,24)
mse_rf_WO_2<- matrix(0,1000,24)
ACC_BDM_test <-matrix(0,1000,24)
Summary_Fig_C8 <-matrix(0,1000,4)

#train/test sample 

for (i in 1:1000) {
  set.seed(i)
  #stratified sampling
  
  test_1.data=subset(mydata_1, subj_idx %in% with(mydata_1, sample(unique(subj_idx), 1)))
  library(dplyr)
  train_1.data=anti_join(mydata_1, test_1.data)
  
  test_2.data=subset(mydata_2, subj_idx %in% with(mydata_2, sample(unique(subj_idx), 1)))
  train_2.data=anti_join(mydata_2, test_2.data)
  
  test_3.data=subset(mydata_3, subj_idx %in% with(mydata_3, sample(unique(subj_idx), 1)))
  train_3.data=anti_join(mydata_3, test_3.data)
  
  test_4.data=subset(mydata_4, subj_idx %in% with(mydata_4, sample(unique(subj_idx), 1)))
  train_4.data=anti_join(mydata_4, test_4.data)
  
  test_5.data=subset(mydata_5, subj_idx %in% with(mydata_5, sample(unique(subj_idx), 1)))
  train_5.data=anti_join(mydata_5, test_5.data)
  
  train_6.data <- rbind(train_1.data, train_2.data)
  test_6.data <- rbind(test_1.data, test_2.data)
  
  train_7.data <- rbind(train_6.data, train_3.data)
  test_7.data <- rbind(test_6.data, test_3.data)
  
  train_8.data <- rbind(train_7.data, train_4.data)
  test_8.data <- rbind(test_7.data, test_4.data)
  
  train_9.data <- rbind(train_8.data, train_5.data)
  test.data <- rbind(test_8.data, test_5.data)
  
  # n=50
  train.data<-subset(train_9.data, subj_idx %in% with(train_9.data, sample(unique(subj_idx), 50)))
  test_j.data <-rbind(train.data, test.data)
  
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
  
  
  
  
  #BDM_test
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  roc_obj <- pROC::roc(y,pred)   
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  ACC_BDM_test[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #rf(WOB)
  
  rfx7 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  
  mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_rf_WOB_2[i,24] = mean((predictions[,2]-y_test)^2)
  
  
  #rf(WO)	
  
  rfx3 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_rf_WO_2[i,24] = mean((predictions[,2]-y_test)^2)
  
}

Summary_Fig_C8[,1]<-mse_rf_WOB_2[,24]
Summary_Fig_C8[,2]<-mse_rf_WO_2[,24]
Summary_Fig_C8[,3]<-ACC_BDM_test[,24]
Summary_Fig_C8[,4]<-mse_rf_WO_2[,24] - mse_rf_WOB_2[,24]
colnames(Summary_Fig_C8)<-c("MSE: rf(WOB)","MSE: rf(WO)","BDM Accuracy: Test", "MSE: rf(WO)-rf(WOB)")

write.csv(Summary_Fig_C8,"Summary_Fig_C8.csv")



#Figure C8a

Summary_Fig_C8<-read.csv("Summary_Fig_C8.csv")
Summary_Fig_C8<-Summary_Fig_C8[,c(-1)]

FIGUREC8a <-Summary_Fig_C8[,c(1,2)]

colnames(FIGUREC8a)<-c("MSE_rf_WOB","MSE_rf_WO")
FIGUREC8a <-as.data.frame(FIGUREC8a)

pdf(file = "/Users/JAE JOON LEE/Documents/C8a.pdf",  
    width = 6, # The width of the plot in inches
    height = 6) # The height of the plot in inches

attach(FIGUREC8a)
all = c(MSE_rf_WOB,MSE_rf_WO)
range = c(0.09, 0.20)
plot(MSE_rf_WO, MSE_rf_WOB, main="", xlab="MSE: rf(WO)", ylab="MSE: rf(WOB)", xlim=range, ylim=range,col="white", bg="azure4",pch=21)
#xaxs ="i", yaxs = "i" ->origin = 0 
abline(0, 1, untf = TRUE, lty=2)


dev.off()


#Figure C8b

Summary_Fig_C8<-read.csv("Summary_Fig_C8.csv")
Summary_Fig_C8<-Summary_Fig_C8[,c(-1)]

FIGUREC8b <-Summary_Fig_C8[,c(3,4)]

colnames(FIGUREC8b)<-c("BDM_Accuracy_Test","MSE_WO_minus_WOB")
FIGUREC8b <-as.data.frame(FIGUREC8b)

pdf(file = "/Users/JAE JOON LEE/Documents/C8b.pdf",  
    width = 6, # The width of the plot in inches
    height = 6) # The height of the plot in inches

attach(FIGUREC8b)
all = c(MSE_WO_minus_WOB,BDM_Accuracy_Test)
plot(BDM_Accuracy_Test, MSE_WO_minus_WOB, main="", xlab="BDM Accuracy: Test", ylab="MSE: rf(WO) - rf(WOB)", xlim=c(0.70,0.90), ylim=c(-0.02,0.06),col="white", bg="azure4",pch=21)
#xaxs ="i", yaxs = "i" ->origin = 0 
abline(h=0, untf = TRUE, lty=2)


dev.off()

