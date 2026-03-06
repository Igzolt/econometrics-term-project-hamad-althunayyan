### Estimate rf(WOB) demand

## This code uses a data file generated from Figure 8 ("reduced_data.csv"). Please run this code after running "Figure_8" code. 

#If you have not installed any packages given below, please install first:
#install.packages("caret")
#install.packages("glmnet")
#install.packages("randomForest")
#install.packages("pROC")
#install.packages("dismo")
#install.packages("gbm")
#install.packages("dplyr")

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


##Repeat the same procedure for the test set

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


# Estimate rf(WOB)

rfx7 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))

mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)


#estimate the rf(WOB) demand using the reduced data from Figure 8 

library(dplyr)
newdata = read.csv("reduced_data.csv")
newdata$item_id.f <- factor(newdata$item_id)
newdata$subj_idx.f <- factor(newdata$subj_idx)
newdata<-newdata[,c(-1)]

rf_WOB_demand <- matrix(0,1100,26)

for (i in 3:26) {
  a=(i-3)*0.25
  newdata$price <- a
  newdata$price2 <- newdata$price^2
  newdata$price3 <- newdata$price^3
  newdata$price4 <- newdata$price^4
  
  predictions <- predict(object=rf, newdata, type='prob')
  
  rf_WOB_demand[,i] = predictions[,2]
}

rf_WOB_demand[,1] <-newdata$subj_idx
rf_WOB_demand[,2] <-newdata$item_id


mydata_RF<-rf_WOB_demand
mydata_RF<-as.matrix(mydata_RF)
mydata_RF<-mydata_RF[,-c(1)]
colnames(mydata_RF)<-c("item_id","0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
mydata_RF<-as.data.frame(mydata_RF)

library(dplyr)

RF_summary <-mydata_RF %>%
  group_by(item_id) %>%
  summarise(across(everything(), list(mean)))


#Create BDM demand data 

##If you have not installed dplyr, please install first:
#install.packages("dplyr")

mydata = read.csv("combined_main_data.csv")
mydata_BDM=mydata[,c("subj_idx","item_id","wtp")]
mydata_BDM <-mydata_BDM[!duplicated(mydata_BDM), ]

mydata_BDM<-as.matrix(mydata_BDM)
BDM_demand_at_price <- matrix(0,1100,24)
colnames(BDM_demand_at_price)<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
mydata_BDM<-cbind(mydata_BDM,BDM_demand_at_price)

for (i in 1:24) {
  k=i+3
  j=(i-1)*0.25
  mydata_BDM[,k][mydata_BDM[,3]>j]<-1
  mydata_BDM[,k][mydata_BDM[,3]<j]<-0
  mydata_BDM[,k][mydata_BDM[,3]==j]<-0.62164297
}

mydata_BDM<-as.data.frame(mydata_BDM)
mydata_BDM<-subset(mydata_BDM, select=-c(subj_idx,wtp))

library(dplyr)

BDM_summary <-mydata_BDM %>%
  group_by(item_id) %>%
  summarise(across(everything(), list(mean)))


BDM_summary<-as.matrix(BDM_summary)
RF_summary<-as.matrix(RF_summary)


#Create demand data for each item 

item1<-matrix(0,24,2)
item1[,1]=BDM_summary[1,c(2:25)]
item1[,2]=RF_summary[1,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item1<-cbind(price_list,item1)
colnames(item1)<-c("price","BDM","rf(WOB)")


item2<-matrix(0,24,2)
item2[,1]=BDM_summary[2,c(2:25)]
item2[,2]=RF_summary[2,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item2<-cbind(price_list,item2)
colnames(item2)<-c("price","BDM","rf(WOB)")


item3<-matrix(0,24,2)
item3[,1]=BDM_summary[3,c(2:25)]
item3[,2]=RF_summary[3,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item3<-cbind(price_list,item3)
colnames(item3)<-c("price","BDM","rf(WOB)")


item4<-matrix(0,24,2)
item4[,1]=BDM_summary[4,c(2:25)]
item4[,2]=RF_summary[4,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item4<-cbind(price_list,item4)
colnames(item4)<-c("price","BDM","rf(WOB)")

item5<-matrix(0,24,2)
item5[,1]=BDM_summary[5,c(2:25)]
item5[,2]=RF_summary[5,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item5<-cbind(price_list,item5)
colnames(item5)<-c("price","BDM","rf(WOB)")

item6<-matrix(0,24,2)
item6[,1]=BDM_summary[6,c(2:25)]
item6[,2]=RF_summary[6,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item6<-cbind(price_list,item6)
colnames(item6)<-c("price","BDM","rf(WOB)")

item7<-matrix(0,24,2)
item7[,1]=BDM_summary[7,c(2:25)]
item7[,2]=RF_summary[7,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item7<-cbind(price_list,item7)
colnames(item7)<-c("price","BDM","rf(WOB)")

item8<-matrix(0,24,2)
item8[,1]=BDM_summary[8,c(2:25)]
item8[,2]=RF_summary[8,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item8<-cbind(price_list,item8)
colnames(item8)<-c("price","BDM","rf(WOB)")

item9<-matrix(0,24,2)
item9[,1]=BDM_summary[9,c(2:25)]
item9[,2]=RF_summary[9,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item9<-cbind(price_list,item9)
colnames(item9)<-c("price","BDM","rf(WOB)")

item10<-matrix(0,24,2)
item10[,1]=BDM_summary[10,c(2:25)]
item10[,2]=RF_summary[10,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item10<-cbind(price_list,item10)
colnames(item10)<-c("price","BDM","rf(WOB)")

item11<-matrix(0,24,2)
item11[,1]=BDM_summary[11,c(2:25)]
item11[,2]=RF_summary[11,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item11<-cbind(price_list,item11)
colnames(item11)<-c("price","BDM","rf(WOB)")

item12<-matrix(0,24,2)
item12[,1]=BDM_summary[12,c(2:25)]
item12[,2]=RF_summary[12,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item12<-cbind(price_list,item12)
colnames(item12)<-c("price","BDM","rf(WOB)")

item13<-matrix(0,24,2)
item13[,1]=BDM_summary[13,c(2:25)]
item13[,2]=RF_summary[13,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item13<-cbind(price_list,item13)
colnames(item13)<-c("price","BDM","rf(WOB)")

item14<-matrix(0,24,2)
item14[,1]=BDM_summary[14,c(2:25)]
item14[,2]=RF_summary[14,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item14<-cbind(price_list,item14)
colnames(item14)<-c("price","BDM","rf(WOB)")

item15<-matrix(0,24,2)
item15[,1]=BDM_summary[15,c(2:25)]
item15[,2]=RF_summary[15,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item15<-cbind(price_list,item15)
colnames(item15)<-c("price","BDM","rf(WOB)")

item16<-matrix(0,24,2)
item16[,1]=BDM_summary[16,c(2:25)]
item16[,2]=RF_summary[16,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item16<-cbind(price_list,item16)
colnames(item16)<-c("price","BDM","rf(WOB)")

item17<-matrix(0,24,2)
item17[,1]=BDM_summary[17,c(2:25)]
item17[,2]=RF_summary[17,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item17<-cbind(price_list,item17)
colnames(item17)<-c("price","BDM","rf(WOB)")

item18<-matrix(0,24,2)
item18[,1]=BDM_summary[18,c(2:25)]
item18[,2]=RF_summary[18,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item18<-cbind(price_list,item18)
colnames(item18)<-c("price","BDM","rf(WOB)")

item19<-matrix(0,24,2)
item19[,1]=BDM_summary[19,c(2:25)]
item19[,2]=RF_summary[19,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item19<-cbind(price_list,item19)
colnames(item19)<-c("price","BDM","rf(WOB)")

item20<-matrix(0,24,2)
item20[,1]=BDM_summary[20,c(2:25)]
item20[,2]=RF_summary[20,c(2:25)]
price_list<-c("0","0.25","0_5","0.75","1","1.25","1.5","1.75","2","2.25","2.5","2.75","3","3.25","3.5","3.75","4","4.25","4.5","4.75","5","5.25","5.5","5.75")
item20<-cbind(price_list,item20)
colnames(item20)<-c("price","BDM","rf(WOB)")




###Get Figure 9s

#item1

msedata <-item1
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item1.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item2

msedata <-item2
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item2.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()


#item3

msedata <-item3
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item3.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()


#item4

msedata <-item4
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item4.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item5

msedata <-item5
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item5.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item6

msedata <-item6
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item6.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item7

msedata <-item7
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item7.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item8

msedata <-item8
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item8.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item9

msedata <-item9
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item9.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()


#item10

msedata <-item10
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item10.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()


#item11

msedata <-item11
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item11.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item12

msedata <-item12
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item12.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()


#item13

msedata <-item13
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item13.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item14

msedata <-item14
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item14.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item15

msedata <-item15
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item15.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item16

msedata <-item16
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item16.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item17

msedata <-item17
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item17.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item18

msedata <-item18
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item18.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item19

msedata <-item19
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item19.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()

#item20

msedata <-item20
msedata<-as.data.frame(msedata)
library("reshape2")
mdata<-melt(msedata, id="price")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
mdata$value<-as.numeric(mdata$value)
mdata$price<-as.numeric(mdata$price)
library(ggplot2)


color_group <- c("black","blue")

pdf(file = "/Users/JAE JOON LEE/Documents/fig9_item20.pdf",  
    width = 7, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=price, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "% of Purchase") + 
  labs(x ="Price")+
  coord_cartesian(ylim = c(0, 1))+
  coord_cartesian(xlim = c(0, 6))+
  scale_y_continuous(breaks=c(0,0.25,0.5,0.75,1))+
  scale_x_continuous(breaks=c(0,2,4,6))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")+
  coord_flip()

dev.off()







