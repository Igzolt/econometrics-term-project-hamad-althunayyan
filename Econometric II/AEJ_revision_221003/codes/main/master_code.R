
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



#Generate Matrices for each measure

mse_LASSO_C <- matrix(0,50,20)
mAe_LASSO_C <- matrix(0,50,20)
auc_LASSO_C <- matrix(0,50,20)
bi_LASSO_C <- matrix(0,50,20)
ACC_LASSO_C <-matrix(0,50,20)
FP_LASSO_C <-matrix(0,50,20)
FN_LASSO_C <-matrix(0,50,20)
PREC_LASSO_C <-matrix(0,50,20)

mse_LASSO_W <- matrix(0,50,20)
mAe_LASSO_W <- matrix(0,50,20)
auc_LASSO_W <- matrix(0,50,20)
bi_LASSO_W <- matrix(0,50,20)
ACC_LASSO_W <-matrix(0,50,20)
FP_LASSO_W <-matrix(0,50,20)
FN_LASSO_W <-matrix(0,50,20)
PREC_LASSO_W <-matrix(0,50,20)

mse_LASSO_WO <- matrix(0,50,20)
mAe_LASSO_WO <- matrix(0,50,20)
auc_LASSO_WO <- matrix(0,50,20)
bi_LASSO_WO <- matrix(0,50,20)
ACC_LASSO_WO <-matrix(0,50,20)
FP_LASSO_WO <-matrix(0,50,20)
FN_LASSO_WO <-matrix(0,50,20)
PREC_LASSO_WO <-matrix(0,50,20)

mse_LASSO_B <- matrix(0,50,20)
mAe_LASSO_B <- matrix(0,50,20)
auc_LASSO_B <- matrix(0,50,20)
bi_LASSO_B <- matrix(0,50,20)
ACC_LASSO_B <-matrix(0,50,20)
FP_LASSO_B <-matrix(0,50,20)
FN_LASSO_B <-matrix(0,50,20)
PREC_LASSO_B <-matrix(0,50,20)

mse_LASSO_BR <- matrix(0,50,20)
mAe_LASSO_BR <- matrix(0,50,20)
auc_LASSO_BR <- matrix(0,50,20)
bi_LASSO_BR <- matrix(0,50,20)
ACC_LASSO_BR <-matrix(0,50,20)
FP_LASSO_BR <-matrix(0,50,20)
FN_LASSO_BR <-matrix(0,50,20)
PREC_LASSO_BR <-matrix(0,50,20)

mse_LASSO_WB <- matrix(0,50,20)
mAe_LASSO_WB <- matrix(0,50,20)
auc_LASSO_WB <- matrix(0,50,20)
bi_LASSO_WB <- matrix(0,50,20)
ACC_LASSO_WB <-matrix(0,50,20)
FP_LASSO_WB <-matrix(0,50,20)
FN_LASSO_WB <-matrix(0,50,20)
PREC_LASSO_WB <-matrix(0,50,20)

mse_LASSO_WOB <- matrix(0,50,20)
mAe_LASSO_WOB <- matrix(0,50,20)
auc_LASSO_WOB <- matrix(0,50,20)
bi_LASSO_WOB <- matrix(0,50,20)
ACC_LASSO_WOB <-matrix(0,50,20)
FP_LASSO_WOB <-matrix(0,50,20)
FN_LASSO_WOB <-matrix(0,50,20)
PREC_LASSO_WOB <-matrix(0,50,20)

mse_LASSO_WOBR <- matrix(0,50,20)
mAe_LASSO_WOBR <- matrix(0,50,20)
auc_LASSO_WOBR <- matrix(0,50,20)
bi_LASSO_WOBR <- matrix(0,50,20)
ACC_LASSO_WOBR <-matrix(0,50,20)
FP_LASSO_WOBR <-matrix(0,50,20)
FN_LASSO_WOBR <-matrix(0,50,20)
PREC_LASSO_WOBR <-matrix(0,50,20)

mse_RF_C <- matrix(0,50,20)
mAe_RF_C <- matrix(0,50,20)
auc_RF_C <- matrix(0,50,20)
bi_RF_C <- matrix(0,50,20)
ACC_RF_C <-matrix(0,50,20)
FP_RF_C <-matrix(0,50,20)
FN_RF_C <-matrix(0,50,20)
PREC_RF_C <-matrix(0,50,20)

mse_RF_W <- matrix(0,50,20)
mAe_RF_W <- matrix(0,50,20)
auc_RF_W <- matrix(0,50,20)
bi_RF_W <- matrix(0,50,20)
ACC_RF_W <-matrix(0,50,20)
FP_RF_W <-matrix(0,50,20)
FN_RF_W <-matrix(0,50,20)
PREC_RF_W <-matrix(0,50,20)

mse_RF_WO <- matrix(0,50,20)
mAe_RF_WO <- matrix(0,50,20)
auc_RF_WO <- matrix(0,50,20)
bi_RF_WO <- matrix(0,50,20)
ACC_RF_WO <-matrix(0,50,20)
FP_RF_WO <-matrix(0,50,20)
FN_RF_WO <-matrix(0,50,20)
PREC_RF_WO <-matrix(0,50,20)

mse_RF_B <- matrix(0,50,20)
mAe_RF_B <- matrix(0,50,20)
auc_RF_B <- matrix(0,50,20)
bi_RF_B <- matrix(0,50,20)
ACC_RF_B <-matrix(0,50,20)
FP_RF_B <-matrix(0,50,20)
FN_RF_B <-matrix(0,50,20)
PREC_RF_B <-matrix(0,50,20)

mse_RF_BR <- matrix(0,50,20)
mAe_RF_BR <- matrix(0,50,20)
auc_RF_BR <- matrix(0,50,20)
bi_RF_BR <- matrix(0,50,20)
ACC_RF_BR <-matrix(0,50,20)
FP_RF_BR <-matrix(0,50,20)
FN_RF_BR <-matrix(0,50,20)
PREC_RF_BR <-matrix(0,50,20)

mse_RF_WB <- matrix(0,50,20)
mAe_RF_WB <- matrix(0,50,20)
auc_RF_WB <- matrix(0,50,20)
bi_RF_WB <- matrix(0,50,20)
ACC_RF_WB <-matrix(0,50,20)
FP_RF_WB <-matrix(0,50,20)
FN_RF_WB <-matrix(0,50,20)
PREC_RF_WB <-matrix(0,50,20)

mse_RF_WOB <- matrix(0,50,20)
mAe_RF_WOB <- matrix(0,50,20)
auc_RF_WOB <- matrix(0,50,20)
bi_RF_WOB <- matrix(0,50,20)
ACC_RF_WOB <-matrix(0,50,20)
FP_RF_WOB <-matrix(0,50,20)
FN_RF_WOB <-matrix(0,50,20)
PREC_RF_WOB <-matrix(0,50,20)

mse_RF_WOBR <- matrix(0,50,20)
mAe_RF_WOBR <- matrix(0,50,20)
auc_RF_WOBR <- matrix(0,50,20)
bi_RF_WOBR <- matrix(0,50,20)
ACC_RF_WOBR <-matrix(0,50,20)
FP_RF_WOBR <-matrix(0,50,20)
FN_RF_WOBR <-matrix(0,50,20)
PREC_RF_WOBR <-matrix(0,50,20)

mse_logit_C <- matrix(0,50,20)
mAe_logit_C <- matrix(0,50,20)
auc_logit_C <- matrix(0,50,20)
bi_logit_C <- matrix(0,50,20)
ACC_logit_C <-matrix(0,50,20)
FP_logit_C <-matrix(0,50,20)
FN_logit_C <-matrix(0,50,20)
PREC_logit_C <-matrix(0,50,20)

mse_logit_W <- matrix(0,50,20)
mAe_logit_W <- matrix(0,50,20)
auc_logit_W <- matrix(0,50,20)
bi_logit_W <- matrix(0,50,20)
ACC_logit_W <-matrix(0,50,20)
FP_logit_W <-matrix(0,50,20)
FN_logit_W <-matrix(0,50,20)
PREC_logit_W <-matrix(0,50,20)

mse_logit_WO <- matrix(0,50,20)
mAe_logit_WO <- matrix(0,50,20)
auc_logit_WO <- matrix(0,50,20)
bi_logit_WO <- matrix(0,50,20)
ACC_logit_WO <-matrix(0,50,20)
FP_logit_WO <-matrix(0,50,20)
FN_logit_WO <-matrix(0,50,20)
PREC_logit_WO <-matrix(0,50,20)

mse_logit_B <- matrix(0,50,20)
mAe_logit_B <- matrix(0,50,20)
auc_logit_B <- matrix(0,50,20)
bi_logit_B <- matrix(0,50,20)
ACC_logit_B <-matrix(0,50,20)
FP_logit_B <-matrix(0,50,20)
FN_logit_B <-matrix(0,50,20)
PREC_logit_B <-matrix(0,50,20)

mse_logit_BR <- matrix(0,50,20)
mAe_logit_BR <- matrix(0,50,20)
auc_logit_BR <- matrix(0,50,20)
bi_logit_BR <- matrix(0,50,20)
ACC_logit_BR <-matrix(0,50,20)
FP_logit_BR <-matrix(0,50,20)
FN_logit_BR <-matrix(0,50,20)
PREC_logit_BR <-matrix(0,50,20)

mse_logit_WB <- matrix(0,50,20)
mAe_logit_WB <- matrix(0,50,20)
auc_logit_WB <- matrix(0,50,20)
bi_logit_WB <- matrix(0,50,20)
ACC_logit_WB <-matrix(0,50,20)
FP_logit_WB <-matrix(0,50,20)
FN_logit_WB <-matrix(0,50,20)
PREC_logit_WB <-matrix(0,50,20)

mse_logit_WOB <- matrix(0,50,20)
mAe_logit_WOB <- matrix(0,50,20)
auc_logit_WOB <- matrix(0,50,20)
bi_logit_WOB <- matrix(0,50,20)
ACC_logit_WOB <-matrix(0,50,20)
FP_logit_WOB <-matrix(0,50,20)
FN_logit_WOB <-matrix(0,50,20)
PREC_logit_WOB <-matrix(0,50,20)

mse_logit_WOBR <- matrix(0,50,20)
mAe_logit_WOBR <- matrix(0,50,20)
auc_logit_WOBR <- matrix(0,50,20)
bi_logit_WOBR <- matrix(0,50,20)
ACC_logit_WOBR <-matrix(0,50,20)
FP_logit_WOBR <-matrix(0,50,20)
FN_logit_WOBR <-matrix(0,50,20)
PREC_logit_WOBR <-matrix(0,50,20)

mse_BDM <- matrix(0,50,20)
mAe_BDM <- matrix(0,50,20) 
auc_BDM <- matrix(0,50,20) 
bi_BDM <- matrix(0,50,20)
ACC_BDM <-matrix(0,50,20)
FP_BDM <-matrix(0,50,20)
FN_BDM <-matrix(0,50,20)
PREC_BDM <-matrix(0,50,20)

mse_Prob <- matrix(0,50,20)
mAe_Prob <- matrix(0,50,20)
auc_Prob <- matrix(0,50,20)
bi_Prob <- matrix(0,50,20)
ACC_Prob <-matrix(0,50,20)
FP_Prob <-matrix(0,50,20)
FN_Prob <-matrix(0,50,20)
PREC_Prob <-matrix(0,50,20)


mse_BDM_GoS <- matrix(0,50,20)
mAe_BDM_GoS <- matrix(0,50,20)
auc_BDM_GoS <- matrix(0,50,20)
bi_BDM_GoS <- matrix(0,50,20)
ACC_BDM_GoS <-matrix(0,50,20)
FP_BDM_GoS <-matrix(0,50,20)
FN_BDM_GoS <-matrix(0,50,20)
PREC_BDM_GoS <-matrix(0,50,20)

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
  
  
  #BDM_GoS
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  
  train_g.data = subset(train.data, train.data$wtp != train.data$price)
  train_g.data$predicted1 = ifelse(train_g.data$wtp > train_g.data$price, 1, 0)
  train_g.data$true = ifelse(train_g.data$response_buy == train_g.data$predicted1, 1, 0)
  bdm_true = mean(train_g.data$true)
  bdm_false = 1 - bdm_true
  
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, bdm_true, 0)
  test_q.data$predicted2 = ifelse(test_q.data$wtp < test_q.data$price, bdm_false, 0)  
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted3 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2 + test_q.data$predicted3
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_BDM_GoS[i,20] = mean((y-pred)^2)
  mAe_BDM_GoS[i,20] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM_GoS[i,20] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM_GoS[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_BDM_GoS[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM_GoS[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM_GoS[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM_GoS[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  
  #BDM
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_BDM[i,20] = mean((y-pred)^2)
  mAe_BDM[i,20] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM[i,20] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_BDM[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  #LASSO(C)	
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_1 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_1 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_C[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_C[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_C[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_C[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_C[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_C[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_C[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_C[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(W)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_2 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_2 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_W[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_W[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_W[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_W[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_W[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_W[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_W[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_W[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(WO)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_3 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_3 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WO[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WO[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WO[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_WO[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_WO[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WO[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WO[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WO[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(B)	
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_4 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_4 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_B[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_B[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_B[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_B[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_B[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_B[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_B[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_B[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(BR)	
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_5 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_5 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_BR[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_BR[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_BR[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_BR[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_BR[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_BR[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_BR[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_BR[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WB)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_6 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_6 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WB[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WB[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WB[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_WB[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_WB[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WB[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WB[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WB[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WOB)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_7 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_7 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOB[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOB[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOB[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_WOB[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_WOB[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOB[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOB[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOB[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WOBR)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_8 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_8 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOBR[i,20] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOBR[i,20] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOBR[i,20] = pROC::auc(roc_obj) 
  bi_LASSO_WOBR[i,20] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_WOBR[i,20]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOBR[i,20]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOBR[i,20]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOBR[i,20]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #RF(C)
  
  rfx1 = subset(train.data, select = c(subj_idx,item_id,price,price2,price3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry1 <- tuneRF(rfx1,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m1 <- mtry1[mtry1[, 2] == min(mtry1[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m1, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_C[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_C[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_C[i,20] = pROC::auc(roc_obj)     
  bi_RF_C[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_C[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_C[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_C[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_C[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(W)	
  
  rfx2 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,price,price2,price3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry2 <- tuneRF(rfx2,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m2 <- mtry2[mtry2[, 2] == min(mtry2[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m2, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_W[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_W[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_W[i,20] = pROC::auc(roc_obj)     
  bi_RF_W[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_W[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_W[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_W[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_W[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WO)
  
  rfx3 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WO[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WO[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WO[i,20] = pROC::auc(roc_obj)     
  bi_RF_WO[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_WO[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WO[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WO[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WO[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(B) 
  
  rfx4 = subset(train.data, select = c(subj_idx,item_id,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry4 <- tuneRF(rfx4,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m4 <- mtry4[mtry4[, 2] == min(mtry4[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m4, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_B[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_B[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_B[i,20] = pROC::auc(roc_obj)     
  bi_RF_B[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_B[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_B[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_B[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_B[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(BR)	
  
  rfx5 = subset(train.data, select = c(subj_idx,item_id,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,item_rt_mean,item_rt_std,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry5 <- tuneRF(rfx5,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m5 <- mtry5[mtry5[, 2] == min(mtry5[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m5, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_BR[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_BR[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_BR[i,20] = pROC::auc(roc_obj)     
  bi_RF_BR[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_BR[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_BR[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_BR[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_BR[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(WB)
  
  rfx6 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry6 <- tuneRF(rfx6,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m6 <- mtry6[mtry6[, 2] == min(mtry6[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m6, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WB[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WB[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WB[i,20] = pROC::auc(roc_obj)     
  bi_RF_WB[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_WB[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WB[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WB[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WB[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(WOB)
  
  rfx7 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOB[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOB[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOB[i,20] = pROC::auc(roc_obj)     
  bi_RF_WOB[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_WOB[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOB[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOB[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOB[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(WOBR)	
  
  rfx8 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,item_rt_mean,item_rt_std,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry8 <- tuneRF(rfx8,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m8 <- mtry8[mtry8[, 2] == min(mtry8[, 2]), 1]
  
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+
                      (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+
                      (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+
                      (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+
                      choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+
                      chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+
                      chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m8, importance=TRUE,ntree=500)
  
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOBR[i,20] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOBR[i,20] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOBR[i,20] = pROC::auc(roc_obj)     
  bi_RF_WOBR[i,20] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_RF_WOBR[i,20]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOBR[i,20]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOBR[i,20]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOBR[i,20]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  
  #logit(C)	
  
  model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_C[i,20] = mean((y-pred)^2)
  mAe_logit_C[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_C[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_C[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_C[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_C[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_C[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_C[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #logit(W)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_W[i,20] = mean((y-pred)^2)
  mAe_logit_W[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_W[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_W[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_W[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_W[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_W[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_W[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  #logit(WO)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WO[i,20] = mean((y-pred)^2)
  mAe_logit_WO[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WO[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WO[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_WO[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WO[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WO[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WO[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(B)
  
  model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_B[i,20] = mean((y-pred)^2)
  mAe_logit_B[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_B[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_B[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_B[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_B[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_B[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_B[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(BR)	
  
  model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_BR[i,20] = mean((y-pred)^2)
  mAe_logit_BR[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_BR[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_BR[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_BR[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_BR[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_BR[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_BR[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  #logit(WB)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WB[i,20] = mean((y-pred)^2)
  mAe_logit_WB[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WB[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WB[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_WB[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WB[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WB[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WB[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(WOB)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOB[i,20] = mean((y-pred)^2)
  mAe_logit_WOB[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOB[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOB[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_WOB[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOB[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOB[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOB[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  
  #logit(WOBR)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOBR[i,20] = mean((y-pred)^2)
  mAe_logit_WOBR[i,20] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOBR[i,20] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOBR[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_logit_WOBR[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOBR[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOBR[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOBR[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  #Prob(Buy)
  
  test_q.data = test.data  
  test_q.data$predicted = q_yes_val_buy 
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_Prob[i,20] = mean((y-pred)^2)
  mAe_Prob[i,20] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_Prob[i,20] = pROC::auc(roc_obj)
  bi_Prob[i,20] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_Prob[i,20]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_Prob[i,20]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_Prob[i,20]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_Prob[i,20]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  
  
  #By using the optimized tuning parameters from the largest training set, estimate the training sets of smaller sizes. 
  
  for (j in 3:19) {
    set.seed(j)
    k = j*200
    train.data<-train_9.data[sample(nrow(train_9.data),k), ]
    test.data <- rbind(test_8.data, test_5.data)
    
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
    
    for (d in 1:nrow(train.data)) {
      train.data$chosen_number[d]<-train.data[chosen_variables[train.data$item_id][d]][d,]
    }
    
    chosen_set <- train.data[chosen_variables]
    train.data$stdCount <-apply(chosen_set,1,sd)
    train.data$stdCount_2 <- train.data$stdCount^2
    train.data$stdCount_3 <- train.data$stdCount^3 
    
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
    for (e in 1:nrow(train.data)) {
      train.data$rank[e]<-train.data[rank_variables[train.data$item_id][e]][e,]
    }
    
    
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
    
    for (g in 1:nrow(test.data)) {
      test.data$chosen_number[g]<-test.data[chosen_variables[test.data$item_id][g]][g,]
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
    for (h in 1:nrow(test.data)) {
      test.data$rank[h]<-test.data[rank_variables[test.data$item_id][h]][h,]
    }
    
    
    #BDM_GoS
    #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
    
    train_g.data = subset(train.data, train.data$wtp != train.data$price)
    train_g.data$predicted1 = ifelse(train_g.data$wtp > train_g.data$price, 1, 0)
    train_g.data$true = ifelse(train_g.data$response_buy == train_g.data$predicted1, 1, 0)
    bdm_true = mean(train_g.data$true)
    bdm_false = 1 - bdm_true
    
    test_q.data = test.data
    test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, bdm_true, 0)
    test_q.data$predicted2 = ifelse(test_q.data$wtp < test_q.data$price, bdm_false, 0)  
    sub_mean = subset(train.data, train.data$wtp == train.data$price)
    q_yes_val = mean(sub_mean$response_buy)
    test_q.data$predicted3 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
    test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2 + test_q.data$predicted3
    y=test_q.data$response_buy 
    pred=test_q.data$predicted
    
    
    mse_BDM_GoS[i,j] = mean((y-pred)^2)
    mAe_BDM_GoS[i,j] = mean(abs(y-pred))
    roc_obj <- pROC::roc(y,pred)   
    auc_BDM_GoS[i,j] = pROC::auc(roc_obj)
    pred[pred==1]<-0.9999999999999999
    pred[pred==0]<-0.0000000000000001
    bi_BDM_GoS[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    ACC_BDM_GoS[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_BDM_GoS[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_BDM_GoS[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_BDM_GoS[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
    
    
    #BDM
    #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
    test_q.data = test.data
    test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
    sub_mean = subset(train.data, train.data$wtp == train.data$price)
    q_yes_val = mean(sub_mean$response_buy)
    test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
    test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
    y=test_q.data$response_buy 
    pred=test_q.data$predicted
    
    mse_BDM[i,j] = mean((y-pred)^2)
    mAe_BDM[i,j] = mean(abs(y-pred))
    roc_obj <- pROC::roc(y,pred)   
    auc_BDM[i,j] = pROC::auc(roc_obj)
    pred[pred==1]<-0.9999999999999999
    pred[pred==0]<-0.0000000000000001
    bi_BDM[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    ACC_BDM[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_BDM[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_BDM[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_BDM[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
    
    #LASSO(C)	
    
    x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,train.data)[,-1]
    x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_1 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_C[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_C[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_C[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_C[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_LASSO_C[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_C[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_C[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_C[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
    
    
    #LASSO(W)	
    
    x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
    x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_2 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_W[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_W[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_W[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_W[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_LASSO_W[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_W[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_W[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_W[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
    
    #LASSO(WO)	
    
    x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
    x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_3 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_WO[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_WO[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_WO[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_WO[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_LASSO_WO[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_WO[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_WO[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_WO[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
    
    #LASSO(B)
    
    x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
    x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_4 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_B[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_B[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_B[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_B[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_LASSO_B[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_B[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_B[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_B[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
    
    #LASSO(BR)	
    
    x=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
    y=train.data$response_buy
    x_test=model.matrix (response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
    y_test=test.data$response_buy
    
    library (glmnet) 
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_5 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_BR[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_BR[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_BR[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_BR[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_LASSO_BR[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_BR[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_BR[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_BR[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
    
    
    #LASSO(WB)
    
    x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
    x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_6 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_WB[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_WB[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_WB[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_WB[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_LASSO_WB[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_WB[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_WB[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_WB[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
    
    #LASSO(WOB)	
    
    x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,train.data)[,-1]
    x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,test.data)[,-1]
    y=train.data$response_buy
    y_test=test.data$response_buy
    
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_7 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_WOB[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_WOB[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_WOB[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_WOB[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_LASSO_WOB[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_WOB[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_WOB[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_WOB[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
    
    
    #LASSO(WOBR)	
    
    x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
    y=train.data$response_buy
    x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
    y_test=test.data$response_buy
    
    library (glmnet) 
    lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
    lasso.pred=predict(lasso.mod,s=bestlam_8 ,newx=x_test, family="binomial", type ="response")
    mse_LASSO_WOBR[i,j] = mean((lasso.pred-y_test)^2)
    mAe_LASSO_WOBR[i,j] = mean(abs(lasso.pred-y_test))
    roc_obj <- pROC::roc(y_test,lasso.pred)
    auc_LASSO_WOBR[i,j] = pROC::auc(roc_obj) 
    bi_LASSO_WOBR[i,j] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_LASSO_WOBR[i,j]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FP_LASSO_WOBR[i,j]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    FN_LASSO_WOBR[i,j]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
    PREC_LASSO_WOBR[i,j]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
    
    #RF(C)
    
    rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m1, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_C[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_C[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_C[i,j] = pROC::auc(roc_obj)     
    bi_RF_C[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_RF_C[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_C[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_C[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_C[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    #RF(W)	
    
    rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m2, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_W[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_W[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_W[i,j] = pROC::auc(roc_obj)     
    bi_RF_W[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_RF_W[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_W[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_W[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_W[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    #RF(WO)	
    
    rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_WO[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_WO[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_WO[i,j] = pROC::auc(roc_obj)     
    bi_RF_WO[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_RF_WO[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_WO[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_WO[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_WO[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    
    #RF(B)	 
    
    rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m4, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_B[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_B[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_B[i,j] = pROC::auc(roc_obj)     
    bi_RF_B[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_RF_B[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_B[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_B[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_B[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    
    #RF(BR)	
    
    rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m5, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_BR[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_BR[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_BR[i,j] = pROC::auc(roc_obj)     
    bi_RF_BR[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_RF_BR[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_BR[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_BR[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_BR[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    
    #RF(WB)
    
    rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m6, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_WB[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_WB[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_WB[i,j] = pROC::auc(roc_obj)     
    bi_RF_WB[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    ACC_RF_WB[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_WB[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_WB[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_WB[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    
    #RF(WOB)	
    
    rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_WOB[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_WOB[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_WOB[i,j] = pROC::auc(roc_obj)     
    bi_RF_WOB[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_RF_WOB[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_WOB[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_WOB[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_WOB[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    #RF(WOBR)	
    
    rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+
                        (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+
                        (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+
                        (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+
                        choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+
                        chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+
                        chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m8, importance=TRUE,ntree=500)
    
    predictions <- predict(object=rf, test.data, type='prob')
    y_test=test.data$response_buy
    
    mse_RF_WOBR[i,j] = mean((predictions[,2]-y_test)^2)
    mAe_RF_WOBR[i,j] = mean(abs(predictions[,2]-y_test)) 
    roc_obj <- pROC::roc(y_test, predictions[,2])
    auc_RF_WOBR[i,j] = pROC::auc(roc_obj)     
    bi_RF_WOBR[i,j] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
    
    ACC_RF_WOBR[i,j]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FP_RF_WOBR[i,j]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    FN_RF_WOBR[i,j]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
    PREC_RF_WOBR[i,j]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
    
    
    #logit(C)	
    
    model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_C[i,j] = mean((y-pred)^2)
    mAe_logit_C[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_C[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_C[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_C[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_C[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_C[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_C[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
    
    #logit(W)	
    
    model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_W[i,j] = mean((y-pred)^2)
    mAe_logit_W[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_W[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_W[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_W[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_W[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_W[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_W[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
    
    #logit(WO)
    
    model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_WO[i,j] = mean((y-pred)^2)
    mAe_logit_WO[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_WO[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_WO[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_WO[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_WO[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_WO[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_WO[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
    
    #logit(B)
    
    model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_B[i,j] = mean((y-pred)^2)
    mAe_logit_B[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_B[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_B[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_B[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_B[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_B[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_B[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
    
    #logit(BR)	
    
    model <- glm(response_buy~price2+price3+price*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_BR[i,j] = mean((y-pred)^2)
    mAe_logit_BR[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_BR[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_BR[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_BR[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_BR[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_BR[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_BR[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
    
    
    #logit(WB)	
    
    model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_WB[i,j] = mean((y-pred)^2)
    mAe_logit_WB[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_WB[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_WB[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_WB[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_WB[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_WB[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_WB[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
    
    #logit(WOB)
    
    model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_WOB[i,j] = mean((y-pred)^2)
    mAe_logit_WOB[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_WOB[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_WOB[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    
    ACC_logit_WOB[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_WOB[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_WOB[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_WOB[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
    
    #logit(WOBR)	
    
    model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
    pred=predict.glm(model,test.data, type ="response")
    y=test.data$response_buy
    mse_logit_WOBR[i,j] = mean((y-pred)^2)
    mAe_logit_WOBR[i,j] = mean(abs(y-pred))
    library(pROC)
    roc_obj <- pROC::roc(y,pred)
    auc_logit_WOBR[i,j] = pROC::auc(roc_obj) 
    library(dismo)
    bi_logit_WOBR[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
    
    ACC_logit_WOBR[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_logit_WOBR[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_logit_WOBR[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_logit_WOBR[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
    
    
    #Prob(Buy)
    
    test_q.data = test.data  
    test_q.data$predicted = q_yes_val_buy 
    y=test_q.data$response_buy 
    pred=test_q.data$predicted
    
    mse_Prob[i,j] = mean((y-pred)^2)
    mAe_Prob[i,j] = mean(abs(y-pred))
    roc_obj <- pROC::roc(y,pred)   
    auc_Prob[i,j] = pROC::auc(roc_obj)
    bi_Prob[i,j] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE) 
    
    ACC_Prob[i,j]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
    FP_Prob[i,j]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
    FN_Prob[i,j]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
    PREC_Prob[i,j]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
    
    
  }
  
}


# Create summary tables of all the models averaging over 50 runs 

MSE_average_over_50_runs <-matrix(0,20,27)
MAE_average_over_50_runs <-matrix(0,20,27)
AUC_average_over_50_runs <-matrix(0,20,27)
Bi_Dev_average_over_50_runs <-matrix(0,20,27)
Accuracy_average_over_50_runs <-matrix(0,20,27)
False_P_average_over_50_runs <-matrix(0,20,27)
False_N_average_over_50_runs <-matrix(0,20,27)
Precision_average_over_50_runs <-matrix(0,20,27)
SE_of_MSEs_largest_set <-matrix(0,20,27)

MSE_average_over_50_runs <- cbind(MSE_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))  
MAE_average_over_50_runs <- cbind(MAE_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
AUC_average_over_50_runs <- cbind(AUC_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
Bi_Dev_average_over_50_runs <- cbind(Bi_Dev_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
Accuracy_average_over_50_runs <- cbind(Accuracy_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
False_P_average_over_50_runs <- cbind(False_P_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
False_N_average_over_50_runs <- cbind(False_N_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))
Precision_average_over_50_runs <- cbind(Precision_average_over_50_runs, c(200, 400, 600, 800, 1000, 1200, 1400, 1600, 1800, 2000, 2200, 2400, 2600, 2800, 3000, 3200, 3400, 3600, 3800, 3960))

colnames(MSE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(MAE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(AUC_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(Bi_Dev_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(Accuracy_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(False_P_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(False_N_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(Precision_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)","n")
colnames(SE_of_MSEs_largest_set) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")


MSE_average_over_50_runs[,1]<-colMeans(mse_BDM)
MSE_average_over_50_runs[,2]<-colMeans(mse_BDM_GoS)
MSE_average_over_50_runs[,3]<-colMeans(mse_Prob)
MSE_average_over_50_runs[,4]<-colMeans(mse_logit_C)
MSE_average_over_50_runs[,5]<-colMeans(mse_logit_W)
MSE_average_over_50_runs[,6]<-colMeans(mse_logit_WO)
MSE_average_over_50_runs[,7]<-colMeans(mse_logit_B)
MSE_average_over_50_runs[,8]<-colMeans(mse_logit_BR)
MSE_average_over_50_runs[,9]<-colMeans(mse_logit_WB)
MSE_average_over_50_runs[,10]<-colMeans(mse_logit_WOB)
MSE_average_over_50_runs[,11]<-colMeans(mse_logit_WOBR)
MSE_average_over_50_runs[,12]<-colMeans(mse_LASSO_C)
MSE_average_over_50_runs[,13]<-colMeans(mse_LASSO_W)
MSE_average_over_50_runs[,14]<-colMeans(mse_LASSO_WO)
MSE_average_over_50_runs[,15]<-colMeans(mse_LASSO_B)
MSE_average_over_50_runs[,16]<-colMeans(mse_LASSO_BR)
MSE_average_over_50_runs[,17]<-colMeans(mse_LASSO_WB)
MSE_average_over_50_runs[,18]<-colMeans(mse_LASSO_WOB)
MSE_average_over_50_runs[,19]<-colMeans(mse_LASSO_WOBR)
MSE_average_over_50_runs[,20]<-colMeans(mse_RF_C)
MSE_average_over_50_runs[,21]<-colMeans(mse_RF_W)
MSE_average_over_50_runs[,22]<-colMeans(mse_RF_WO)
MSE_average_over_50_runs[,23]<-colMeans(mse_RF_B)
MSE_average_over_50_runs[,24]<-colMeans(mse_RF_BR)
MSE_average_over_50_runs[,25]<-colMeans(mse_RF_WB)
MSE_average_over_50_runs[,26]<-colMeans(mse_RF_WOB)
MSE_average_over_50_runs[,27]<-colMeans(mse_RF_WOBR)

MAE_average_over_50_runs[,1]<-colMeans(mAe_BDM)
MAE_average_over_50_runs[,2]<-colMeans(mAe_BDM_GoS)
MAE_average_over_50_runs[,3]<-colMeans(mAe_Prob)
MAE_average_over_50_runs[,4]<-colMeans(mAe_logit_C)
MAE_average_over_50_runs[,5]<-colMeans(mAe_logit_W)
MAE_average_over_50_runs[,6]<-colMeans(mAe_logit_WO)
MAE_average_over_50_runs[,7]<-colMeans(mAe_logit_B)
MAE_average_over_50_runs[,8]<-colMeans(mAe_logit_BR)
MAE_average_over_50_runs[,9]<-colMeans(mAe_logit_WB)
MAE_average_over_50_runs[,10]<-colMeans(mAe_logit_WOB)
MAE_average_over_50_runs[,11]<-colMeans(mAe_logit_WOBR)
MAE_average_over_50_runs[,12]<-colMeans(mAe_LASSO_C)
MAE_average_over_50_runs[,13]<-colMeans(mAe_LASSO_W)
MAE_average_over_50_runs[,14]<-colMeans(mAe_LASSO_WO)
MAE_average_over_50_runs[,15]<-colMeans(mAe_LASSO_B)
MAE_average_over_50_runs[,16]<-colMeans(mAe_LASSO_BR)
MAE_average_over_50_runs[,17]<-colMeans(mAe_LASSO_WB)
MAE_average_over_50_runs[,18]<-colMeans(mAe_LASSO_WOB)
MAE_average_over_50_runs[,19]<-colMeans(mAe_LASSO_WOBR)
MAE_average_over_50_runs[,20]<-colMeans(mAe_RF_C)
MAE_average_over_50_runs[,21]<-colMeans(mAe_RF_W)
MAE_average_over_50_runs[,22]<-colMeans(mAe_RF_WO)
MAE_average_over_50_runs[,23]<-colMeans(mAe_RF_B)
MAE_average_over_50_runs[,24]<-colMeans(mAe_RF_BR)
MAE_average_over_50_runs[,25]<-colMeans(mAe_RF_WB)
MAE_average_over_50_runs[,26]<-colMeans(mAe_RF_WOB)
MAE_average_over_50_runs[,27]<-colMeans(mAe_RF_WOBR)

AUC_average_over_50_runs[,1]<-colMeans(auc_BDM)
AUC_average_over_50_runs[,2]<-colMeans(auc_BDM_GoS)
AUC_average_over_50_runs[,3]<-colMeans(auc_Prob)
AUC_average_over_50_runs[,4]<-colMeans(auc_logit_C)
AUC_average_over_50_runs[,5]<-colMeans(auc_logit_W)
AUC_average_over_50_runs[,6]<-colMeans(auc_logit_WO)
AUC_average_over_50_runs[,7]<-colMeans(auc_logit_B)
AUC_average_over_50_runs[,8]<-colMeans(auc_logit_BR)
AUC_average_over_50_runs[,9]<-colMeans(auc_logit_WB)
AUC_average_over_50_runs[,10]<-colMeans(auc_logit_WOB)
AUC_average_over_50_runs[,11]<-colMeans(auc_logit_WOBR)
AUC_average_over_50_runs[,12]<-colMeans(auc_LASSO_C)
AUC_average_over_50_runs[,13]<-colMeans(auc_LASSO_W)
AUC_average_over_50_runs[,14]<-colMeans(auc_LASSO_WO)
AUC_average_over_50_runs[,15]<-colMeans(auc_LASSO_B)
AUC_average_over_50_runs[,16]<-colMeans(auc_LASSO_BR)
AUC_average_over_50_runs[,17]<-colMeans(auc_LASSO_WB)
AUC_average_over_50_runs[,18]<-colMeans(auc_LASSO_WOB)
AUC_average_over_50_runs[,19]<-colMeans(auc_LASSO_WOBR)
AUC_average_over_50_runs[,20]<-colMeans(auc_RF_C)
AUC_average_over_50_runs[,21]<-colMeans(auc_RF_W)
AUC_average_over_50_runs[,22]<-colMeans(auc_RF_WO)
AUC_average_over_50_runs[,23]<-colMeans(auc_RF_B)
AUC_average_over_50_runs[,24]<-colMeans(auc_RF_BR)
AUC_average_over_50_runs[,25]<-colMeans(auc_RF_WB)
AUC_average_over_50_runs[,26]<-colMeans(auc_RF_WOB)
AUC_average_over_50_runs[,27]<-colMeans(auc_RF_WOBR)

Bi_Dev_average_over_50_runs[,1]<-colMeans(bi_BDM)
Bi_Dev_average_over_50_runs[,2]<-colMeans(bi_BDM_GoS)
Bi_Dev_average_over_50_runs[,3]<-colMeans(bi_Prob)
Bi_Dev_average_over_50_runs[,4]<-colMeans(bi_logit_C)
Bi_Dev_average_over_50_runs[,5]<-colMeans(bi_logit_W)
Bi_Dev_average_over_50_runs[,6]<-colMeans(bi_logit_WO)
Bi_Dev_average_over_50_runs[,7]<-colMeans(bi_logit_B)
Bi_Dev_average_over_50_runs[,8]<-colMeans(bi_logit_BR)
Bi_Dev_average_over_50_runs[,9]<-colMeans(bi_logit_WB)
Bi_Dev_average_over_50_runs[,10]<-colMeans(bi_logit_WOB)
Bi_Dev_average_over_50_runs[,11]<-colMeans(bi_logit_WOBR)
Bi_Dev_average_over_50_runs[,12]<-colMeans(bi_LASSO_C)
Bi_Dev_average_over_50_runs[,13]<-colMeans(bi_LASSO_W)
Bi_Dev_average_over_50_runs[,14]<-colMeans(bi_LASSO_WO)
Bi_Dev_average_over_50_runs[,15]<-colMeans(bi_LASSO_B)
Bi_Dev_average_over_50_runs[,16]<-colMeans(bi_LASSO_BR)
Bi_Dev_average_over_50_runs[,17]<-colMeans(bi_LASSO_WB)
Bi_Dev_average_over_50_runs[,18]<-colMeans(bi_LASSO_WOB)
Bi_Dev_average_over_50_runs[,19]<-colMeans(bi_LASSO_WOBR)
Bi_Dev_average_over_50_runs[,20]<-colMeans(bi_RF_C)
Bi_Dev_average_over_50_runs[,21]<-colMeans(bi_RF_W)
Bi_Dev_average_over_50_runs[,22]<-colMeans(bi_RF_WO)
Bi_Dev_average_over_50_runs[,23]<-colMeans(bi_RF_B)
Bi_Dev_average_over_50_runs[,24]<-colMeans(bi_RF_BR)
Bi_Dev_average_over_50_runs[,25]<-colMeans(bi_RF_WB)
Bi_Dev_average_over_50_runs[,26]<-colMeans(bi_RF_WOB)
Bi_Dev_average_over_50_runs[,27]<-colMeans(bi_RF_WOBR)

Accuracy_average_over_50_runs[,1]<-colMeans(ACC_BDM)
Accuracy_average_over_50_runs[,2]<-colMeans(ACC_BDM_GoS)
Accuracy_average_over_50_runs[,3]<-colMeans(ACC_Prob)
Accuracy_average_over_50_runs[,4]<-colMeans(ACC_logit_C)
Accuracy_average_over_50_runs[,5]<-colMeans(ACC_logit_W)
Accuracy_average_over_50_runs[,6]<-colMeans(ACC_logit_WO)
Accuracy_average_over_50_runs[,7]<-colMeans(ACC_logit_B)
Accuracy_average_over_50_runs[,8]<-colMeans(ACC_logit_BR)
Accuracy_average_over_50_runs[,9]<-colMeans(ACC_logit_WB)
Accuracy_average_over_50_runs[,10]<-colMeans(ACC_logit_WOB)
Accuracy_average_over_50_runs[,11]<-colMeans(ACC_logit_WOBR)
Accuracy_average_over_50_runs[,12]<-colMeans(ACC_LASSO_C)
Accuracy_average_over_50_runs[,13]<-colMeans(ACC_LASSO_W)
Accuracy_average_over_50_runs[,14]<-colMeans(ACC_LASSO_WO)
Accuracy_average_over_50_runs[,15]<-colMeans(ACC_LASSO_B)
Accuracy_average_over_50_runs[,16]<-colMeans(ACC_LASSO_BR)
Accuracy_average_over_50_runs[,17]<-colMeans(ACC_LASSO_WB)
Accuracy_average_over_50_runs[,18]<-colMeans(ACC_LASSO_WOB)
Accuracy_average_over_50_runs[,19]<-colMeans(ACC_LASSO_WOBR)
Accuracy_average_over_50_runs[,20]<-colMeans(ACC_RF_C)
Accuracy_average_over_50_runs[,21]<-colMeans(ACC_RF_W)
Accuracy_average_over_50_runs[,22]<-colMeans(ACC_RF_WO)
Accuracy_average_over_50_runs[,23]<-colMeans(ACC_RF_B)
Accuracy_average_over_50_runs[,24]<-colMeans(ACC_RF_BR)
Accuracy_average_over_50_runs[,25]<-colMeans(ACC_RF_WB)
Accuracy_average_over_50_runs[,26]<-colMeans(ACC_RF_WOB)
Accuracy_average_over_50_runs[,27]<-colMeans(ACC_RF_WOBR)


False_P_average_over_50_runs[,1]<-colMeans(FP_BDM)
False_P_average_over_50_runs[,2]<-colMeans(FP_BDM_GoS)
False_P_average_over_50_runs[,3]<-colMeans(FP_Prob)
False_P_average_over_50_runs[,4]<-colMeans(FP_logit_C)
False_P_average_over_50_runs[,5]<-colMeans(FP_logit_W)
False_P_average_over_50_runs[,6]<-colMeans(FP_logit_WO)
False_P_average_over_50_runs[,7]<-colMeans(FP_logit_B)
False_P_average_over_50_runs[,8]<-colMeans(FP_logit_BR)
False_P_average_over_50_runs[,9]<-colMeans(FP_logit_WB)
False_P_average_over_50_runs[,10]<-colMeans(FP_logit_WOB)
False_P_average_over_50_runs[,11]<-colMeans(FP_logit_WOBR)
False_P_average_over_50_runs[,12]<-colMeans(FP_LASSO_C)
False_P_average_over_50_runs[,13]<-colMeans(FP_LASSO_W)
False_P_average_over_50_runs[,14]<-colMeans(FP_LASSO_WO)
False_P_average_over_50_runs[,15]<-colMeans(FP_LASSO_B)
False_P_average_over_50_runs[,16]<-colMeans(FP_LASSO_BR)
False_P_average_over_50_runs[,17]<-colMeans(FP_LASSO_WB)
False_P_average_over_50_runs[,18]<-colMeans(FP_LASSO_WOB)
False_P_average_over_50_runs[,19]<-colMeans(FP_LASSO_WOBR)
False_P_average_over_50_runs[,20]<-colMeans(FP_RF_C)
False_P_average_over_50_runs[,21]<-colMeans(FP_RF_W)
False_P_average_over_50_runs[,22]<-colMeans(FP_RF_WO)
False_P_average_over_50_runs[,23]<-colMeans(FP_RF_B)
False_P_average_over_50_runs[,24]<-colMeans(FP_RF_BR)
False_P_average_over_50_runs[,25]<-colMeans(FP_RF_WB)
False_P_average_over_50_runs[,26]<-colMeans(FP_RF_WOB)
False_P_average_over_50_runs[,27]<-colMeans(FP_RF_WOBR)


False_N_average_over_50_runs[,1]<-colMeans(FN_BDM)
False_N_average_over_50_runs[,2]<-colMeans(FN_BDM_GoS)
False_N_average_over_50_runs[,3]<-colMeans(FN_Prob)
False_N_average_over_50_runs[,4]<-colMeans(FN_logit_C)
False_N_average_over_50_runs[,5]<-colMeans(FN_logit_W)
False_N_average_over_50_runs[,6]<-colMeans(FN_logit_WO)
False_N_average_over_50_runs[,7]<-colMeans(FN_logit_B)
False_N_average_over_50_runs[,8]<-colMeans(FN_logit_BR)
False_N_average_over_50_runs[,9]<-colMeans(FN_logit_WB)
False_N_average_over_50_runs[,10]<-colMeans(FN_logit_WOB)
False_N_average_over_50_runs[,11]<-colMeans(FN_logit_WOBR)
False_N_average_over_50_runs[,12]<-colMeans(FN_LASSO_C)
False_N_average_over_50_runs[,13]<-colMeans(FN_LASSO_W)
False_N_average_over_50_runs[,14]<-colMeans(FN_LASSO_WO)
False_N_average_over_50_runs[,15]<-colMeans(FN_LASSO_B)
False_N_average_over_50_runs[,16]<-colMeans(FN_LASSO_BR)
False_N_average_over_50_runs[,17]<-colMeans(FN_LASSO_WB)
False_N_average_over_50_runs[,18]<-colMeans(FN_LASSO_WOB)
False_N_average_over_50_runs[,19]<-colMeans(FN_LASSO_WOBR)
False_N_average_over_50_runs[,20]<-colMeans(FN_RF_C)
False_N_average_over_50_runs[,21]<-colMeans(FN_RF_W)
False_N_average_over_50_runs[,22]<-colMeans(FN_RF_WO)
False_N_average_over_50_runs[,23]<-colMeans(FN_RF_B)
False_N_average_over_50_runs[,24]<-colMeans(FN_RF_BR)
False_N_average_over_50_runs[,25]<-colMeans(FN_RF_WB)
False_N_average_over_50_runs[,26]<-colMeans(FN_RF_WOB)
False_N_average_over_50_runs[,27]<-colMeans(FN_RF_WOBR)


Precision_average_over_50_runs[,1]<-colMeans(PREC_BDM)
Precision_average_over_50_runs[,2]<-colMeans(PREC_BDM_GoS)
Precision_average_over_50_runs[,3]<-colMeans(PREC_Prob)
Precision_average_over_50_runs[,4]<-colMeans(PREC_logit_C)
Precision_average_over_50_runs[,5]<-colMeans(PREC_logit_W)
Precision_average_over_50_runs[,6]<-colMeans(PREC_logit_WO)
Precision_average_over_50_runs[,7]<-colMeans(PREC_logit_B)
Precision_average_over_50_runs[,8]<-colMeans(PREC_logit_BR)
Precision_average_over_50_runs[,9]<-colMeans(PREC_logit_WB)
Precision_average_over_50_runs[,10]<-colMeans(PREC_logit_WOB)
Precision_average_over_50_runs[,11]<-colMeans(PREC_logit_WOBR)
Precision_average_over_50_runs[,12]<-colMeans(PREC_LASSO_C)
Precision_average_over_50_runs[,13]<-colMeans(PREC_LASSO_W)
Precision_average_over_50_runs[,14]<-colMeans(PREC_LASSO_WO)
Precision_average_over_50_runs[,15]<-colMeans(PREC_LASSO_B)
Precision_average_over_50_runs[,16]<-colMeans(PREC_LASSO_BR)
Precision_average_over_50_runs[,17]<-colMeans(PREC_LASSO_WB)
Precision_average_over_50_runs[,18]<-colMeans(PREC_LASSO_WOB)
Precision_average_over_50_runs[,19]<-colMeans(PREC_LASSO_WOBR)
Precision_average_over_50_runs[,20]<-colMeans(PREC_RF_C)
Precision_average_over_50_runs[,21]<-colMeans(PREC_RF_W)
Precision_average_over_50_runs[,22]<-colMeans(PREC_RF_WO)
Precision_average_over_50_runs[,23]<-colMeans(PREC_RF_B)
Precision_average_over_50_runs[,24]<-colMeans(PREC_RF_BR)
Precision_average_over_50_runs[,25]<-colMeans(PREC_RF_WB)
Precision_average_over_50_runs[,26]<-colMeans(PREC_RF_WOB)
Precision_average_over_50_runs[,27]<-colMeans(PREC_RF_WOBR)


SE_of_MSEs_largest_set[,1]<-std.error(mse_BDM)
SE_of_MSEs_largest_set[,2]<-std.error(mse_BDM_GoS)
SE_of_MSEs_largest_set[,3]<-std.error(mse_Prob)
SE_of_MSEs_largest_set[,4]<-std.error(mse_logit_C)
SE_of_MSEs_largest_set[,5]<-std.error(mse_logit_W)
SE_of_MSEs_largest_set[,6]<-std.error(mse_logit_WO)
SE_of_MSEs_largest_set[,7]<-std.error(mse_logit_B)
SE_of_MSEs_largest_set[,8]<-std.error(mse_logit_BR)
SE_of_MSEs_largest_set[,9]<-std.error(mse_logit_WB)
SE_of_MSEs_largest_set[,10]<-std.error(mse_logit_WOB)
SE_of_MSEs_largest_set[,11]<-std.error(mse_logit_WOBR)
SE_of_MSEs_largest_set[,12]<-std.error(mse_LASSO_C)
SE_of_MSEs_largest_set[,13]<-std.error(mse_LASSO_W)
SE_of_MSEs_largest_set[,14]<-std.error(mse_LASSO_WO)
SE_of_MSEs_largest_set[,15]<-std.error(mse_LASSO_B)
SE_of_MSEs_largest_set[,16]<-std.error(mse_LASSO_BR)
SE_of_MSEs_largest_set[,17]<-std.error(mse_LASSO_WB)
SE_of_MSEs_largest_set[,18]<-std.error(mse_LASSO_WOB)
SE_of_MSEs_largest_set[,19]<-std.error(mse_LASSO_WOBR)
SE_of_MSEs_largest_set[,20]<-std.error(mse_RF_C)
SE_of_MSEs_largest_set[,21]<-std.error(mse_RF_W)
SE_of_MSEs_largest_set[,22]<-std.error(mse_RF_WO)
SE_of_MSEs_largest_set[,23]<-std.error(mse_RF_B)
SE_of_MSEs_largest_set[,24]<-std.error(mse_RF_BR)
SE_of_MSEs_largest_set[,25]<-std.error(mse_RF_WB)
SE_of_MSEs_largest_set[,26]<-std.error(mse_RF_WOB)
SE_of_MSEs_largest_set[,27]<-std.error(mse_RF_WOBR)


MSE_average_over_50_runs <-  MSE_average_over_50_runs[c(-1,-2),]
MAE_average_over_50_runs <-  MAE_average_over_50_runs[c(-1,-2),]
AUC_average_over_50_runs <-  AUC_average_over_50_runs[c(-1,-2),]
Bi_Dev_average_over_50_runs <-  Bi_Dev_average_over_50_runs[c(-1,-2),]
Accuracy_average_over_50_runs <-  Accuracy_average_over_50_runs[c(-1,-2),]
False_P_average_over_50_runs <-  False_P_average_over_50_runs[c(-1,-2),]
False_N_average_over_50_runs <-  False_N_average_over_50_runs[c(-1,-2),]
Precision_average_over_50_runs <-  Precision_average_over_50_runs[c(-1,-2),]
SE_of_MSEs_largest_set<- SE_of_MSEs_largest_set[-c(1:19),]

var_name_list <- c("n","BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")

MSE_average_over_50_runs <- MSE_average_over_50_runs[,var_name_list]
MAE_average_over_50_runs <- MAE_average_over_50_runs[,var_name_list]
AUC_average_over_50_runs <- AUC_average_over_50_runs[,var_name_list]
Bi_Dev_average_over_50_runs <- Bi_Dev_average_over_50_runs[,var_name_list]
Accuracy_average_over_50_runs <- Accuracy_average_over_50_runs[,var_name_list]
False_P_average_over_50_runs <- False_P_average_over_50_runs[,var_name_list]
False_N_average_over_50_runs <- False_N_average_over_50_runs[,var_name_list]
Precision_average_over_50_runs <- Precision_average_over_50_runs[,var_name_list]


#Data on each model and summary tables into csv files. 

write.csv(mse_LASSO_C,"mse_LASSO_C.csv")
write.csv(mAe_LASSO_C,"mAe_LASSO_C.csv")
write.csv(auc_LASSO_C,"auc_LASSO_C.csv")
write.csv(bi_LASSO_C,"bi_LASSO_C.csv")
write.csv(mse_LASSO_W,"mse_LASSO_W.csv")
write.csv(mAe_LASSO_W,"mAe_LASSO_W.csv")
write.csv(auc_LASSO_W,"auc_LASSO_W.csv")
write.csv(bi_LASSO_W,"bi_LASSO_W.csv")
write.csv(mse_LASSO_WO,"mse_LASSO_WO.csv")
write.csv(mAe_LASSO_WO,"mAe_LASSO_WO.csv")
write.csv(auc_LASSO_WO,"auc_LASSO_WO.csv")
write.csv(bi_LASSO_WO,"bi_LASSO_WO.csv")
write.csv(mse_LASSO_B,"mse_LASSO_B.csv")
write.csv(mAe_LASSO_B,"mAe_LASSO_B.csv")
write.csv(auc_LASSO_B,"auc_LASSO_B.csv")
write.csv(bi_LASSO_B,"bi_LASSO_B.csv")
write.csv(mse_LASSO_BR,"mse_LASSO_BR.csv")
write.csv(mAe_LASSO_BR,"mAe_LASSO_BR.csv")
write.csv(auc_LASSO_BR,"auc_LASSO_BR.csv")
write.csv(bi_LASSO_BR,"bi_LASSO_BR.csv")
write.csv(mse_LASSO_WB,"mse_LASSO_WB.csv")
write.csv(mAe_LASSO_WB,"mAe_LASSO_WB.csv")
write.csv(auc_LASSO_WB,"auc_LASSO_WB.csv")
write.csv(bi_LASSO_WB,"bi_LASSO_WB.csv")
write.csv(mse_LASSO_WOB,"mse_LASSO_WOB.csv")
write.csv(mAe_LASSO_WOB,"mAe_LASSO_WOB.csv")
write.csv(auc_LASSO_WOB,"auc_LASSO_WOB.csv")
write.csv(bi_LASSO_WOB,"bi_LASSO_WOB.csv")
write.csv(mse_LASSO_WOBR,"mse_LASSO_WOBR.csv")
write.csv(mAe_LASSO_WOBR,"mAe_LASSO_WOBR.csv")
write.csv(auc_LASSO_WOBR,"auc_LASSO_WOBR.csv")
write.csv(bi_LASSO_WOBR,"bi_LASSO_WOBR.csv")
write.csv(mse_RF_C,"mse_RF_C.csv")
write.csv(mAe_RF_C,"mAe_RF_C.csv")
write.csv(auc_RF_C,"auc_RF_C.csv")
write.csv(bi_RF_C,"bi_RF_C.csv")
write.csv(mse_RF_W,"mse_RF_W.csv")
write.csv(mAe_RF_W,"mAe_RF_W.csv")
write.csv(auc_RF_W,"auc_RF_W.csv")
write.csv(bi_RF_W,"bi_RF_W.csv")
write.csv(mse_RF_WO,"mse_RF_WO.csv")
write.csv(mAe_RF_WO,"mAe_RF_WO.csv")
write.csv(auc_RF_WO,"auc_RF_WO.csv")
write.csv(bi_RF_WO,"bi_RF_WO.csv")
write.csv(mse_RF_B,"mse_RF_B.csv")
write.csv(mAe_RF_B,"mAe_RF_B.csv")
write.csv(auc_RF_B,"auc_RF_B.csv")
write.csv(bi_RF_B,"bi_RF_B.csv")
write.csv(mse_RF_BR,"mse_RF_BR.csv")
write.csv(mAe_RF_BR,"mAe_RF_BR.csv")
write.csv(auc_RF_BR,"auc_RF_BR.csv")
write.csv(bi_RF_BR,"bi_RF_BR.csv")
write.csv(mse_RF_WB,"mse_RF_WB.csv")
write.csv(mAe_RF_WB,"mAe_RF_WB.csv")
write.csv(auc_RF_WB,"auc_RF_WB.csv")
write.csv(bi_RF_WB,"bi_RF_WB.csv")
write.csv(mse_RF_WOB,"mse_RF_WOB.csv")
write.csv(mAe_RF_WOB,"mAe_RF_WOB.csv")
write.csv(auc_RF_WOB,"auc_RF_WOB.csv")
write.csv(bi_RF_WOB,"bi_RF_WOB.csv")
write.csv(mse_RF_WOBR,"mse_RF_WOBR.csv")
write.csv(mAe_RF_WOBR,"mAe_RF_WOBR.csv")
write.csv(auc_RF_WOBR,"auc_RF_WOBR.csv")
write.csv(bi_RF_WOBR,"bi_RF_WOBR.csv")
write.csv(mse_logit_C,"mse_logit_C.csv")
write.csv(mAe_logit_C,"mAe_logit_C.csv")
write.csv(auc_logit_C,"auc_logit_C.csv")
write.csv(bi_logit_C,"bi_logit_C.csv")
write.csv(mse_logit_W,"mse_logit_W.csv")
write.csv(mAe_logit_W,"mAe_logit_W.csv")
write.csv(auc_logit_W,"auc_logit_W.csv")
write.csv(bi_logit_W,"bi_logit_W.csv")
write.csv(mse_logit_WO,"mse_logit_WO.csv")
write.csv(mAe_logit_WO,"mAe_logit_WO.csv")
write.csv(auc_logit_WO,"auc_logit_WO.csv")
write.csv(bi_logit_WO,"bi_logit_WO.csv")
write.csv(mse_logit_B,"mse_logit_B.csv")
write.csv(mAe_logit_B,"mAe_logit_B.csv")
write.csv(auc_logit_B,"auc_logit_B.csv")
write.csv(bi_logit_B,"bi_logit_B.csv")
write.csv(mse_logit_BR,"mse_logit_BR.csv")
write.csv(mAe_logit_BR,"mAe_logit_BR.csv")
write.csv(auc_logit_BR,"auc_logit_BR.csv")
write.csv(bi_logit_BR,"bi_logit_BR.csv")
write.csv(mse_logit_WB,"mse_logit_WB.csv")
write.csv(mAe_logit_WB,"mAe_logit_WB.csv")
write.csv(auc_logit_WB,"auc_logit_WB.csv")
write.csv(bi_logit_WB,"bi_logit_WB.csv")
write.csv(mse_logit_WOB,"mse_logit_WOB.csv")
write.csv(mAe_logit_WOB,"mAe_logit_WOB.csv")
write.csv(auc_logit_WOB,"auc_logit_WOB.csv")
write.csv(bi_logit_WOB,"bi_logit_WOB.csv")
write.csv(mse_logit_WOBR,"mse_logit_WOBR.csv")
write.csv(mAe_logit_WOBR,"mAe_logit_WOBR.csv")
write.csv(auc_logit_WOBR,"auc_logit_WOBR.csv")
write.csv(bi_logit_WOBR,"bi_logit_WOBR.csv")
write.csv(mse_BDM,"mse_BDM.csv")
write.csv(mAe_BDM,"mAe_BDM.csv")
write.csv(auc_BDM,"auc_BDM.csv")
write.csv(bi_BDM,"bi_BDM.csv")
write.csv(mse_Prob,"mse_Prob.csv")
write.csv(mAe_Prob,"mAe_Prob.csv")
write.csv(auc_Prob,"auc_Prob.csv")
write.csv(bi_Prob,"bi_Prob.csv")
write.csv(ACC_LASSO_C,"ACC_LASSO_C.csv")
write.csv(FP_LASSO_C,"FP_LASSO_C.csv")
write.csv(FN_LASSO_C,"FN_LASSO_C.csv")
write.csv(PREC_LASSO_C,"PREC_LASSO_C.csv")
write.csv(ACC_LASSO_W,"ACC_LASSO_W.csv")
write.csv(FP_LASSO_W,"FP_LASSO_W.csv")
write.csv(FN_LASSO_W,"FN_LASSO_W.csv")
write.csv(PREC_LASSO_W,"PREC_LASSO_W.csv")
write.csv(ACC_LASSO_WO,"ACC_LASSO_WO.csv")
write.csv(FP_LASSO_WO,"FP_LASSO_WO.csv")
write.csv(FN_LASSO_WO,"FN_LASSO_WO.csv")
write.csv(PREC_LASSO_WO,"PREC_LASSO_WO.csv")
write.csv(ACC_LASSO_B,"ACC_LASSO_B.csv")
write.csv(FP_LASSO_B,"FP_LASSO_B.csv")
write.csv(FN_LASSO_B,"FN_LASSO_B.csv")
write.csv(PREC_LASSO_B,"PREC_LASSO_B.csv")
write.csv(ACC_LASSO_BR,"ACC_LASSO_BR.csv")
write.csv(FP_LASSO_BR,"FP_LASSO_BR.csv")
write.csv(FN_LASSO_BR,"FN_LASSO_BR.csv")
write.csv(PREC_LASSO_BR,"PREC_LASSO_BR.csv")
write.csv(ACC_LASSO_WB,"ACC_LASSO_WB.csv")
write.csv(FP_LASSO_WB,"FP_LASSO_WB.csv")
write.csv(FN_LASSO_WB,"FN_LASSO_WB.csv")
write.csv(PREC_LASSO_WB,"PREC_LASSO_WB.csv")
write.csv(ACC_LASSO_WOB,"ACC_LASSO_WOB.csv")
write.csv(FP_LASSO_WOB,"FP_LASSO_WOB.csv")
write.csv(FN_LASSO_WOB,"FN_LASSO_WOB.csv")
write.csv(PREC_LASSO_WOB,"PREC_LASSO_WOB.csv")
write.csv(ACC_LASSO_WOBR,"ACC_LASSO_WOBR.csv")
write.csv(FP_LASSO_WOBR,"FP_LASSO_WOBR.csv")
write.csv(FN_LASSO_WOBR,"FN_LASSO_WOBR.csv")
write.csv(PREC_LASSO_WOBR,"PREC_LASSO_WOBR.csv")
write.csv(ACC_RF_C,"ACC_RF_C.csv")
write.csv(FP_RF_C,"FP_RF_C.csv")
write.csv(FN_RF_C,"FN_RF_C.csv")
write.csv(PREC_RF_C,"PREC_RF_C.csv")
write.csv(ACC_RF_W,"ACC_RF_W.csv")
write.csv(FP_RF_W,"FP_RF_W.csv")
write.csv(FN_RF_W,"FN_RF_W.csv")
write.csv(PREC_RF_W,"PREC_RF_W.csv")
write.csv(ACC_RF_WO,"ACC_RF_WO.csv")
write.csv(FP_RF_WO,"FP_RF_WO.csv")
write.csv(FN_RF_WO,"FN_RF_WO.csv")
write.csv(PREC_RF_WO,"PREC_RF_WO.csv")
write.csv(ACC_RF_B,"ACC_RF_B.csv")
write.csv(FP_RF_B,"FP_RF_B.csv")
write.csv(FN_RF_B,"FN_RF_B.csv")
write.csv(PREC_RF_B,"PREC_RF_B.csv")
write.csv(ACC_RF_BR,"ACC_RF_BR.csv")
write.csv(FP_RF_BR,"FP_RF_BR.csv")
write.csv(FN_RF_BR,"FN_RF_BR.csv")
write.csv(PREC_RF_BR,"PREC_RF_BR.csv")
write.csv(ACC_RF_WB,"ACC_RF_WB.csv")
write.csv(FP_RF_WB,"FP_RF_WB.csv")
write.csv(FN_RF_WB,"FN_RF_WB.csv")
write.csv(PREC_RF_WB,"PREC_RF_WB.csv")
write.csv(ACC_RF_WOB,"ACC_RF_WOB.csv")
write.csv(FP_RF_WOB,"FP_RF_WOB.csv")
write.csv(FN_RF_WOB,"FN_RF_WOB.csv")
write.csv(PREC_RF_WOB,"PREC_RF_WOB.csv")
write.csv(ACC_RF_WOBR,"ACC_RF_WOBR.csv")
write.csv(FP_RF_WOBR,"FP_RF_WOBR.csv")
write.csv(FN_RF_WOBR,"FN_RF_WOBR.csv")
write.csv(PREC_RF_WOBR,"PREC_RF_WOBR.csv")
write.csv(ACC_logit_C,"ACC_logit_C.csv")
write.csv(FP_logit_C,"FP_logit_C.csv")
write.csv(FN_logit_C,"FN_logit_C.csv")
write.csv(PREC_logit_C,"PREC_logit_C.csv")
write.csv(ACC_logit_W,"ACC_logit_W.csv")
write.csv(FP_logit_W,"FP_logit_W.csv")
write.csv(FN_logit_W,"FN_logit_W.csv")
write.csv(PREC_logit_W,"PREC_logit_W.csv")
write.csv(ACC_logit_WO,"ACC_logit_WO.csv")
write.csv(FP_logit_WO,"FP_logit_WO.csv")
write.csv(FN_logit_WO,"FN_logit_WO.csv")
write.csv(PREC_logit_WO,"PREC_logit_WO.csv")
write.csv(ACC_logit_B,"ACC_logit_B.csv")
write.csv(FP_logit_B,"FP_logit_B.csv")
write.csv(FN_logit_B,"FN_logit_B.csv")
write.csv(PREC_logit_B,"PREC_logit_B.csv")
write.csv(ACC_logit_BR,"ACC_logit_BR.csv")
write.csv(FP_logit_BR,"FP_logit_BR.csv")
write.csv(FN_logit_BR,"FN_logit_BR.csv")
write.csv(PREC_logit_BR,"PREC_logit_BR.csv")
write.csv(ACC_logit_WB,"ACC_logit_WB.csv")
write.csv(FP_logit_WB,"FP_logit_WB.csv")
write.csv(FN_logit_WB,"FN_logit_WB.csv")
write.csv(PREC_logit_WB,"PREC_logit_WB.csv")
write.csv(ACC_logit_WOB,"ACC_logit_WOB.csv")
write.csv(FP_logit_WOB,"FP_logit_WOB.csv")
write.csv(FN_logit_WOB,"FN_logit_WOB.csv")
write.csv(PREC_logit_WOB,"PREC_logit_WOB.csv")
write.csv(ACC_logit_WOBR,"ACC_logit_WOBR.csv")
write.csv(FP_logit_WOBR,"FP_logit_WOBR.csv")
write.csv(FN_logit_WOBR,"FN_logit_WOBR.csv")
write.csv(PREC_logit_WOBR,"PREC_logit_WOBR.csv")
write.csv(ACC_BDM,"ACC_BDM.csv")
write.csv(FP_BDM,"FP_BDM.csv")
write.csv(FN_BDM,"FN_BDM.csv")
write.csv(PREC_BDM,"PREC_BDM.csv")
write.csv(ACC_Prob,"ACC_Prob.csv")
write.csv(FP_Prob,"FP_Prob.csv")
write.csv(FN_Prob,"FN_Prob.csv")
write.csv(PREC_Prob,"PREC_Prob.csv")
write.csv(mse_BDM_GoS,"mse_BDM_GoS.csv")
write.csv(mAe_BDM_GoS,"mAe_BDM_GoS.csv")
write.csv(auc_BDM_GoS,"auc_BDM_GoS.csv")
write.csv(bi_BDM_GoS,"bi_BDM_GoS.csv")
write.csv(ACC_BDM_GoS,"ACC_BDM_GoS.csv")
write.csv(FP_BDM_GoS,"FP_BDM_GoS.csv")
write.csv(FN_BDM_GoS,"FN_BDM_GoS.csv")
write.csv(PREC_BDM_GoS,"PREC_BDM_GoS.csv")

write.csv(MSE_average_over_50_runs,"MSE_average_over_50_runs.csv")
write.csv(MAE_average_over_50_runs,"MAE_average_over_50_runs.csv")
write.csv(AUC_average_over_50_runs,"AUC_average_over_50_runs.csv")
write.csv(Bi_Dev_average_over_50_runs,"Bi_Dev_average_over_50_runs.csv")
write.csv(Accuracy_average_over_50_runs,"Accuracy_average_over_50_runs.csv")
write.csv(False_P_average_over_50_runs,"False_P_average_over_50_runs.csv")
write.csv(False_N_average_over_50_runs,"False_N_average_over_50_runs.csv")
write.csv(Precision_average_over_50_runs,"Precision_average_over_50_runs.csv")
write.csv(SE_of_MSEs_largest_set,"SE_of_MSEs_largest_set.csv")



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


mydata_1<- subset(mydata, yes_percent <= 0.4125)
mydata_2<- subset(mydata, (yes_percent > 0.4125)&(yes_percent <= 0.5376))
mydata_3<- subset(mydata, (yes_percent > 0.5376)&(yes_percent <= 0.6100))
mydata_4<- subset(mydata, (yes_percent > 0.6100)&(yes_percent <= 0.6900))
mydata_5<- subset(mydata,yes_percent > 0.6900)


mse_LASSO_C_2<- matrix(0,50,24)
mAe_LASSO_C_2<- matrix(0,50,24)
auc_LASSO_C_2<- matrix(0,50,24)
bi_LASSO_C_2<- matrix(0,50,24)
ACC_LASSO_C <-matrix(0,50,24)
FP_LASSO_C <-matrix(0,50,24)
FN_LASSO_C <-matrix(0,50,24)
PREC_LASSO_C <-matrix(0,50,24)


mse_LASSO_W_2<- matrix(0,50,24)
mAe_LASSO_W_2<- matrix(0,50,24)
auc_LASSO_W_2<- matrix(0,50,24)
bi_LASSO_W_2<- matrix(0,50,24)
ACC_LASSO_W <-matrix(0,50,24)
FP_LASSO_W <-matrix(0,50,24)
FN_LASSO_W <-matrix(0,50,24)
PREC_LASSO_W <-matrix(0,50,24)

mse_LASSO_WO_2<- matrix(0,50,24)
mAe_LASSO_WO_2<- matrix(0,50,24)
auc_LASSO_WO_2<- matrix(0,50,24)
bi_LASSO_WO_2<- matrix(0,50,24)
ACC_LASSO_WO <-matrix(0,50,24)
FP_LASSO_WO <-matrix(0,50,24)
FN_LASSO_WO <-matrix(0,50,24)
PREC_LASSO_WO <-matrix(0,50,24)

mse_LASSO_B_2<- matrix(0,50,24)
mAe_LASSO_B_2<- matrix(0,50,24)
auc_LASSO_B_2<- matrix(0,50,24)
bi_LASSO_B_2<- matrix(0,50,24)
ACC_LASSO_B <-matrix(0,50,24)
FP_LASSO_B <-matrix(0,50,24)
FN_LASSO_B <-matrix(0,50,24)
PREC_LASSO_B <-matrix(0,50,24)

mse_LASSO_BR_2<- matrix(0,50,24)
mAe_LASSO_BR_2<- matrix(0,50,24)
auc_LASSO_BR_2<- matrix(0,50,24)
bi_LASSO_BR_2<- matrix(0,50,24)
ACC_LASSO_BR <-matrix(0,50,24)
FP_LASSO_BR <-matrix(0,50,24)
FN_LASSO_BR <-matrix(0,50,24)
PREC_LASSO_BR <-matrix(0,50,24)

mse_LASSO_WB_2<- matrix(0,50,24)
mAe_LASSO_WB_2<- matrix(0,50,24)
auc_LASSO_WB_2<- matrix(0,50,24)
bi_LASSO_WB_2<- matrix(0,50,24)
ACC_LASSO_WB <-matrix(0,50,24)
FP_LASSO_WB <-matrix(0,50,24)
FN_LASSO_WB <-matrix(0,50,24)
PREC_LASSO_WB <-matrix(0,50,24)

mse_LASSO_WOB_2<- matrix(0,50,24)
mAe_LASSO_WOB_2<- matrix(0,50,24)
auc_LASSO_WOB_2<- matrix(0,50,24)
bi_LASSO_WOB_2<- matrix(0,50,24)
ACC_LASSO_WOB <-matrix(0,50,24)
FP_LASSO_WOB <-matrix(0,50,24)
FN_LASSO_WOB <-matrix(0,50,24)
PREC_LASSO_WOB <-matrix(0,50,24)

mse_LASSO_WOBR_2<- matrix(0,50,24)
mAe_LASSO_WOBR_2<- matrix(0,50,24)
auc_LASSO_WOBR_2<- matrix(0,50,24)
bi_LASSO_WOBR_2<- matrix(0,50,24)
ACC_LASSO_WOBR <-matrix(0,50,24)
FP_LASSO_WOBR <-matrix(0,50,24)
FN_LASSO_WOBR <-matrix(0,50,24)
PREC_LASSO_WOBR <-matrix(0,50,24)

mse_RF_C_2<- matrix(0,50,24)
mAe_RF_C_2<- matrix(0,50,24)
auc_RF_C_2<- matrix(0,50,24)
bi_RF_C_2<- matrix(0,50,24)
ACC_RF_C <-matrix(0,50,24)
FP_RF_C <-matrix(0,50,24)
FN_RF_C <-matrix(0,50,24)
PREC_RF_C <-matrix(0,50,24)

mse_RF_W_2<- matrix(0,50,24)
mAe_RF_W_2<- matrix(0,50,24)
auc_RF_W_2<- matrix(0,50,24)
bi_RF_W_2<- matrix(0,50,24)
ACC_RF_W <-matrix(0,50,24)
FP_RF_W <-matrix(0,50,24)
FN_RF_W <-matrix(0,50,24)
PREC_RF_W <-matrix(0,50,24)

mse_RF_WO_2<- matrix(0,50,24)
mAe_RF_WO_2<- matrix(0,50,24)
auc_RF_WO_2<- matrix(0,50,24)
bi_RF_WO_2<- matrix(0,50,24)
ACC_RF_WO <-matrix(0,50,24)
FP_RF_WO <-matrix(0,50,24)
FN_RF_WO <-matrix(0,50,24)
PREC_RF_WO <-matrix(0,50,24)

mse_RF_B_2<- matrix(0,50,24)
mAe_RF_B_2<- matrix(0,50,24)
auc_RF_B_2<- matrix(0,50,24)
bi_RF_B_2<- matrix(0,50,24)
ACC_RF_B <-matrix(0,50,24)
FP_RF_B <-matrix(0,50,24)
FN_RF_B <-matrix(0,50,24)
PREC_RF_B <-matrix(0,50,24)

mse_RF_BR_2<- matrix(0,50,24)
mAe_RF_BR_2<- matrix(0,50,24)
auc_RF_BR_2<- matrix(0,50,24)
bi_RF_BR_2<- matrix(0,50,24)
ACC_RF_BR <-matrix(0,50,24)
FP_RF_BR <-matrix(0,50,24)
FN_RF_BR <-matrix(0,50,24)
PREC_RF_BR <-matrix(0,50,24)

mse_RF_WB_2<- matrix(0,50,24)
mAe_RF_WB_2<- matrix(0,50,24)
auc_RF_WB_2<- matrix(0,50,24)
bi_RF_WB_2<- matrix(0,50,24)
ACC_RF_WB <-matrix(0,50,24)
FP_RF_WB <-matrix(0,50,24)
FN_RF_WB <-matrix(0,50,24)
PREC_RF_WB <-matrix(0,50,24)

mse_RF_WOB_2<- matrix(0,50,24)
mAe_RF_WOB_2<- matrix(0,50,24)
auc_RF_WOB_2<- matrix(0,50,24)
bi_RF_WOB_2<- matrix(0,50,24)
ACC_RF_WOB <-matrix(0,50,24)
FP_RF_WOB <-matrix(0,50,24)
FN_RF_WOB <-matrix(0,50,24)
PREC_RF_WOB <-matrix(0,50,24)

mse_RF_WOBR_2<- matrix(0,50,24)
mAe_RF_WOBR_2<- matrix(0,50,24)
auc_RF_WOBR_2<- matrix(0,50,24)
bi_RF_WOBR_2<- matrix(0,50,24)
ACC_RF_WOBR <-matrix(0,50,24)
FP_RF_WOBR <-matrix(0,50,24)
FN_RF_WOBR <-matrix(0,50,24)
PREC_RF_WOBR <-matrix(0,50,24)

mse_logit_C_2<- matrix(0,50,24)
mAe_logit_C_2<- matrix(0,50,24)
auc_logit_C_2<- matrix(0,50,24)
bi_logit_C_2<- matrix(0,50,24)
ACC_logit_C <-matrix(0,50,24)
FP_logit_C <-matrix(0,50,24)
FN_logit_C <-matrix(0,50,24)
PREC_logit_C <-matrix(0,50,24)

mse_logit_W_2<- matrix(0,50,24)
mAe_logit_W_2<- matrix(0,50,24)
auc_logit_W_2<- matrix(0,50,24)
bi_logit_W_2<- matrix(0,50,24)
ACC_logit_W <-matrix(0,50,24)
FP_logit_W <-matrix(0,50,24)
FN_logit_W <-matrix(0,50,24)
PREC_logit_W <-matrix(0,50,24)

mse_logit_WO_2<- matrix(0,50,24)
mAe_logit_WO_2<- matrix(0,50,24)
auc_logit_WO_2<- matrix(0,50,24)
bi_logit_WO_2<- matrix(0,50,24)
ACC_logit_WO <-matrix(0,50,24)
FP_logit_WO <-matrix(0,50,24)
FN_logit_WO <-matrix(0,50,24)
PREC_logit_WO <-matrix(0,50,24)

mse_logit_B_2<- matrix(0,50,24)
mAe_logit_B_2<- matrix(0,50,24)
auc_logit_B_2<- matrix(0,50,24)
bi_logit_B_2<- matrix(0,50,24)
ACC_logit_B <-matrix(0,50,24)
FP_logit_B <-matrix(0,50,24)
FN_logit_B <-matrix(0,50,24)
PREC_logit_B <-matrix(0,50,24)

mse_logit_BR_2<- matrix(0,50,24)
mAe_logit_BR_2<- matrix(0,50,24)
auc_logit_BR_2<- matrix(0,50,24)
bi_logit_BR_2<- matrix(0,50,24)
ACC_logit_BR <-matrix(0,50,24)
FP_logit_BR <-matrix(0,50,24)
FN_logit_BR <-matrix(0,50,24)
PREC_logit_BR <-matrix(0,50,24)

mse_logit_WB_2<- matrix(0,50,24)
mAe_logit_WB_2<- matrix(0,50,24)
auc_logit_WB_2<- matrix(0,50,24)
bi_logit_WB_2<- matrix(0,50,24)
ACC_logit_WB <-matrix(0,50,24)
FP_logit_WB <-matrix(0,50,24)
FN_logit_WB <-matrix(0,50,24)
PREC_logit_WB <-matrix(0,50,24)

mse_logit_WOB_2<- matrix(0,50,24)
mAe_logit_WOB_2<- matrix(0,50,24)
auc_logit_WOB_2<- matrix(0,50,24)
bi_logit_WOB_2<- matrix(0,50,24)
ACC_logit_WOB <-matrix(0,50,24)
FP_logit_WOB <-matrix(0,50,24)
FN_logit_WOB <-matrix(0,50,24)
PREC_logit_WOB <-matrix(0,50,24)

mse_logit_WOBR_2<- matrix(0,50,24)
mAe_logit_WOBR_2<- matrix(0,50,24)
auc_logit_WOBR_2<- matrix(0,50,24)
bi_logit_WOBR_2<- matrix(0,50,24)
ACC_logit_WOBR <-matrix(0,50,24)
FP_logit_WOBR <-matrix(0,50,24)
FN_logit_WOBR <-matrix(0,50,24)
PREC_logit_WOBR <-matrix(0,50,24)

mse_BDM_2<- matrix(0,50,24)
mAe_BDM_2<- matrix(0,50,24) 
auc_BDM_2<- matrix(0,50,24) 
bi_BDM_2<- matrix(0,50,24)
ACC_BDM <-matrix(0,50,24)
FP_BDM <-matrix(0,50,24)
FN_BDM <-matrix(0,50,24)
PREC_BDM <-matrix(0,50,24)

mse_Prob <- matrix(0,50,24)
mAe_Prob <- matrix(0,50,24)
auc_Prob <- matrix(0,50,24)
bi_Prob <- matrix(0,50,24)
ACC_Prob <-matrix(0,50,24)
FP_Prob <-matrix(0,50,24)
FN_Prob <-matrix(0,50,24)
PREC_Prob <-matrix(0,50,24)


mse_BDM_GoS <- matrix(0,50,24)
mAe_BDM_GoS <- matrix(0,50,24)
auc_BDM_GoS <- matrix(0,50,24)
bi_BDM_GoS <- matrix(0,50,24)
ACC_BDM_GoS <-matrix(0,50,24)
FP_BDM_GoS <-matrix(0,50,24)
FN_BDM_GoS <-matrix(0,50,24)
PREC_BDM_GoS <-matrix(0,50,24)



#train/test sample 

for (i in 1:50) {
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
  
  
  ##Repeat the same procedure for the test set (the fraction & ranks are caculated based on both the training & the test set for the test.) 
  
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
  
  
  #Prob(Buy)
  
  test_q.data = test.data  
  test_q.data$predicted = q_yes_val_buy 
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_Prob[i,24] = mean((y-pred)^2)
  mAe_Prob[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_Prob[i,24] = pROC::auc(roc_obj)
  bi_Prob[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_Prob[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_Prob[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_Prob[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_Prob[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #BDM_GoS
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  
  train_g.data = subset(train.data, train.data$wtp != train.data$price)
  train_g.data$predicted1 = ifelse(train_g.data$wtp > train_g.data$price, 1, 0)
  train_g.data$true = ifelse(train_g.data$response_buy == train_g.data$predicted1, 1, 0)
  bdm_true = mean(train_g.data$true)
  bdm_false = 1 - bdm_true
  
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, bdm_true, 0)
  test_q.data$predicted2 = ifelse(test_q.data$wtp < test_q.data$price, bdm_false, 0)  
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted3 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2 + test_q.data$predicted3
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  
  mse_BDM_GoS[i,24] = mean((y-pred)^2)
  mAe_BDM_GoS[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM_GoS[i,24] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM_GoS[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_BDM_GoS[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM_GoS[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM_GoS[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM_GoS[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #BDM
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_BDM_2[i,24] = mean((y-pred)^2)
  mAe_BDM_2[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM_2[i,24] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_BDM[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  
  #LASSO(C)
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_1 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_1 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_C_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_C_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_C_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_C_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_C[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_C[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_C[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_C[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  
  
  
  #LASSO(W)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_2 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_2 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_W_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_W_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_W_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_W_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  ACC_LASSO_W[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_W[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_W[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_W[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  
  #LASSO(WO)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_3 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_3 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WO_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WO_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WO_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WO_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WO[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WO[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WO[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WO[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  
  #LASSO(B)	
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_4 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_4 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_B_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_B_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_B_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_B_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_B[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_B[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_B[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_B[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  
  #LASSO(BR)	
  
  x=model.matrix (response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_5 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_5 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_BR_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_BR_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_BR_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_BR_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_BR[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_BR[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_BR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_BR[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WB)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_6 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_6 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WB_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WB_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WB_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WB_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WB[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WB[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WB[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WOB)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_7 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_7 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOB_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOB_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOB_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WOB_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WOB[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOB[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOB[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  
  #LASSO(WOBR)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_8 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_8 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOBR_2[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOBR_2[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOBR_2[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WOBR_2[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WOBR[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOBR[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOBR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOBR[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #RF(C)
  
  rfx1 = subset(train.data, select = c(item_id,price,price2,price3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  mtry1 <- tuneRF(rfx1,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m1 <- mtry1[mtry1[, 2] == min(mtry1[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f,data=train.data, mtry=best.m1, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_C_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_C_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_C_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_C_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_C[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_C[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_C[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_C[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(W)	
  
  rfx2 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,price,price2,price3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  mtry2 <- tuneRF(rfx2,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m2 <- mtry2[mtry2[, 2] == min(mtry2[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f,data=train.data, mtry=best.m2, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_W_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_W_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_W_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_W_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_W[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_W[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_W[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_W[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WO)	
  
  rfx3 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WO_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WO_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WO_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_WO_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WO[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WO[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WO[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WO[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(B) 
  
  rfx4 = subset(train.data, select = c(item_id,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  
  mtry4 <- tuneRF(rfx4,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m4 <- mtry4[mtry4[, 2] == min(mtry4[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,data=train.data, mtry=best.m4, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_B_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_B_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_B_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_B_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_B[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_B[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_B[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_B[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(BR)	
  
  rfx5 = subset(train.data, select = c(item_id,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,item_rt_mean,item_rt_std,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry5 <- tuneRF(rfx5,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m5 <- mtry5[mtry5[, 2] == min(mtry5[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m5, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_BR_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_BR_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_BR_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_BR_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_BR[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_BR[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_BR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_BR[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(WB)
  
  rfx6 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  
  mtry6 <- tuneRF(rfx6,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m6 <- mtry6[mtry6[, 2] == min(mtry6[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,data=train.data, mtry=best.m6, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WB_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_B_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WB_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_WB_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WB[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WB[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WB[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WOB)	
  
  rfx7 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20))
  
  mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOB_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOB_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOB_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_WOB_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WOB[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOB[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOB[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WOBR)	
  
  rfx8 = subset(train.data, select = c(item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,item_rt_mean,item_rt_std,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry8 <- tuneRF(rfx8,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m8 <- mtry8[mtry8[, 2] == min(mtry8[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m8, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOBR_2[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOBR_2[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOBR_2[i,24] = pROC::auc(roc_obj)     
  bi_RF_WOBR_2[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WOBR[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOBR[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOBR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOBR[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #logit(C)
  
  model <- glm(response_buy~price2+price3+price*item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_C_2[i,24] = mean((y-pred)^2)
  mAe_logit_C_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_C_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_C_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_C[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_C[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_C[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_C[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  #logit(W)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_W_2[i,24] = mean((y-pred)^2)
  mAe_logit_W_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_W_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_W_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_W[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_W[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_W[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_W[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  
  #logit(WO)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WO_2[i,24] = mean((y-pred)^2)
  mAe_logit_WO_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WO_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WO_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WO[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WO[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WO[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WO[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(B)
  
  model <- glm(response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_B_2[i,24] = mean((y-pred)^2)
  mAe_logit_B_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_B_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_B_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_B[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_B[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_B[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_B[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(BR)
  
  model <- glm(response_buy~price2+price3+price*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_BR_2[i,24] = mean((y-pred)^2)
  mAe_logit_BR_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_BR_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_BR_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_BR[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_BR[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_BR[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_BR[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  #logit(WB)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WB_2[i,24] = mean((y-pred)^2)
  mAe_logit_WB_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WB_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WB_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WB[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WB[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WB[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WB[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  
  #logit(WOB)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOB_2[i,24] = mean((y-pred)^2)
  mAe_logit_WOB_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOB_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOB_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WOB[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOB[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOB[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOB[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  
  #logit(WOBR)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:item_id.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOBR_2[i,24] = mean((y-pred)^2)
  mAe_logit_WOBR_2[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOBR_2[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOBR_2[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WOBR[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOBR[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOBR[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOBR[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
}


# Create summary tables of all the models averaging over 50 runs 

MSE_average_over_50_runs <-matrix(0,24,27)
MAE_average_over_50_runs <-matrix(0,24,27)
AUC_average_over_50_runs <-matrix(0,24,27)
Bi_Dev_average_over_50_runs <-matrix(0,24,27)
Accuracy_average_over_50_runs <-matrix(0,24,27)
False_P_average_over_50_runs <-matrix(0,24,27)
False_N_average_over_50_runs <-matrix(0,24,27)
Precision_average_over_50_runs <-matrix(0,24,27)
SE_of_MSEs_largest_set <-matrix(0,24,27)

colnames(MSE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(MAE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(AUC_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Bi_Dev_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Accuracy_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(False_P_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(False_N_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Precision_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(SE_of_MSEs_largest_set) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")


MSE_average_over_50_runs[,1]<-colMeans(mse_BDM_2)
MSE_average_over_50_runs[,2]<-colMeans(mse_BDM_GoS)
MSE_average_over_50_runs[,3]<-colMeans(mse_Prob)
MSE_average_over_50_runs[,4]<-colMeans(mse_logit_C_2)
MSE_average_over_50_runs[,5]<-colMeans(mse_logit_W_2)
MSE_average_over_50_runs[,6]<-colMeans(mse_logit_WO_2)
MSE_average_over_50_runs[,7]<-colMeans(mse_logit_B_2)
MSE_average_over_50_runs[,8]<-colMeans(mse_logit_BR_2)
MSE_average_over_50_runs[,9]<-colMeans(mse_logit_WB_2)
MSE_average_over_50_runs[,10]<-colMeans(mse_logit_WOB_2)
MSE_average_over_50_runs[,11]<-colMeans(mse_logit_WOBR_2)
MSE_average_over_50_runs[,12]<-colMeans(mse_LASSO_C_2)
MSE_average_over_50_runs[,13]<-colMeans(mse_LASSO_W_2)
MSE_average_over_50_runs[,14]<-colMeans(mse_LASSO_WO_2)
MSE_average_over_50_runs[,15]<-colMeans(mse_LASSO_B_2)
MSE_average_over_50_runs[,16]<-colMeans(mse_LASSO_BR_2)
MSE_average_over_50_runs[,17]<-colMeans(mse_LASSO_WB_2)
MSE_average_over_50_runs[,18]<-colMeans(mse_LASSO_WOB_2)
MSE_average_over_50_runs[,19]<-colMeans(mse_LASSO_WOBR_2)
MSE_average_over_50_runs[,20]<-colMeans(mse_RF_C_2)
MSE_average_over_50_runs[,21]<-colMeans(mse_RF_W_2)
MSE_average_over_50_runs[,22]<-colMeans(mse_RF_WO_2)
MSE_average_over_50_runs[,23]<-colMeans(mse_RF_B_2)
MSE_average_over_50_runs[,24]<-colMeans(mse_RF_BR_2)
MSE_average_over_50_runs[,25]<-colMeans(mse_RF_WB_2)
MSE_average_over_50_runs[,26]<-colMeans(mse_RF_WOB_2)
MSE_average_over_50_runs[,27]<-colMeans(mse_RF_WOBR_2)


SE_of_MSEs_largest_set[,1]<-std.error(mse_BDM_2)
SE_of_MSEs_largest_set[,2]<-std.error(mse_BDM_GoS)
SE_of_MSEs_largest_set[,3]<-std.error(mse_Prob)
SE_of_MSEs_largest_set[,4]<-std.error(mse_logit_C_2)
SE_of_MSEs_largest_set[,5]<-std.error(mse_logit_W_2)
SE_of_MSEs_largest_set[,6]<-std.error(mse_logit_WO_2)
SE_of_MSEs_largest_set[,7]<-std.error(mse_logit_B_2)
SE_of_MSEs_largest_set[,8]<-std.error(mse_logit_BR_2)
SE_of_MSEs_largest_set[,9]<-std.error(mse_logit_WB_2)
SE_of_MSEs_largest_set[,10]<-std.error(mse_logit_WOB_2)
SE_of_MSEs_largest_set[,11]<-std.error(mse_logit_WOBR_2)
SE_of_MSEs_largest_set[,12]<-std.error(mse_LASSO_C_2)
SE_of_MSEs_largest_set[,13]<-std.error(mse_LASSO_W_2)
SE_of_MSEs_largest_set[,14]<-std.error(mse_LASSO_WO_2)
SE_of_MSEs_largest_set[,15]<-std.error(mse_LASSO_B_2)
SE_of_MSEs_largest_set[,16]<-std.error(mse_LASSO_BR_2)
SE_of_MSEs_largest_set[,17]<-std.error(mse_LASSO_WB_2)
SE_of_MSEs_largest_set[,18]<-std.error(mse_LASSO_WOB_2)
SE_of_MSEs_largest_set[,19]<-std.error(mse_LASSO_WOBR_2)
SE_of_MSEs_largest_set[,20]<-std.error(mse_RF_C_2)
SE_of_MSEs_largest_set[,21]<-std.error(mse_RF_W_2)
SE_of_MSEs_largest_set[,22]<-std.error(mse_RF_WO_2)
SE_of_MSEs_largest_set[,23]<-std.error(mse_RF_B_2)
SE_of_MSEs_largest_set[,24]<-std.error(mse_RF_BR_2)
SE_of_MSEs_largest_set[,25]<-std.error(mse_RF_WB_2)
SE_of_MSEs_largest_set[,26]<-std.error(mse_RF_WOB_2)
SE_of_MSEs_largest_set[,27]<-std.error(mse_RF_WOBR_2)



MAE_average_over_50_runs[,1]<-colMeans(mAe_BDM_2)
MAE_average_over_50_runs[,2]<-colMeans(mAe_BDM_GoS)
MAE_average_over_50_runs[,3]<-colMeans(mAe_Prob)
MAE_average_over_50_runs[,4]<-colMeans(mAe_logit_C_2)
MAE_average_over_50_runs[,5]<-colMeans(mAe_logit_W_2)
MAE_average_over_50_runs[,6]<-colMeans(mAe_logit_WO_2)
MAE_average_over_50_runs[,7]<-colMeans(mAe_logit_B_2)
MAE_average_over_50_runs[,8]<-colMeans(mAe_logit_BR_2)
MAE_average_over_50_runs[,9]<-colMeans(mAe_logit_WB_2)
MAE_average_over_50_runs[,10]<-colMeans(mAe_logit_WOB_2)
MAE_average_over_50_runs[,11]<-colMeans(mAe_logit_WOBR_2)
MAE_average_over_50_runs[,12]<-colMeans(mAe_LASSO_C_2)
MAE_average_over_50_runs[,13]<-colMeans(mAe_LASSO_W_2)
MAE_average_over_50_runs[,14]<-colMeans(mAe_LASSO_WO_2)
MAE_average_over_50_runs[,15]<-colMeans(mAe_LASSO_B_2)
MAE_average_over_50_runs[,16]<-colMeans(mAe_LASSO_BR_2)
MAE_average_over_50_runs[,17]<-colMeans(mAe_LASSO_WB_2)
MAE_average_over_50_runs[,18]<-colMeans(mAe_LASSO_WOB_2)
MAE_average_over_50_runs[,19]<-colMeans(mAe_LASSO_WOBR_2)
MAE_average_over_50_runs[,20]<-colMeans(mAe_RF_C_2)
MAE_average_over_50_runs[,21]<-colMeans(mAe_RF_W_2)
MAE_average_over_50_runs[,22]<-colMeans(mAe_RF_WO_2)
MAE_average_over_50_runs[,23]<-colMeans(mAe_RF_B_2)
MAE_average_over_50_runs[,24]<-colMeans(mAe_RF_BR_2)
MAE_average_over_50_runs[,25]<-colMeans(mAe_RF_WB_2)
MAE_average_over_50_runs[,26]<-colMeans(mAe_RF_WOB_2)
MAE_average_over_50_runs[,27]<-colMeans(mAe_RF_WOBR_2)

AUC_average_over_50_runs[,1]<-colMeans(auc_BDM_2)
AUC_average_over_50_runs[,2]<-colMeans(auc_BDM_GoS)
AUC_average_over_50_runs[,3]<-colMeans(auc_Prob)
AUC_average_over_50_runs[,4]<-colMeans(auc_logit_C_2)
AUC_average_over_50_runs[,5]<-colMeans(auc_logit_W_2)
AUC_average_over_50_runs[,6]<-colMeans(auc_logit_WO_2)
AUC_average_over_50_runs[,7]<-colMeans(auc_logit_B_2)
AUC_average_over_50_runs[,8]<-colMeans(auc_logit_BR_2)
AUC_average_over_50_runs[,9]<-colMeans(auc_logit_WB_2)
AUC_average_over_50_runs[,10]<-colMeans(auc_logit_WOB_2)
AUC_average_over_50_runs[,11]<-colMeans(auc_logit_WOBR_2)
AUC_average_over_50_runs[,12]<-colMeans(auc_LASSO_C_2)
AUC_average_over_50_runs[,13]<-colMeans(auc_LASSO_W_2)
AUC_average_over_50_runs[,14]<-colMeans(auc_LASSO_WO_2)
AUC_average_over_50_runs[,15]<-colMeans(auc_LASSO_B_2)
AUC_average_over_50_runs[,16]<-colMeans(auc_LASSO_BR_2)
AUC_average_over_50_runs[,17]<-colMeans(auc_LASSO_WB_2)
AUC_average_over_50_runs[,18]<-colMeans(auc_LASSO_WOB_2)
AUC_average_over_50_runs[,19]<-colMeans(auc_LASSO_WOBR_2)
AUC_average_over_50_runs[,20]<-colMeans(auc_RF_C_2)
AUC_average_over_50_runs[,21]<-colMeans(auc_RF_W_2)
AUC_average_over_50_runs[,22]<-colMeans(auc_RF_WO_2)
AUC_average_over_50_runs[,23]<-colMeans(auc_RF_B_2)
AUC_average_over_50_runs[,24]<-colMeans(auc_RF_BR_2)
AUC_average_over_50_runs[,25]<-colMeans(auc_RF_WB_2)
AUC_average_over_50_runs[,26]<-colMeans(auc_RF_WOB_2)
AUC_average_over_50_runs[,27]<-colMeans(auc_RF_WOBR_2)

Bi_Dev_average_over_50_runs[,1]<-colMeans(bi_BDM_2)
Bi_Dev_average_over_50_runs[,2]<-colMeans(bi_BDM_GoS)
Bi_Dev_average_over_50_runs[,3]<-colMeans(bi_Prob)
Bi_Dev_average_over_50_runs[,4]<-colMeans(bi_logit_C_2)
Bi_Dev_average_over_50_runs[,5]<-colMeans(bi_logit_W_2)
Bi_Dev_average_over_50_runs[,6]<-colMeans(bi_logit_WO_2)
Bi_Dev_average_over_50_runs[,7]<-colMeans(bi_logit_B_2)
Bi_Dev_average_over_50_runs[,8]<-colMeans(bi_logit_BR_2)
Bi_Dev_average_over_50_runs[,9]<-colMeans(bi_logit_WB_2)
Bi_Dev_average_over_50_runs[,10]<-colMeans(bi_logit_WOB_2)
Bi_Dev_average_over_50_runs[,11]<-colMeans(bi_logit_WOBR_2)
Bi_Dev_average_over_50_runs[,12]<-colMeans(bi_LASSO_C_2)
Bi_Dev_average_over_50_runs[,13]<-colMeans(bi_LASSO_W_2)
Bi_Dev_average_over_50_runs[,14]<-colMeans(bi_LASSO_WO_2)
Bi_Dev_average_over_50_runs[,15]<-colMeans(bi_LASSO_B_2)
Bi_Dev_average_over_50_runs[,16]<-colMeans(bi_LASSO_BR_2)
Bi_Dev_average_over_50_runs[,17]<-colMeans(bi_LASSO_WB_2)
Bi_Dev_average_over_50_runs[,18]<-colMeans(bi_LASSO_WOB_2)
Bi_Dev_average_over_50_runs[,19]<-colMeans(bi_LASSO_WOBR_2)
Bi_Dev_average_over_50_runs[,20]<-colMeans(bi_RF_C_2)
Bi_Dev_average_over_50_runs[,21]<-colMeans(bi_RF_W_2)
Bi_Dev_average_over_50_runs[,22]<-colMeans(bi_RF_WO_2)
Bi_Dev_average_over_50_runs[,23]<-colMeans(bi_RF_B_2)
Bi_Dev_average_over_50_runs[,24]<-colMeans(bi_RF_BR_2)
Bi_Dev_average_over_50_runs[,25]<-colMeans(bi_RF_WB_2)
Bi_Dev_average_over_50_runs[,26]<-colMeans(bi_RF_WOB_2)
Bi_Dev_average_over_50_runs[,27]<-colMeans(bi_RF_WOBR_2)

Accuracy_average_over_50_runs[,1]<-colMeans(ACC_BDM)
Accuracy_average_over_50_runs[,2]<-colMeans(ACC_BDM_GoS)
Accuracy_average_over_50_runs[,3]<-colMeans(ACC_Prob)
Accuracy_average_over_50_runs[,4]<-colMeans(ACC_logit_C)
Accuracy_average_over_50_runs[,5]<-colMeans(ACC_logit_W)
Accuracy_average_over_50_runs[,6]<-colMeans(ACC_logit_WO)
Accuracy_average_over_50_runs[,7]<-colMeans(ACC_logit_B)
Accuracy_average_over_50_runs[,8]<-colMeans(ACC_logit_BR)
Accuracy_average_over_50_runs[,9]<-colMeans(ACC_logit_WB)
Accuracy_average_over_50_runs[,10]<-colMeans(ACC_logit_WOB)
Accuracy_average_over_50_runs[,11]<-colMeans(ACC_logit_WOBR)
Accuracy_average_over_50_runs[,12]<-colMeans(ACC_LASSO_C)
Accuracy_average_over_50_runs[,13]<-colMeans(ACC_LASSO_W)
Accuracy_average_over_50_runs[,14]<-colMeans(ACC_LASSO_WO)
Accuracy_average_over_50_runs[,15]<-colMeans(ACC_LASSO_B)
Accuracy_average_over_50_runs[,16]<-colMeans(ACC_LASSO_BR)
Accuracy_average_over_50_runs[,17]<-colMeans(ACC_LASSO_WB)
Accuracy_average_over_50_runs[,18]<-colMeans(ACC_LASSO_WOB)
Accuracy_average_over_50_runs[,19]<-colMeans(ACC_LASSO_WOBR)
Accuracy_average_over_50_runs[,20]<-colMeans(ACC_RF_C)
Accuracy_average_over_50_runs[,21]<-colMeans(ACC_RF_W)
Accuracy_average_over_50_runs[,22]<-colMeans(ACC_RF_WO)
Accuracy_average_over_50_runs[,23]<-colMeans(ACC_RF_B)
Accuracy_average_over_50_runs[,24]<-colMeans(ACC_RF_BR)
Accuracy_average_over_50_runs[,25]<-colMeans(ACC_RF_WB)
Accuracy_average_over_50_runs[,26]<-colMeans(ACC_RF_WOB)
Accuracy_average_over_50_runs[,27]<-colMeans(ACC_RF_WOBR)


False_P_average_over_50_runs[,1]<-colMeans(FP_BDM)
False_P_average_over_50_runs[,2]<-colMeans(FP_BDM_GoS)
False_P_average_over_50_runs[,3]<-colMeans(FP_Prob)
False_P_average_over_50_runs[,4]<-colMeans(FP_logit_C)
False_P_average_over_50_runs[,5]<-colMeans(FP_logit_W)
False_P_average_over_50_runs[,6]<-colMeans(FP_logit_WO)
False_P_average_over_50_runs[,7]<-colMeans(FP_logit_B)
False_P_average_over_50_runs[,8]<-colMeans(FP_logit_BR)
False_P_average_over_50_runs[,9]<-colMeans(FP_logit_WB)
False_P_average_over_50_runs[,10]<-colMeans(FP_logit_WOB)
False_P_average_over_50_runs[,11]<-colMeans(FP_logit_WOBR)
False_P_average_over_50_runs[,12]<-colMeans(FP_LASSO_C)
False_P_average_over_50_runs[,13]<-colMeans(FP_LASSO_W)
False_P_average_over_50_runs[,14]<-colMeans(FP_LASSO_WO)
False_P_average_over_50_runs[,15]<-colMeans(FP_LASSO_B)
False_P_average_over_50_runs[,16]<-colMeans(FP_LASSO_BR)
False_P_average_over_50_runs[,17]<-colMeans(FP_LASSO_WB)
False_P_average_over_50_runs[,18]<-colMeans(FP_LASSO_WOB)
False_P_average_over_50_runs[,19]<-colMeans(FP_LASSO_WOBR)
False_P_average_over_50_runs[,20]<-colMeans(FP_RF_C)
False_P_average_over_50_runs[,21]<-colMeans(FP_RF_W)
False_P_average_over_50_runs[,22]<-colMeans(FP_RF_WO)
False_P_average_over_50_runs[,23]<-colMeans(FP_RF_B)
False_P_average_over_50_runs[,24]<-colMeans(FP_RF_BR)
False_P_average_over_50_runs[,25]<-colMeans(FP_RF_WB)
False_P_average_over_50_runs[,26]<-colMeans(FP_RF_WOB)
False_P_average_over_50_runs[,27]<-colMeans(FP_RF_WOBR)


False_N_average_over_50_runs[,1]<-colMeans(FN_BDM)
False_N_average_over_50_runs[,2]<-colMeans(FN_BDM_GoS)
False_N_average_over_50_runs[,3]<-colMeans(FN_Prob)
False_N_average_over_50_runs[,4]<-colMeans(FN_logit_C)
False_N_average_over_50_runs[,5]<-colMeans(FN_logit_W)
False_N_average_over_50_runs[,6]<-colMeans(FN_logit_WO)
False_N_average_over_50_runs[,7]<-colMeans(FN_logit_B)
False_N_average_over_50_runs[,8]<-colMeans(FN_logit_BR)
False_N_average_over_50_runs[,9]<-colMeans(FN_logit_WB)
False_N_average_over_50_runs[,10]<-colMeans(FN_logit_WOB)
False_N_average_over_50_runs[,11]<-colMeans(FN_logit_WOBR)
False_N_average_over_50_runs[,12]<-colMeans(FN_LASSO_C)
False_N_average_over_50_runs[,13]<-colMeans(FN_LASSO_W)
False_N_average_over_50_runs[,14]<-colMeans(FN_LASSO_WO)
False_N_average_over_50_runs[,15]<-colMeans(FN_LASSO_B)
False_N_average_over_50_runs[,16]<-colMeans(FN_LASSO_BR)
False_N_average_over_50_runs[,17]<-colMeans(FN_LASSO_WB)
False_N_average_over_50_runs[,18]<-colMeans(FN_LASSO_WOB)
False_N_average_over_50_runs[,19]<-colMeans(FN_LASSO_WOBR)
False_N_average_over_50_runs[,20]<-colMeans(FN_RF_C)
False_N_average_over_50_runs[,21]<-colMeans(FN_RF_W)
False_N_average_over_50_runs[,22]<-colMeans(FN_RF_WO)
False_N_average_over_50_runs[,23]<-colMeans(FN_RF_B)
False_N_average_over_50_runs[,24]<-colMeans(FN_RF_BR)
False_N_average_over_50_runs[,25]<-colMeans(FN_RF_WB)
False_N_average_over_50_runs[,26]<-colMeans(FN_RF_WOB)
False_N_average_over_50_runs[,27]<-colMeans(FN_RF_WOBR)


Precision_average_over_50_runs[,1]<-colMeans(PREC_BDM)
Precision_average_over_50_runs[,2]<-colMeans(PREC_BDM_GoS)
Precision_average_over_50_runs[,3]<-colMeans(PREC_Prob)
Precision_average_over_50_runs[,4]<-colMeans(PREC_logit_C)
Precision_average_over_50_runs[,5]<-colMeans(PREC_logit_W)
Precision_average_over_50_runs[,6]<-colMeans(PREC_logit_WO)
Precision_average_over_50_runs[,7]<-colMeans(PREC_logit_B)
Precision_average_over_50_runs[,8]<-colMeans(PREC_logit_BR)
Precision_average_over_50_runs[,9]<-colMeans(PREC_logit_WB)
Precision_average_over_50_runs[,10]<-colMeans(PREC_logit_WOB)
Precision_average_over_50_runs[,11]<-colMeans(PREC_logit_WOBR)
Precision_average_over_50_runs[,12]<-colMeans(PREC_LASSO_C)
Precision_average_over_50_runs[,13]<-colMeans(PREC_LASSO_W)
Precision_average_over_50_runs[,14]<-colMeans(PREC_LASSO_WO)
Precision_average_over_50_runs[,15]<-colMeans(PREC_LASSO_B)
Precision_average_over_50_runs[,16]<-colMeans(PREC_LASSO_BR)
Precision_average_over_50_runs[,17]<-colMeans(PREC_LASSO_WB)
Precision_average_over_50_runs[,18]<-colMeans(PREC_LASSO_WOB)
Precision_average_over_50_runs[,19]<-colMeans(PREC_LASSO_WOBR)
Precision_average_over_50_runs[,20]<-colMeans(PREC_RF_C)
Precision_average_over_50_runs[,21]<-colMeans(PREC_RF_W)
Precision_average_over_50_runs[,22]<-colMeans(PREC_RF_WO)
Precision_average_over_50_runs[,23]<-colMeans(PREC_RF_B)
Precision_average_over_50_runs[,24]<-colMeans(PREC_RF_BR)
Precision_average_over_50_runs[,25]<-colMeans(PREC_RF_WB)
Precision_average_over_50_runs[,26]<-colMeans(PREC_RF_WOB)
Precision_average_over_50_runs[,27]<-colMeans(PREC_RF_WOBR)


MSE_average_over_50_runs <-  MSE_average_over_50_runs[-c(1:23),]
MAE_average_over_50_runs <-  MAE_average_over_50_runs[-c(1:23),]
AUC_average_over_50_runs <-  AUC_average_over_50_runs[-c(1:23),]
Bi_Dev_average_over_50_runs <-  Bi_Dev_average_over_50_runs[-c(1:23),]
Accuracy_average_over_50_runs <-  Accuracy_average_over_50_runs[-c(1:23),]
False_P_average_over_50_runs <-  False_P_average_over_50_runs[-c(1:23),]
False_N_average_over_50_runs <-  False_N_average_over_50_runs[-c(1:23),]
Precision_average_over_50_runs <-  Precision_average_over_50_runs[-c(1:23),]
SE_of_MSEs_largest_set<- SE_of_MSEs_largest_set[-c(1:23),]


#Create tables for each model and summary tables of all the models 

write.csv(mse_LASSO_C_2,"mse_LASSO_C_2.csv")
write.csv(mAe_LASSO_C_2,"mAe_LASSO_C_2.csv")
write.csv(auc_LASSO_C_2,"auc_LASSO_C_2.csv")
write.csv(bi_LASSO_C_2,"bi_LASSO_C_2.csv")
write.csv(mse_LASSO_W_2,"mse_LASSO_W_2.csv")
write.csv(mAe_LASSO_W_2,"mAe_LASSO_W_2.csv")
write.csv(auc_LASSO_W_2,"auc_LASSO_W_2.csv")
write.csv(bi_LASSO_W_2,"bi_LASSO_W_2.csv")
write.csv(mse_LASSO_WO_2,"mse_LASSO_WO_2.csv")
write.csv(mAe_LASSO_WO_2,"mAe_LASSO_WO_2.csv")
write.csv(auc_LASSO_WO_2,"auc_LASSO_WO_2.csv")
write.csv(bi_LASSO_WO_2,"bi_LASSO_WO_2.csv")
write.csv(mse_LASSO_B_2,"mse_LASSO_B_2.csv")
write.csv(mAe_LASSO_B_2,"mAe_LASSO_B_2.csv")
write.csv(auc_LASSO_B_2,"auc_LASSO_B_2.csv")
write.csv(bi_LASSO_B_2,"bi_LASSO_B_2.csv")
write.csv(mse_LASSO_BR_2,"mse_LASSO_BR_2.csv")
write.csv(mAe_LASSO_BR_2,"mAe_LASSO_BR_2.csv")
write.csv(auc_LASSO_BR_2,"auc_LASSO_BR_2.csv")
write.csv(bi_LASSO_BR_2,"bi_LASSO_BR_2.csv")
write.csv(mse_LASSO_WB_2,"mse_LASSO_WB_2.csv")
write.csv(mAe_LASSO_WB_2,"mAe_LASSO_WB_2.csv")
write.csv(auc_LASSO_WB_2,"auc_LASSO_WB_2.csv")
write.csv(bi_LASSO_WB_2,"bi_LASSO_WB_2.csv")
write.csv(mse_LASSO_WOB_2,"mse_LASSO_WOB_2.csv")
write.csv(mAe_LASSO_WOB_2,"mAe_LASSO_WOB_2.csv")
write.csv(auc_LASSO_WOB_2,"auc_LASSO_WOB_2.csv")
write.csv(bi_LASSO_WOB_2,"bi_LASSO_WOB_2.csv")
write.csv(mse_LASSO_WOBR_2,"mse_LASSO_WOBR_2.csv")
write.csv(mAe_LASSO_WOBR_2,"mAe_LASSO_WOBR_2.csv")
write.csv(auc_LASSO_WOBR_2,"auc_LASSO_WOBR_2.csv")
write.csv(bi_LASSO_WOBR_2,"bi_LASSO_WOBR_2.csv")
write.csv(mse_RF_C_2,"mse_RF_C_2.csv")
write.csv(mAe_RF_C_2,"mAe_RF_C_2.csv")
write.csv(auc_RF_C_2,"auc_RF_C_2.csv")
write.csv(bi_RF_C_2,"bi_RF_C_2.csv")
write.csv(mse_RF_W_2,"mse_RF_W_2.csv")
write.csv(mAe_RF_W_2,"mAe_RF_W_2.csv")
write.csv(auc_RF_W_2,"auc_RF_W_2.csv")
write.csv(bi_RF_W_2,"bi_RF_W_2.csv")
write.csv(mse_RF_WO_2,"mse_RF_WO_2.csv")
write.csv(mAe_RF_WO_2,"mAe_RF_WO_2.csv")
write.csv(auc_RF_WO_2,"auc_RF_WO_2.csv")
write.csv(bi_RF_WO_2,"bi_RF_WO_2.csv")
write.csv(mse_RF_B_2,"mse_RF_B_2.csv")
write.csv(mAe_RF_B_2,"mAe_RF_B_2.csv")
write.csv(auc_RF_B_2,"auc_RF_B_2.csv")
write.csv(bi_RF_B_2,"bi_RF_B_2.csv")
write.csv(mse_RF_BR_2,"mse_RF_BR_2.csv")
write.csv(mAe_RF_BR_2,"mAe_RF_BR_2.csv")
write.csv(auc_RF_BR_2,"auc_RF_BR_2.csv")
write.csv(bi_RF_BR_2,"bi_RF_BR_2.csv")
write.csv(mse_RF_WB_2,"mse_RF_WB_2.csv")
write.csv(mAe_RF_WB_2,"mAe_RF_WB_2.csv")
write.csv(auc_RF_WB_2,"auc_RF_WB_2.csv")
write.csv(bi_RF_WB_2,"bi_RF_WB_2.csv")
write.csv(mse_RF_WOB_2,"mse_RF_WOB_2.csv")
write.csv(mAe_RF_WOB_2,"mAe_RF_WOB_2.csv")
write.csv(auc_RF_WOB_2,"auc_RF_WOB_2.csv")
write.csv(bi_RF_WOB_2,"bi_RF_WOB_2.csv")
write.csv(mse_RF_WOBR_2,"mse_RF_WOBR_2.csv")
write.csv(mAe_RF_WOBR_2,"mAe_RF_WOBR_2.csv")
write.csv(auc_RF_WOBR_2,"auc_RF_WOBR_2.csv")
write.csv(bi_RF_WOBR_2,"bi_RF_WOBR_2.csv")
write.csv(mse_logit_C_2,"mse_logit_C_2.csv")
write.csv(mAe_logit_C_2,"mAe_logit_C_2.csv")
write.csv(auc_logit_C_2,"auc_logit_C_2.csv")
write.csv(bi_logit_C_2,"bi_logit_C_2.csv")
write.csv(mse_logit_W_2,"mse_logit_W_2.csv")
write.csv(mAe_logit_W_2,"mAe_logit_W_2.csv")
write.csv(auc_logit_W_2,"auc_logit_W_2.csv")
write.csv(bi_logit_W_2,"bi_logit_W_2.csv")
write.csv(mse_logit_WO_2,"mse_logit_WO_2.csv")
write.csv(mAe_logit_WO_2,"mAe_logit_WO_2.csv")
write.csv(auc_logit_WO_2,"auc_logit_WO_2.csv")
write.csv(bi_logit_WO_2,"bi_logit_WO_2.csv")
write.csv(mse_logit_B_2,"mse_logit_B_2.csv")
write.csv(mAe_logit_B_2,"mAe_logit_B_2.csv")
write.csv(auc_logit_B_2,"auc_logit_B_2.csv")
write.csv(bi_logit_B_2,"bi_logit_B_2.csv")
write.csv(mse_logit_BR_2,"mse_logit_BR_2.csv")
write.csv(mAe_logit_BR_2,"mAe_logit_BR_2.csv")
write.csv(auc_logit_BR_2,"auc_logit_BR_2.csv")
write.csv(bi_logit_BR_2,"bi_logit_BR_2.csv")
write.csv(mse_logit_WB_2,"mse_logit_WB_2.csv")
write.csv(mAe_logit_WB_2,"mAe_logit_WB_2.csv")
write.csv(auc_logit_WB_2,"auc_logit_WB_2.csv")
write.csv(bi_logit_WB_2,"bi_logit_WB_2.csv")
write.csv(mse_logit_WOB_2,"mse_logit_WOB_2.csv")
write.csv(mAe_logit_WOB_2,"mAe_logit_WOB_2.csv")
write.csv(auc_logit_WOB_2,"auc_logit_WOB_2.csv")
write.csv(bi_logit_WOB_2,"bi_logit_WOB_2.csv")
write.csv(mse_logit_WOBR_2,"mse_logit_WOBR_2.csv")
write.csv(mAe_logit_WOBR_2,"mAe_logit_WOBR_2.csv")
write.csv(auc_logit_WOBR_2,"auc_logit_WOBR_2.csv")
write.csv(bi_logit_WOBR_2,"bi_logit_WOBR_2.csv")
write.csv(mse_BDM_2,"mse_BDM_2.csv")
write.csv(mAe_BDM_2,"mAe_BDM_2.csv")
write.csv(auc_BDM_2,"auc_BDM_2.csv")
write.csv(bi_BDM_2,"bi_BDM_2.csv")
write.csv(mse_Prob,"mse_Prob2.csv")
write.csv(mAe_Prob,"mAe_Prob2.csv")
write.csv(auc_Prob,"auc_Prob2.csv")
write.csv(bi_Prob,"bi_Prob2.csv")
write.csv(ACC_LASSO_C,"ACC_LASSO_C2.csv")
write.csv(FP_LASSO_C,"FP_LASSO_C2.csv")
write.csv(FN_LASSO_C,"FN_LASSO_C2.csv")
write.csv(PREC_LASSO_C,"PREC_LASSO_C2.csv")
write.csv(ACC_LASSO_W,"ACC_LASSO_W2.csv")
write.csv(FP_LASSO_W,"FP_LASSO_W2.csv")
write.csv(FN_LASSO_W,"FN_LASSO_W2.csv")
write.csv(PREC_LASSO_W,"PREC_LASSO_W2.csv")
write.csv(ACC_LASSO_WO,"ACC_LASSO_WO2.csv")
write.csv(FP_LASSO_WO,"FP_LASSO_WO2.csv")
write.csv(FN_LASSO_WO,"FN_LASSO_WO2.csv")
write.csv(PREC_LASSO_WO,"PREC_LASSO_WO2.csv")
write.csv(ACC_LASSO_B,"ACC_LASSO_B2.csv")
write.csv(FP_LASSO_B,"FP_LASSO_B2.csv")
write.csv(FN_LASSO_B,"FN_LASSO_B2.csv")
write.csv(PREC_LASSO_B,"PREC_LASSO_B2.csv")
write.csv(ACC_LASSO_BR,"ACC_LASSO_BR2.csv")
write.csv(FP_LASSO_BR,"FP_LASSO_BR2.csv")
write.csv(FN_LASSO_BR,"FN_LASSO_BR2.csv")
write.csv(PREC_LASSO_BR,"PREC_LASSO_BR2.csv")
write.csv(ACC_LASSO_WB,"ACC_LASSO_WB2.csv")
write.csv(FP_LASSO_WB,"FP_LASSO_WB2.csv")
write.csv(FN_LASSO_WB,"FN_LASSO_WB2.csv")
write.csv(PREC_LASSO_WB,"PREC_LASSO_WB2.csv")
write.csv(ACC_LASSO_WOB,"ACC_LASSO_WOB2.csv")
write.csv(FP_LASSO_WOB,"FP_LASSO_WOB2.csv")
write.csv(FN_LASSO_WOB,"FN_LASSO_WOB2.csv")
write.csv(PREC_LASSO_WOB,"PREC_LASSO_WOB2.csv")
write.csv(ACC_LASSO_WOBR,"ACC_LASSO_WOBR2.csv")
write.csv(FP_LASSO_WOBR,"FP_LASSO_WOBR2.csv")
write.csv(FN_LASSO_WOBR,"FN_LASSO_WOBR2.csv")
write.csv(PREC_LASSO_WOBR,"PREC_LASSO_WOBR2.csv")
write.csv(ACC_RF_C,"ACC_RF_C2.csv")
write.csv(FP_RF_C,"FP_RF_C2.csv")
write.csv(FN_RF_C,"FN_RF_C2.csv")
write.csv(PREC_RF_C,"PREC_RF_C2.csv")
write.csv(ACC_RF_W,"ACC_RF_W2.csv")
write.csv(FP_RF_W,"FP_RF_W2.csv")
write.csv(FN_RF_W,"FN_RF_W2.csv")
write.csv(PREC_RF_W,"PREC_RF_W2.csv")
write.csv(ACC_RF_WO,"ACC_RF_WO2.csv")
write.csv(FP_RF_WO,"FP_RF_WO2.csv")
write.csv(FN_RF_WO,"FN_RF_WO2.csv")
write.csv(PREC_RF_WO,"PREC_RF_WO2.csv")
write.csv(ACC_RF_B,"ACC_RF_B2.csv")
write.csv(FP_RF_B,"FP_RF_B2.csv")
write.csv(FN_RF_B,"FN_RF_B2.csv")
write.csv(PREC_RF_B,"PREC_RF_B2.csv")
write.csv(ACC_RF_BR,"ACC_RF_BR2.csv")
write.csv(FP_RF_BR,"FP_RF_BR2.csv")
write.csv(FN_RF_BR,"FN_RF_BR2.csv")
write.csv(PREC_RF_BR,"PREC_RF_BR2.csv")
write.csv(ACC_RF_WB,"ACC_RF_WB2.csv")
write.csv(FP_RF_WB,"FP_RF_WB2.csv")
write.csv(FN_RF_WB,"FN_RF_WB2.csv")
write.csv(PREC_RF_WB,"PREC_RF_WB2.csv")
write.csv(ACC_RF_WOB,"ACC_RF_WOB2.csv")
write.csv(FP_RF_WOB,"FP_RF_WOB2.csv")
write.csv(FN_RF_WOB,"FN_RF_WOB2.csv")
write.csv(PREC_RF_WOB,"PREC_RF_WOB2.csv")
write.csv(ACC_RF_WOBR,"ACC_RF_WOBR2.csv")
write.csv(FP_RF_WOBR,"FP_RF_WOBR2.csv")
write.csv(FN_RF_WOBR,"FN_RF_WOBR2.csv")
write.csv(PREC_RF_WOBR,"PREC_RF_WOBR2.csv")
write.csv(ACC_logit_C,"ACC_logit_C2.csv")
write.csv(FP_logit_C,"FP_logit_C2.csv")
write.csv(FN_logit_C,"FN_logit_C2.csv")
write.csv(PREC_logit_C,"PREC_logit_C2.csv")
write.csv(ACC_logit_W,"ACC_logit_W2.csv")
write.csv(FP_logit_W,"FP_logit_W2.csv")
write.csv(FN_logit_W,"FN_logit_W2.csv")
write.csv(PREC_logit_W,"PREC_logit_W2.csv")
write.csv(ACC_logit_WO,"ACC_logit_WO2.csv")
write.csv(FP_logit_WO,"FP_logit_WO2.csv")
write.csv(FN_logit_WO,"FN_logit_WO2.csv")
write.csv(PREC_logit_WO,"PREC_logit_WO2.csv")
write.csv(ACC_logit_B,"ACC_logit_B2.csv")
write.csv(FP_logit_B,"FP_logit_B2.csv")
write.csv(FN_logit_B,"FN_logit_B2.csv")
write.csv(PREC_logit_B,"PREC_logit_B2.csv")
write.csv(ACC_logit_BR,"ACC_logit_BR2.csv")
write.csv(FP_logit_BR,"FP_logit_BR2.csv")
write.csv(FN_logit_BR,"FN_logit_BR2.csv")
write.csv(PREC_logit_BR,"PREC_logit_BR2.csv")
write.csv(ACC_logit_WB,"ACC_logit_WB2.csv")
write.csv(FP_logit_WB,"FP_logit_WB2.csv")
write.csv(FN_logit_WB,"FN_logit_WB2.csv")
write.csv(PREC_logit_WB,"PREC_logit_WB2.csv")
write.csv(ACC_logit_WOB,"ACC_logit_WOB2.csv")
write.csv(FP_logit_WOB,"FP_logit_WOB2.csv")
write.csv(FN_logit_WOB,"FN_logit_WOB2.csv")
write.csv(PREC_logit_WOB,"PREC_logit_WOB2.csv")
write.csv(ACC_logit_WOBR,"ACC_logit_WOBR2.csv")
write.csv(FP_logit_WOBR,"FP_logit_WOBR2.csv")
write.csv(FN_logit_WOBR,"FN_logit_WOBR2.csv")
write.csv(PREC_logit_WOBR,"PREC_logit_WOBR2.csv")
write.csv(ACC_BDM,"ACC_BDM2.csv")
write.csv(FP_BDM,"FP_BDM2.csv")
write.csv(FN_BDM,"FN_BDM2.csv")
write.csv(PREC_BDM,"PREC_BDM2.csv")
write.csv(ACC_Prob,"ACC_Prob2.csv")
write.csv(FP_Prob,"FP_Prob2.csv")
write.csv(FN_Prob,"FN_Prob2.csv")
write.csv(PREC_Prob,"PREC_Prob2.csv")
write.csv(mse_BDM_GoS,"mse_BDM_GoS2.csv")
write.csv(mAe_BDM_GoS,"mAe_BDM_GoS2.csv")
write.csv(auc_BDM_GoS,"auc_BDM_GoS2.csv")
write.csv(bi_BDM_GoS,"bi_BDM_GoS2.csv")
write.csv(ACC_BDM_GoS,"ACC_BDM_GoS2.csv")
write.csv(FP_BDM_GoS,"FP_BDM_GoS2.csv")
write.csv(FN_BDM_GoS,"FN_BDM_GoS2.csv")
write.csv(PREC_BDM_GoS,"PREC_BDM_GoS2.csv")

write.csv(MSE_average_over_50_runs,"MSE_average_over_50_runs_2.csv")
write.csv(MAE_average_over_50_runs,"MAE_average_over_50_runs_2.csv")
write.csv(AUC_average_over_50_runs,"AUC_average_over_50_runs_2.csv")
write.csv(Bi_Dev_average_over_50_runs,"Bi_Dev_average_over_50_runs_2.csv")
write.csv(Accuracy_average_over_50_runs,"Accuracy_average_over_50_runs_2.csv")
write.csv(False_P_average_over_50_runs,"False_P_average_over_50_runs_2.csv")
write.csv(False_N_average_over_50_runs,"False_N_average_over_50_runs_2.csv")
write.csv(Precision_average_over_50_runs,"Precision_average_over_50_runs_2.csv")
write.csv(SE_of_MSEs_largest_set,"SE_of_MSEs_largest_set_2.csv")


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


mse_LASSO_C_3 <- matrix(0,50,24)
mAe_LASSO_C_3 <- matrix(0,50,24)
auc_LASSO_C_3 <- matrix(0,50,24)
bi_LASSO_C_3 <- matrix(0,50,24)
ACC_LASSO_C <-matrix(0,50,24)
FP_LASSO_C <-matrix(0,50,24)
FN_LASSO_C <-matrix(0,50,24)
PREC_LASSO_C <-matrix(0,50,24)

mse_LASSO_W_3<- matrix(0,50,24)
mAe_LASSO_W_3<- matrix(0,50,24)
auc_LASSO_W_3<- matrix(0,50,24)
bi_LASSO_W_3<- matrix(0,50,24)
ACC_LASSO_W <-matrix(0,50,24)
FP_LASSO_W <-matrix(0,50,24)
FN_LASSO_W <-matrix(0,50,24)
PREC_LASSO_W <-matrix(0,50,24)

mse_LASSO_WO_3<- matrix(0,50,24)
mAe_LASSO_WO_3<- matrix(0,50,24)
auc_LASSO_WO_3<- matrix(0,50,24)
bi_LASSO_WO_3<- matrix(0,50,24)
ACC_LASSO_WO <-matrix(0,50,24)
FP_LASSO_WO <-matrix(0,50,24)
FN_LASSO_WO <-matrix(0,50,24)
PREC_LASSO_WO <-matrix(0,50,24)

mse_LASSO_B_3<- matrix(0,50,24)
mAe_LASSO_B_3<- matrix(0,50,24)
auc_LASSO_B_3<- matrix(0,50,24)
bi_LASSO_B_3<- matrix(0,50,24)
ACC_LASSO_B <-matrix(0,50,24)
FP_LASSO_B <-matrix(0,50,24)
FN_LASSO_B <-matrix(0,50,24)
PREC_LASSO_B <-matrix(0,50,24)

mse_LASSO_BR_3<- matrix(0,50,24)
mAe_LASSO_BR_3<- matrix(0,50,24)
auc_LASSO_BR_3<- matrix(0,50,24)
bi_LASSO_BR_3<- matrix(0,50,24)
ACC_LASSO_BR <-matrix(0,50,24)
FP_LASSO_BR <-matrix(0,50,24)
FN_LASSO_BR <-matrix(0,50,24)
PREC_LASSO_BR <-matrix(0,50,24)

mse_LASSO_WB_3<- matrix(0,50,24)
mAe_LASSO_WB_3<- matrix(0,50,24)
auc_LASSO_WB_3<- matrix(0,50,24)
bi_LASSO_WB_3<- matrix(0,50,24)
ACC_LASSO_WB <-matrix(0,50,24)
FP_LASSO_WB <-matrix(0,50,24)
FN_LASSO_WB <-matrix(0,50,24)
PREC_LASSO_WB <-matrix(0,50,24)

mse_LASSO_WOB_3<- matrix(0,50,24)
mAe_LASSO_WOB_3<- matrix(0,50,24)
auc_LASSO_WOB_3<- matrix(0,50,24)
bi_LASSO_WOB_3<- matrix(0,50,24)
ACC_LASSO_WOB <-matrix(0,50,24)
FP_LASSO_WOB <-matrix(0,50,24)
FN_LASSO_WOB <-matrix(0,50,24)
PREC_LASSO_WOB <-matrix(0,50,24)

mse_LASSO_WOBR_3<- matrix(0,50,24)
mAe_LASSO_WOBR_3<- matrix(0,50,24)
auc_LASSO_WOBR_3<- matrix(0,50,24)
bi_LASSO_WOBR_3<- matrix(0,50,24)
ACC_LASSO_WOBR <-matrix(0,50,24)
FP_LASSO_WOBR <-matrix(0,50,24)
FN_LASSO_WOBR <-matrix(0,50,24)
PREC_LASSO_WOBR <-matrix(0,50,24)

mse_RF_C_3<- matrix(0,50,24)
mAe_RF_C_3<- matrix(0,50,24)
auc_RF_C_3<- matrix(0,50,24)
bi_RF_C_3<- matrix(0,50,24)
ACC_RF_C <-matrix(0,50,24)
FP_RF_C <-matrix(0,50,24)
FN_RF_C <-matrix(0,50,24)
PREC_RF_C <-matrix(0,50,24)

mse_RF_W_3<- matrix(0,50,24)
mAe_RF_W_3<- matrix(0,50,24)
auc_RF_W_3<- matrix(0,50,24)
bi_RF_W_3<- matrix(0,50,24)
ACC_RF_W <-matrix(0,50,24)
FP_RF_W <-matrix(0,50,24)
FN_RF_W <-matrix(0,50,24)
PREC_RF_W <-matrix(0,50,24)

mse_RF_WO_3<- matrix(0,50,24)
mAe_RF_WO_3<- matrix(0,50,24)
auc_RF_WO_3<- matrix(0,50,24)
bi_RF_WO_3<- matrix(0,50,24)
ACC_RF_WO <-matrix(0,50,24)
FP_RF_WO <-matrix(0,50,24)
FN_RF_WO <-matrix(0,50,24)
PREC_RF_WO <-matrix(0,50,24)

mse_RF_B_3<- matrix(0,50,24)
mAe_RF_B_3<- matrix(0,50,24)
auc_RF_B_3<- matrix(0,50,24)
bi_RF_B_3<- matrix(0,50,24)
ACC_RF_B <-matrix(0,50,24)
FP_RF_B <-matrix(0,50,24)
FN_RF_B <-matrix(0,50,24)
PREC_RF_B <-matrix(0,50,24)

mse_RF_BR_3<- matrix(0,50,24)
mAe_RF_BR_3<- matrix(0,50,24)
auc_RF_BR_3<- matrix(0,50,24)
bi_RF_BR_3<- matrix(0,50,24)
ACC_RF_BR <-matrix(0,50,24)
FP_RF_BR <-matrix(0,50,24)
FN_RF_BR <-matrix(0,50,24)
PREC_RF_BR <-matrix(0,50,24)

mse_RF_WB_3<- matrix(0,50,24)
mAe_RF_WB_3<- matrix(0,50,24)
auc_RF_WB_3<- matrix(0,50,24)
bi_RF_WB_3<- matrix(0,50,24)
ACC_RF_WB <-matrix(0,50,24)
FP_RF_WB <-matrix(0,50,24)
FN_RF_WB <-matrix(0,50,24)
PREC_RF_WB <-matrix(0,50,24)

mse_RF_WOB_3<- matrix(0,50,24)
mAe_RF_WOB_3<- matrix(0,50,24)
auc_RF_WOB_3<- matrix(0,50,24)
bi_RF_WOB_3<- matrix(0,50,24)
ACC_RF_WOB <-matrix(0,50,24)
FP_RF_WOB <-matrix(0,50,24)
FN_RF_WOB <-matrix(0,50,24)
PREC_RF_WOB <-matrix(0,50,24)

mse_RF_WOBR_3<- matrix(0,50,24)
mAe_RF_WOBR_3<- matrix(0,50,24)
auc_RF_WOBR_3<- matrix(0,50,24)
bi_RF_WOBR_3<- matrix(0,50,24)
ACC_RF_WOBR <-matrix(0,50,24)
FP_RF_WOBR <-matrix(0,50,24)
FN_RF_WOBR <-matrix(0,50,24)
PREC_RF_WOBR <-matrix(0,50,24)

mse_logit_C_3<- matrix(0,50,24)
mAe_logit_C_3<- matrix(0,50,24)
auc_logit_C_3<- matrix(0,50,24)
bi_logit_C_3<- matrix(0,50,24)
ACC_logit_C <-matrix(0,50,24)
FP_logit_C <-matrix(0,50,24)
FN_logit_C <-matrix(0,50,24)
PREC_logit_C <-matrix(0,50,24)

mse_logit_W_3<- matrix(0,50,24)
mAe_logit_W_3<- matrix(0,50,24)
auc_logit_W_3<- matrix(0,50,24)
bi_logit_W_3<- matrix(0,50,24)
ACC_logit_W <-matrix(0,50,24)
FP_logit_W <-matrix(0,50,24)
FN_logit_W <-matrix(0,50,24)
PREC_logit_W <-matrix(0,50,24)

mse_logit_WO_3<- matrix(0,50,24)
mAe_logit_WO_3<- matrix(0,50,24)
auc_logit_WO_3<- matrix(0,50,24)
bi_logit_WO_3<- matrix(0,50,24)
ACC_logit_WO <-matrix(0,50,24)
FP_logit_WO <-matrix(0,50,24)
FN_logit_WO <-matrix(0,50,24)
PREC_logit_WO <-matrix(0,50,24)

mse_logit_B_3<- matrix(0,50,24)
mAe_logit_B_3<- matrix(0,50,24)
auc_logit_B_3<- matrix(0,50,24)
bi_logit_B_3<- matrix(0,50,24)
ACC_logit_B <-matrix(0,50,24)
FP_logit_B <-matrix(0,50,24)
FN_logit_B <-matrix(0,50,24)
PREC_logit_B <-matrix(0,50,24)

mse_logit_BR_3<- matrix(0,50,24)
mAe_logit_BR_3<- matrix(0,50,24)
auc_logit_BR_3<- matrix(0,50,24)
bi_logit_BR_3<- matrix(0,50,24)
ACC_logit_BR <-matrix(0,50,24)
FP_logit_BR <-matrix(0,50,24)
FN_logit_BR <-matrix(0,50,24)
PREC_logit_BR <-matrix(0,50,24)

mse_logit_WB_3<- matrix(0,50,24)
mAe_logit_WB_3<- matrix(0,50,24)
auc_logit_WB_3<- matrix(0,50,24)
bi_logit_WB_3<- matrix(0,50,24)
ACC_logit_WB <-matrix(0,50,24)
FP_logit_WB <-matrix(0,50,24)
FN_logit_WB <-matrix(0,50,24)
PREC_logit_WB <-matrix(0,50,24)

mse_logit_WOB_3<- matrix(0,50,24)
mAe_logit_WOB_3<- matrix(0,50,24)
auc_logit_WOB_3<- matrix(0,50,24)
bi_logit_WOB_3<- matrix(0,50,24)
ACC_logit_WOB <-matrix(0,50,24)
FP_logit_WOB <-matrix(0,50,24)
FN_logit_WOB <-matrix(0,50,24)
PREC_logit_WOB <-matrix(0,50,24)

mse_logit_WOBR_3<- matrix(0,50,24)
mAe_logit_WOBR_3<- matrix(0,50,24)
auc_logit_WOBR_3<- matrix(0,50,24)
bi_logit_WOBR_3<- matrix(0,50,24)
ACC_logit_WOBR <-matrix(0,50,24)
FP_logit_WOBR <-matrix(0,50,24)
FN_logit_WOBR <-matrix(0,50,24)
PREC_logit_WOBR <-matrix(0,50,24)


mse_BDM_3<- matrix(0,50,24)
mAe_BDM_3<- matrix(0,50,24) 
auc_BDM_3<- matrix(0,50,24) 
bi_BDM_3<- matrix(0,50,24)
ACC_BDM <-matrix(0,50,24)
FP_BDM <-matrix(0,50,24)
FN_BDM <-matrix(0,50,24)
PREC_BDM <-matrix(0,50,24)

mse_Prob <- matrix(0,50,24)
mAe_Prob <- matrix(0,50,24)
auc_Prob <- matrix(0,50,24)
bi_Prob <- matrix(0,50,24)
ACC_Prob <-matrix(0,50,24)
FP_Prob <-matrix(0,50,24)
FN_Prob <-matrix(0,50,24)
PREC_Prob <-matrix(0,50,24)


mse_BDM_GoS <- matrix(0,50,24)
mAe_BDM_GoS <- matrix(0,50,24)
auc_BDM_GoS <- matrix(0,50,24)
bi_BDM_GoS <- matrix(0,50,24)
ACC_BDM_GoS <-matrix(0,50,24)
FP_BDM_GoS <-matrix(0,50,24)
FN_BDM_GoS <-matrix(0,50,24)
PREC_BDM_GoS <-matrix(0,50,24)



#train/test sample 

for (i in 1:50) {
  set.seed(i)
  #stratified sampling
  
  test.data=subset(mydata, item_id %in% with(mydata, sample(unique(item_id), 2)))
  library(dplyr)
  train_9.data=anti_join(mydata, test.data)
  
  # n=18
  train.data<-subset(train_9.data, item_id %in% with(train_9.data, sample(unique(item_id), 18)))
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
  
  
  ##Repeat the same procedure for the test set (the fraction & ranks are caculated based on both the training & the test set for the test.) 
  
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
  
  #Prob(Buy)
  
  test_q.data = test.data  
  test_q.data$predicted = q_yes_val_buy 
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_Prob[i,24] = mean((y-pred)^2)
  mAe_Prob[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_Prob[i,24] = pROC::auc(roc_obj)
  bi_Prob[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_Prob[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_Prob[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_Prob[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_Prob[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #BDM_GoS
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  
  train_g.data = subset(train.data, train.data$wtp != train.data$price)
  train_g.data$predicted1 = ifelse(train_g.data$wtp > train_g.data$price, 1, 0)
  train_g.data$true = ifelse(train_g.data$response_buy == train_g.data$predicted1, 1, 0)
  bdm_true = mean(train_g.data$true)
  bdm_false = 1 - bdm_true
  
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, bdm_true, 0)
  test_q.data$predicted2 = ifelse(test_q.data$wtp < test_q.data$price, bdm_false, 0)  
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted3 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2 + test_q.data$predicted3
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  
  mse_BDM_GoS[i,24] = mean((y-pred)^2)
  mAe_BDM_GoS[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM_GoS[i,24] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM_GoS[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  ACC_BDM_GoS[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM_GoS[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM_GoS[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM_GoS[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #BDM
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  mse_BDM_3[i,24] = mean((y-pred)^2)
  mAe_BDM_3[i,24] = mean(abs(y-pred))
  roc_obj <- pROC::roc(y,pred)   
  auc_BDM_3[i,24] = pROC::auc(roc_obj)
  pred[pred==1]<-0.9999999999999999
  pred[pred==0]<-0.0000000000000001
  bi_BDM_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_BDM[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_BDM[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_BDM[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_BDM[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
  #LASSO(C)
  
  x=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_1 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_1 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_C_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_C_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_C_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_C_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_C[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_C[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_C[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_C[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(W)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_2 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_2 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_W_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_W_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_W_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_W_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_W[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_W[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_W[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_W[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  
  #LASSO(WO)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_3 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_3 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WO_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WO_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WO_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WO_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WO[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WO[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WO[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WO[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(B)
  
  x=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,train.data)[,-1]
  x_test=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_4 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_4 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_B_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_B_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_B_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_B_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_B[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_B[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_B[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_B[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)  
  
  #LASSO(BR)
  
  x=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_5 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_5 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_BR_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_BR_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_BR_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_BR_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_BR[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_BR[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_BR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_BR[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WB)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_6 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_6 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WB_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WB_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WB_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WB_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WB[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WB[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WB[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WOB)	
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,train.data)[,-1]
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,test.data)[,-1]
  y=train.data$response_buy
  y_test=test.data$response_buy
  
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_7 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_7 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOB_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOB_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOB_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WOB_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WOB[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOB[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOB[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #LASSO(WOBR)
  
  x=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,train.data)[,-1]
  y=train.data$response_buy
  x_test=model.matrix (response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,test.data)[,-1]
  y_test=test.data$response_buy
  
  library (glmnet) 
  lasso.mod =glmnet (x,y,alpha =1, family="binomial", standardize=FALSE)
  cv.out =cv.glmnet(x,y,alpha =1)
  bestlam_8 =cv.out$lambda.min
  
  lasso.pred=predict(lasso.mod,s=bestlam_8 ,newx=x_test, family="binomial", type ="response")
  mse_LASSO_WOBR_3[i,24] = mean((lasso.pred-y_test)^2)
  mAe_LASSO_WOBR_3[i,24] = mean(abs(lasso.pred-y_test))
  roc_obj <- pROC::roc(y_test,lasso.pred)
  auc_LASSO_WOBR_3[i,24] = pROC::auc(roc_obj) 
  bi_LASSO_WOBR_3[i,24] = calc.deviance(y_test, lasso.pred, weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_LASSO_WOBR[i,24]<-1-misClassError(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FP_LASSO_WOBR[i,24]<-1-specificity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  FN_LASSO_WOBR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)
  PREC_LASSO_WOBR[i,24]<-precision(actuals=y_test, predictedScores=lasso.pred, threshold=0.5)   
  
  #RF(C)
  
  rfx1 = subset(train.data, select = c(subj_idx,price,price2,price3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry1 <- tuneRF(rfx1,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m1 <- mtry1[mtry1[, 2] == min(mtry1[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m1, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_C_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_C_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_C_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_C_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_C[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_C[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_C[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_C[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #RF(W)
  
  rfx2 = subset(train.data, select = c(subj_idx,wtp,wtp2,wtp3,price,price2,price3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry2 <- tuneRF(rfx2,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m2 <- mtry2[mtry2[, 2] == min(mtry2[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m2, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_W_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_W_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_W_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_W_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_W[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_W[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_W[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_W[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WO)
  
  rfx3 = subset(train.data, select = c(subj_idx,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WO_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WO_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WO_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_WO_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WO[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WO[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WO[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WO[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(B)	 
  
  rfx4 = subset(train.data, select = c(subj_idx,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry4 <- tuneRF(rfx4,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m4 <- mtry4[mtry4[, 2] == min(mtry4[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55),data=train.data, mtry=best.m4, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_B_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_B_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_B_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_B_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_B[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_B[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_B[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_B[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(BR)	
  
  rfx5 = subset(train.data, select = c(subj_idx,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry5 <- tuneRF(rfx5,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m5 <- mtry5[mtry5[, 2] == min(mtry5[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m5, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_BR_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_BR_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_BR_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_BR_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_BR[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_BR[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_BR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_BR[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WB)
  
  rfx6 = subset(train.data, select = c(subj_idx,wtp,wtp2,wtp3,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry6 <- tuneRF(rfx6,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m6 <- mtry6[mtry6[, 2] == min(mtry6[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55),data=train.data, mtry=best.m6, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WB_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WB_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WB_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_WB_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WB[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WB[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WB[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WOB)	
  
  rfx7 = subset(train.data, select = c(subj_idx,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55),data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOB_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOB_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOB_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_WOB_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WOB[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOB[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOB[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOB[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  #RF(WOBR)	
  
  rfx8 = subset(train.data, select = c(subj_idx,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55,inv_rt_mean,inv_rt_sd,rt1,rt2,rt3,rt4,rt5,rt6,rt7,rt8,rt9,rt10,rt11,rt12,rt13,rt14,rt15,rt16,rt17,rt18,rt19,rt20,rt1_2,rt2_2,rt3_2,rt4_2,rt5_2,rt6_2,rt7_2,rt8_2,rt9_2,rt10_2,rt11_2,rt12_2,rt13_2,rt14_2,rt15_2,rt16_2,rt17_2,rt18_2,rt19_2,rt20_2,inv_rt_mean_2,inv_rt_mean_3,inv_rt_sd_2,inv_rt_sd_3,rt_new))
  
  mtry8 <- tuneRF(rfx8,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m8 <- mtry8[mtry8[, 2] == min(mtry8[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+
                      (subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+
                         subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+
                         subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+
                                                                                                                                                                 subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+
                                                                                                                                                                 subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+
                                                                                                                                                                 subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+
                      chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+
                      chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+
                                                                                                     subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+
                                                                                                     subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+
                      stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+
                                                                                                                                                                                                     subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+
                                                                                                                                                                                                     subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+
                                                                                                                                                                                                     subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+
                      rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+
                      rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+
                      rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+
                      inv_rt_sd_2+inv_rt_sd_3+rt_new,data=train.data, mtry=best.m8, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  mse_RF_WOBR_3[i,24] = mean((predictions[,2]-y_test)^2)
  mAe_RF_WOBR_3[i,24] = mean(abs(predictions[,2]-y_test)) 
  roc_obj <- pROC::roc(y_test, predictions[,2])
  auc_RF_WOBR_3[i,24] = pROC::auc(roc_obj)     
  bi_RF_WOBR_3[i,24] = calc.deviance(y_test, predictions[,2], weights = rep(1,length(y_test)),  family="binomial", calc.mean = FALSE)
  
  ACC_RF_WOBR[i,24]<-1-misClassError(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FP_RF_WOBR[i,24]<-1-specificity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  FN_RF_WOBR[i,24]<-1-sensitivity(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)
  PREC_RF_WOBR[i,24]<-precision(actuals=y_test, predictedScores=predictions[,2], threshold=0.5)   
  
  
  #logit(C)
  
  model <- glm(response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_C_3[i,24] = mean((y-pred)^2)
  mAe_logit_C_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_C_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_C_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_C[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_C[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_C[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_C[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  #logit(W)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_W_3[i,24] = mean((y-pred)^2)
  mAe_logit_W_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_W_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_W_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_W[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_W[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_W[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_W[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  
  #logit(WO)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WO_3[i,24] = mean((y-pred)^2)
  mAe_logit_WO_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WO_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WO_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WO[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WO[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WO[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WO[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(B)
  
  model <- glm(response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_B_3[i,24] = mean((y-pred)^2)
  mAe_logit_B_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_B_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_B_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_B[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_B[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_B[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_B[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(BR)	
  
  model <- glm(response_buy~price2+price3+price+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_BR_3[i,24] = mean((y-pred)^2)
  mAe_logit_BR_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_BR_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_BR_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_BR[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_BR[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_BR[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_BR[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  #logit(WB)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WB_3[i,24] = mean((y-pred)^2)
  mAe_logit_WB_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WB_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WB_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WB[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WB[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WB[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WB[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)  
  
  #logit(WOB)
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+subj_idx.f:wtp+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOB_3[i,24] = mean((y-pred)^2)
  mAe_logit_WOB_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOB_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOB_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WOB[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOB[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOB[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOB[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5) 
  
  
  #logit(WOBR)	
  
  model <- glm(response_buy~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)+subj_idx.f+subj_idx.f:price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:subj_idx.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:subj_idx.f+rt1+rt2+rt3+rt4+rt5+rt6+rt7+rt8+rt9+rt10+rt11+rt12+rt13+rt14+rt15+rt16+rt17+rt18+rt19+rt20+rt1_2+rt2_2+rt3_2+rt4_2+rt5_2+rt6_2+rt7_2+rt8_2+rt9_2+rt10_2+rt11_2+rt12_2+rt13_2+rt14_2+rt15_2+rt16_2+rt17_2+rt18_2+rt19_2+rt20_2+rt1:choice1+rt2:choice2+rt3:choice3+rt4:choice4+rt5:choice5+rt6:choice6+rt7:choice7+rt8:choice8+rt9:choice9+rt10:choice10+rt11:choice11+rt12:choice12+rt13:choice13+rt14:choice14+rt15:choice15+rt16:choice16+rt17:choice17+rt18:choice18+rt19:choice19+rt20:choice20+rt1_2:choice1+rt2_2:choice2+rt3_2:choice3+rt4_2:choice4+rt5_2:choice5+rt6_2:choice6+rt7_2:choice7+rt8_2:choice8+rt9_2:choice9+rt10_2:choice10+rt11_2:choice11+rt12_2:choice12+rt13_2:choice13+rt14_2:choice14+rt15_2:choice15+rt16_2:choice16+rt17_2:choice17+rt18_2:choice18+rt19_2:choice19+rt20_2:choice20+inv_rt_mean+inv_rt_sd+inv_rt_mean_2+inv_rt_mean_3+inv_rt_sd_2+inv_rt_sd_3+rt_new,family=binomial(link='logit'),data=train.data)   
  pred=predict.glm(model,test.data, type ="response")
  y=test.data$response_buy
  mse_logit_WOBR_3[i,24] = mean((y-pred)^2)
  mAe_logit_WOBR_3[i,24] = mean(abs(y-pred))
  library(pROC)
  roc_obj <- pROC::roc(y,pred)
  auc_logit_WOBR_3[i,24] = pROC::auc(roc_obj) 
  library(dismo)
  bi_logit_WOBR_3[i,24] = calc.deviance(y, pred, weights = rep(1,length(y)),  family="binomial", calc.mean = FALSE)
  
  ACC_logit_WOBR[i,24]<-1-misClassError(actuals=y, predictedScores=pred, threshold=0.5)
  FP_logit_WOBR[i,24]<-1-specificity(actuals=y, predictedScores=pred, threshold=0.5)
  FN_logit_WOBR[i,24]<-1-sensitivity(actuals=y, predictedScores=pred, threshold=0.5)
  PREC_logit_WOBR[i,24]<-precision(actuals=y, predictedScores=pred, threshold=0.5)
  
  
}


# Create summary tables of all the models averaging over 50 runs 

MSE_average_over_50_runs <-matrix(0,24,27)
MAE_average_over_50_runs <-matrix(0,24,27)
AUC_average_over_50_runs <-matrix(0,24,27)
Bi_Dev_average_over_50_runs <-matrix(0,24,27)
Accuracy_average_over_50_runs <-matrix(0,24,27)
False_P_average_over_50_runs <-matrix(0,24,27)
False_N_average_over_50_runs <-matrix(0,24,27)
Precision_average_over_50_runs <-matrix(0,24,27)
SE_of_MSEs_largest_set <-matrix(0,24,27)

colnames(MSE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(MAE_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(AUC_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Bi_Dev_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Accuracy_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(False_P_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(False_N_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(Precision_average_over_50_runs) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(SE_of_MSEs_largest_set) <- c("BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")


MSE_average_over_50_runs[,1]<-colMeans(mse_BDM_3)
MSE_average_over_50_runs[,2]<-colMeans(mse_BDM_GoS)
MSE_average_over_50_runs[,3]<-colMeans(mse_Prob)
MSE_average_over_50_runs[,4]<-colMeans(mse_logit_C_3)
MSE_average_over_50_runs[,5]<-colMeans(mse_logit_W_3)
MSE_average_over_50_runs[,6]<-colMeans(mse_logit_WO_3)
MSE_average_over_50_runs[,7]<-colMeans(mse_logit_B_3)
MSE_average_over_50_runs[,8]<-colMeans(mse_logit_BR_3)
MSE_average_over_50_runs[,9]<-colMeans(mse_logit_WB_3)
MSE_average_over_50_runs[,10]<-colMeans(mse_logit_WOB_3)
MSE_average_over_50_runs[,11]<-colMeans(mse_logit_WOBR_3)
MSE_average_over_50_runs[,12]<-colMeans(mse_LASSO_C_3)
MSE_average_over_50_runs[,13]<-colMeans(mse_LASSO_W_3)
MSE_average_over_50_runs[,14]<-colMeans(mse_LASSO_WO_3)
MSE_average_over_50_runs[,15]<-colMeans(mse_LASSO_B_3)
MSE_average_over_50_runs[,16]<-colMeans(mse_LASSO_BR_3)
MSE_average_over_50_runs[,17]<-colMeans(mse_LASSO_WB_3)
MSE_average_over_50_runs[,18]<-colMeans(mse_LASSO_WOB_3)
MSE_average_over_50_runs[,19]<-colMeans(mse_LASSO_WOBR_3)
MSE_average_over_50_runs[,20]<-colMeans(mse_RF_C_3)
MSE_average_over_50_runs[,21]<-colMeans(mse_RF_W_3)
MSE_average_over_50_runs[,22]<-colMeans(mse_RF_WO_3)
MSE_average_over_50_runs[,23]<-colMeans(mse_RF_B_3)
MSE_average_over_50_runs[,24]<-colMeans(mse_RF_BR_3)
MSE_average_over_50_runs[,25]<-colMeans(mse_RF_WB_3)
MSE_average_over_50_runs[,26]<-colMeans(mse_RF_WOB_3)
MSE_average_over_50_runs[,27]<-colMeans(mse_RF_WOBR_3)


SE_of_MSEs_largest_set[,1]<-std.error(mse_BDM_3)
SE_of_MSEs_largest_set[,2]<-std.error(mse_BDM_GoS)
SE_of_MSEs_largest_set[,3]<-std.error(mse_Prob)
SE_of_MSEs_largest_set[,4]<-std.error(mse_logit_C_3)
SE_of_MSEs_largest_set[,5]<-std.error(mse_logit_W_3)
SE_of_MSEs_largest_set[,6]<-std.error(mse_logit_WO_3)
SE_of_MSEs_largest_set[,7]<-std.error(mse_logit_B_3)
SE_of_MSEs_largest_set[,8]<-std.error(mse_logit_BR_3)
SE_of_MSEs_largest_set[,9]<-std.error(mse_logit_WB_3)
SE_of_MSEs_largest_set[,10]<-std.error(mse_logit_WOB_3)
SE_of_MSEs_largest_set[,11]<-std.error(mse_logit_WOBR_3)
SE_of_MSEs_largest_set[,12]<-std.error(mse_LASSO_C_3)
SE_of_MSEs_largest_set[,13]<-std.error(mse_LASSO_W_3)
SE_of_MSEs_largest_set[,14]<-std.error(mse_LASSO_WO_3)
SE_of_MSEs_largest_set[,15]<-std.error(mse_LASSO_B_3)
SE_of_MSEs_largest_set[,16]<-std.error(mse_LASSO_BR_3)
SE_of_MSEs_largest_set[,17]<-std.error(mse_LASSO_WB_3)
SE_of_MSEs_largest_set[,18]<-std.error(mse_LASSO_WOB_3)
SE_of_MSEs_largest_set[,19]<-std.error(mse_LASSO_WOBR_3)
SE_of_MSEs_largest_set[,20]<-std.error(mse_RF_C_3)
SE_of_MSEs_largest_set[,21]<-std.error(mse_RF_W_3)
SE_of_MSEs_largest_set[,22]<-std.error(mse_RF_WO_3)
SE_of_MSEs_largest_set[,23]<-std.error(mse_RF_B_3)
SE_of_MSEs_largest_set[,24]<-std.error(mse_RF_BR_3)
SE_of_MSEs_largest_set[,25]<-std.error(mse_RF_WB_3)
SE_of_MSEs_largest_set[,26]<-std.error(mse_RF_WOB_3)
SE_of_MSEs_largest_set[,27]<-std.error(mse_RF_WOBR_3)



MAE_average_over_50_runs[,1]<-colMeans(mAe_BDM_3)
MAE_average_over_50_runs[,2]<-colMeans(mAe_BDM_GoS)
MAE_average_over_50_runs[,3]<-colMeans(mAe_Prob)
MAE_average_over_50_runs[,4]<-colMeans(mAe_logit_C_3)
MAE_average_over_50_runs[,5]<-colMeans(mAe_logit_W_3)
MAE_average_over_50_runs[,6]<-colMeans(mAe_logit_WO_3)
MAE_average_over_50_runs[,7]<-colMeans(mAe_logit_B_3)
MAE_average_over_50_runs[,8]<-colMeans(mAe_logit_BR_3)
MAE_average_over_50_runs[,9]<-colMeans(mAe_logit_WB_3)
MAE_average_over_50_runs[,10]<-colMeans(mAe_logit_WOB_3)
MAE_average_over_50_runs[,11]<-colMeans(mAe_logit_WOBR_3)
MAE_average_over_50_runs[,12]<-colMeans(mAe_LASSO_C_3)
MAE_average_over_50_runs[,13]<-colMeans(mAe_LASSO_W_3)
MAE_average_over_50_runs[,14]<-colMeans(mAe_LASSO_WO_3)
MAE_average_over_50_runs[,15]<-colMeans(mAe_LASSO_B_3)
MAE_average_over_50_runs[,16]<-colMeans(mAe_LASSO_BR_3)
MAE_average_over_50_runs[,17]<-colMeans(mAe_LASSO_WB_3)
MAE_average_over_50_runs[,18]<-colMeans(mAe_LASSO_WOB_3)
MAE_average_over_50_runs[,19]<-colMeans(mAe_LASSO_WOBR_3)
MAE_average_over_50_runs[,20]<-colMeans(mAe_RF_C_3)
MAE_average_over_50_runs[,21]<-colMeans(mAe_RF_W_3)
MAE_average_over_50_runs[,22]<-colMeans(mAe_RF_WO_3)
MAE_average_over_50_runs[,23]<-colMeans(mAe_RF_B_3)
MAE_average_over_50_runs[,24]<-colMeans(mAe_RF_BR_3)
MAE_average_over_50_runs[,25]<-colMeans(mAe_RF_WB_3)
MAE_average_over_50_runs[,26]<-colMeans(mAe_RF_WOB_3)
MAE_average_over_50_runs[,27]<-colMeans(mAe_RF_WOBR_3)

AUC_average_over_50_runs[,1]<-colMeans(auc_BDM_3)
AUC_average_over_50_runs[,2]<-colMeans(auc_BDM_GoS)
AUC_average_over_50_runs[,3]<-colMeans(auc_Prob)
AUC_average_over_50_runs[,4]<-colMeans(auc_logit_C_3)
AUC_average_over_50_runs[,5]<-colMeans(auc_logit_W_3)
AUC_average_over_50_runs[,6]<-colMeans(auc_logit_WO_3)
AUC_average_over_50_runs[,7]<-colMeans(auc_logit_B_3)
AUC_average_over_50_runs[,8]<-colMeans(auc_logit_BR_3)
AUC_average_over_50_runs[,9]<-colMeans(auc_logit_WB_3)
AUC_average_over_50_runs[,10]<-colMeans(auc_logit_WOB_3)
AUC_average_over_50_runs[,11]<-colMeans(auc_logit_WOBR_3)
AUC_average_over_50_runs[,12]<-colMeans(auc_LASSO_C_3)
AUC_average_over_50_runs[,13]<-colMeans(auc_LASSO_W_3)
AUC_average_over_50_runs[,14]<-colMeans(auc_LASSO_WO_3)
AUC_average_over_50_runs[,15]<-colMeans(auc_LASSO_B_3)
AUC_average_over_50_runs[,16]<-colMeans(auc_LASSO_BR_3)
AUC_average_over_50_runs[,17]<-colMeans(auc_LASSO_WB_3)
AUC_average_over_50_runs[,18]<-colMeans(auc_LASSO_WOB_3)
AUC_average_over_50_runs[,19]<-colMeans(auc_LASSO_WOBR_3)
AUC_average_over_50_runs[,20]<-colMeans(auc_RF_C_3)
AUC_average_over_50_runs[,21]<-colMeans(auc_RF_W_3)
AUC_average_over_50_runs[,22]<-colMeans(auc_RF_WO_3)
AUC_average_over_50_runs[,23]<-colMeans(auc_RF_B_3)
AUC_average_over_50_runs[,24]<-colMeans(auc_RF_BR_3)
AUC_average_over_50_runs[,25]<-colMeans(auc_RF_WB_3)
AUC_average_over_50_runs[,26]<-colMeans(auc_RF_WOB_3)
AUC_average_over_50_runs[,27]<-colMeans(auc_RF_WOBR_3)

Bi_Dev_average_over_50_runs[,1]<-colMeans(bi_BDM_3)
Bi_Dev_average_over_50_runs[,2]<-colMeans(bi_BDM_GoS)
Bi_Dev_average_over_50_runs[,3]<-colMeans(bi_Prob)
Bi_Dev_average_over_50_runs[,4]<-colMeans(bi_logit_C_3)
Bi_Dev_average_over_50_runs[,5]<-colMeans(bi_logit_W_3)
Bi_Dev_average_over_50_runs[,6]<-colMeans(bi_logit_WO_3)
Bi_Dev_average_over_50_runs[,7]<-colMeans(bi_logit_B_3)
Bi_Dev_average_over_50_runs[,8]<-colMeans(bi_logit_BR_3)
Bi_Dev_average_over_50_runs[,9]<-colMeans(bi_logit_WB_3)
Bi_Dev_average_over_50_runs[,10]<-colMeans(bi_logit_WOB_3)
Bi_Dev_average_over_50_runs[,11]<-colMeans(bi_logit_WOBR_3)
Bi_Dev_average_over_50_runs[,12]<-colMeans(bi_LASSO_C_3)
Bi_Dev_average_over_50_runs[,13]<-colMeans(bi_LASSO_W_3)
Bi_Dev_average_over_50_runs[,14]<-colMeans(bi_LASSO_WO_3)
Bi_Dev_average_over_50_runs[,15]<-colMeans(bi_LASSO_B_3)
Bi_Dev_average_over_50_runs[,16]<-colMeans(bi_LASSO_BR_3)
Bi_Dev_average_over_50_runs[,17]<-colMeans(bi_LASSO_WB_3)
Bi_Dev_average_over_50_runs[,18]<-colMeans(bi_LASSO_WOB_3)
Bi_Dev_average_over_50_runs[,19]<-colMeans(bi_LASSO_WOBR_3)
Bi_Dev_average_over_50_runs[,20]<-colMeans(bi_RF_C_3)
Bi_Dev_average_over_50_runs[,21]<-colMeans(bi_RF_W_3)
Bi_Dev_average_over_50_runs[,22]<-colMeans(bi_RF_WO_3)
Bi_Dev_average_over_50_runs[,23]<-colMeans(bi_RF_B_3)
Bi_Dev_average_over_50_runs[,24]<-colMeans(bi_RF_BR_3)
Bi_Dev_average_over_50_runs[,25]<-colMeans(bi_RF_WB_3)
Bi_Dev_average_over_50_runs[,26]<-colMeans(bi_RF_WOB_3)
Bi_Dev_average_over_50_runs[,27]<-colMeans(bi_RF_WOBR_3)

Accuracy_average_over_50_runs[,1]<-colMeans(ACC_BDM)
Accuracy_average_over_50_runs[,2]<-colMeans(ACC_BDM_GoS)
Accuracy_average_over_50_runs[,3]<-colMeans(ACC_Prob)
Accuracy_average_over_50_runs[,4]<-colMeans(ACC_logit_C)
Accuracy_average_over_50_runs[,5]<-colMeans(ACC_logit_W)
Accuracy_average_over_50_runs[,6]<-colMeans(ACC_logit_WO)
Accuracy_average_over_50_runs[,7]<-colMeans(ACC_logit_B)
Accuracy_average_over_50_runs[,8]<-colMeans(ACC_logit_BR)
Accuracy_average_over_50_runs[,9]<-colMeans(ACC_logit_WB)
Accuracy_average_over_50_runs[,10]<-colMeans(ACC_logit_WOB)
Accuracy_average_over_50_runs[,11]<-colMeans(ACC_logit_WOBR)
Accuracy_average_over_50_runs[,12]<-colMeans(ACC_LASSO_C)
Accuracy_average_over_50_runs[,13]<-colMeans(ACC_LASSO_W)
Accuracy_average_over_50_runs[,14]<-colMeans(ACC_LASSO_WO)
Accuracy_average_over_50_runs[,15]<-colMeans(ACC_LASSO_B)
Accuracy_average_over_50_runs[,16]<-colMeans(ACC_LASSO_BR)
Accuracy_average_over_50_runs[,17]<-colMeans(ACC_LASSO_WB)
Accuracy_average_over_50_runs[,18]<-colMeans(ACC_LASSO_WOB)
Accuracy_average_over_50_runs[,19]<-colMeans(ACC_LASSO_WOBR)
Accuracy_average_over_50_runs[,20]<-colMeans(ACC_RF_C)
Accuracy_average_over_50_runs[,21]<-colMeans(ACC_RF_W)
Accuracy_average_over_50_runs[,22]<-colMeans(ACC_RF_WO)
Accuracy_average_over_50_runs[,23]<-colMeans(ACC_RF_B)
Accuracy_average_over_50_runs[,24]<-colMeans(ACC_RF_BR)
Accuracy_average_over_50_runs[,25]<-colMeans(ACC_RF_WB)
Accuracy_average_over_50_runs[,26]<-colMeans(ACC_RF_WOB)
Accuracy_average_over_50_runs[,27]<-colMeans(ACC_RF_WOBR)


False_P_average_over_50_runs[,1]<-colMeans(FP_BDM)
False_P_average_over_50_runs[,2]<-colMeans(FP_BDM_GoS)
False_P_average_over_50_runs[,3]<-colMeans(FP_Prob)
False_P_average_over_50_runs[,4]<-colMeans(FP_logit_C)
False_P_average_over_50_runs[,5]<-colMeans(FP_logit_W)
False_P_average_over_50_runs[,6]<-colMeans(FP_logit_WO)
False_P_average_over_50_runs[,7]<-colMeans(FP_logit_B)
False_P_average_over_50_runs[,8]<-colMeans(FP_logit_BR)
False_P_average_over_50_runs[,9]<-colMeans(FP_logit_WB)
False_P_average_over_50_runs[,10]<-colMeans(FP_logit_WOB)
False_P_average_over_50_runs[,11]<-colMeans(FP_logit_WOBR)
False_P_average_over_50_runs[,12]<-colMeans(FP_LASSO_C)
False_P_average_over_50_runs[,13]<-colMeans(FP_LASSO_W)
False_P_average_over_50_runs[,14]<-colMeans(FP_LASSO_WO)
False_P_average_over_50_runs[,15]<-colMeans(FP_LASSO_B)
False_P_average_over_50_runs[,16]<-colMeans(FP_LASSO_BR)
False_P_average_over_50_runs[,17]<-colMeans(FP_LASSO_WB)
False_P_average_over_50_runs[,18]<-colMeans(FP_LASSO_WOB)
False_P_average_over_50_runs[,19]<-colMeans(FP_LASSO_WOBR)
False_P_average_over_50_runs[,20]<-colMeans(FP_RF_C)
False_P_average_over_50_runs[,21]<-colMeans(FP_RF_W)
False_P_average_over_50_runs[,22]<-colMeans(FP_RF_WO)
False_P_average_over_50_runs[,23]<-colMeans(FP_RF_B)
False_P_average_over_50_runs[,24]<-colMeans(FP_RF_BR)
False_P_average_over_50_runs[,25]<-colMeans(FP_RF_WB)
False_P_average_over_50_runs[,26]<-colMeans(FP_RF_WOB)
False_P_average_over_50_runs[,27]<-colMeans(FP_RF_WOBR)


False_N_average_over_50_runs[,1]<-colMeans(FN_BDM)
False_N_average_over_50_runs[,2]<-colMeans(FN_BDM_GoS)
False_N_average_over_50_runs[,3]<-colMeans(FN_Prob)
False_N_average_over_50_runs[,4]<-colMeans(FN_logit_C)
False_N_average_over_50_runs[,5]<-colMeans(FN_logit_W)
False_N_average_over_50_runs[,6]<-colMeans(FN_logit_WO)
False_N_average_over_50_runs[,7]<-colMeans(FN_logit_B)
False_N_average_over_50_runs[,8]<-colMeans(FN_logit_BR)
False_N_average_over_50_runs[,9]<-colMeans(FN_logit_WB)
False_N_average_over_50_runs[,10]<-colMeans(FN_logit_WOB)
False_N_average_over_50_runs[,11]<-colMeans(FN_logit_WOBR)
False_N_average_over_50_runs[,12]<-colMeans(FN_LASSO_C)
False_N_average_over_50_runs[,13]<-colMeans(FN_LASSO_W)
False_N_average_over_50_runs[,14]<-colMeans(FN_LASSO_WO)
False_N_average_over_50_runs[,15]<-colMeans(FN_LASSO_B)
False_N_average_over_50_runs[,16]<-colMeans(FN_LASSO_BR)
False_N_average_over_50_runs[,17]<-colMeans(FN_LASSO_WB)
False_N_average_over_50_runs[,18]<-colMeans(FN_LASSO_WOB)
False_N_average_over_50_runs[,19]<-colMeans(FN_LASSO_WOBR)
False_N_average_over_50_runs[,20]<-colMeans(FN_RF_C)
False_N_average_over_50_runs[,21]<-colMeans(FN_RF_W)
False_N_average_over_50_runs[,22]<-colMeans(FN_RF_WO)
False_N_average_over_50_runs[,23]<-colMeans(FN_RF_B)
False_N_average_over_50_runs[,24]<-colMeans(FN_RF_BR)
False_N_average_over_50_runs[,25]<-colMeans(FN_RF_WB)
False_N_average_over_50_runs[,26]<-colMeans(FN_RF_WOB)
False_N_average_over_50_runs[,27]<-colMeans(FN_RF_WOBR)


Precision_average_over_50_runs[,1]<-colMeans(PREC_BDM)
Precision_average_over_50_runs[,2]<-colMeans(PREC_BDM_GoS)
Precision_average_over_50_runs[,3]<-colMeans(PREC_Prob)
Precision_average_over_50_runs[,4]<-colMeans(PREC_logit_C)
Precision_average_over_50_runs[,5]<-colMeans(PREC_logit_W)
Precision_average_over_50_runs[,6]<-colMeans(PREC_logit_WO)
Precision_average_over_50_runs[,7]<-colMeans(PREC_logit_B)
Precision_average_over_50_runs[,8]<-colMeans(PREC_logit_BR)
Precision_average_over_50_runs[,9]<-colMeans(PREC_logit_WB)
Precision_average_over_50_runs[,10]<-colMeans(PREC_logit_WOB)
Precision_average_over_50_runs[,11]<-colMeans(PREC_logit_WOBR)
Precision_average_over_50_runs[,12]<-colMeans(PREC_LASSO_C)
Precision_average_over_50_runs[,13]<-colMeans(PREC_LASSO_W)
Precision_average_over_50_runs[,14]<-colMeans(PREC_LASSO_WO)
Precision_average_over_50_runs[,15]<-colMeans(PREC_LASSO_B)
Precision_average_over_50_runs[,16]<-colMeans(PREC_LASSO_BR)
Precision_average_over_50_runs[,17]<-colMeans(PREC_LASSO_WB)
Precision_average_over_50_runs[,18]<-colMeans(PREC_LASSO_WOB)
Precision_average_over_50_runs[,19]<-colMeans(PREC_LASSO_WOBR)
Precision_average_over_50_runs[,20]<-colMeans(PREC_RF_C)
Precision_average_over_50_runs[,21]<-colMeans(PREC_RF_W)
Precision_average_over_50_runs[,22]<-colMeans(PREC_RF_WO)
Precision_average_over_50_runs[,23]<-colMeans(PREC_RF_B)
Precision_average_over_50_runs[,24]<-colMeans(PREC_RF_BR)
Precision_average_over_50_runs[,25]<-colMeans(PREC_RF_WB)
Precision_average_over_50_runs[,26]<-colMeans(PREC_RF_WOB)
Precision_average_over_50_runs[,27]<-colMeans(PREC_RF_WOBR)


MSE_average_over_50_runs <-  MSE_average_over_50_runs[-c(1:23),]
MAE_average_over_50_runs <-  MAE_average_over_50_runs[-c(1:23),]
AUC_average_over_50_runs <-  AUC_average_over_50_runs[-c(1:23),]
Bi_Dev_average_over_50_runs <-  Bi_Dev_average_over_50_runs[-c(1:23),]
Accuracy_average_over_50_runs <-  Accuracy_average_over_50_runs[-c(1:23),]
False_P_average_over_50_runs <-  False_P_average_over_50_runs[-c(1:23),]
False_N_average_over_50_runs <-  False_N_average_over_50_runs[-c(1:23),]
Precision_average_over_50_runs <-  Precision_average_over_50_runs[-c(1:23),]
SE_of_MSEs_largest_set<- SE_of_MSEs_largest_set[-c(1:23),]

#Create the table of each model and summary tables of all the models 


write.csv(mse_LASSO_C_3,"mse_LASSO_C_3.csv")
write.csv(mAe_LASSO_C_3,"mAe_LASSO_C_3.csv")
write.csv(auc_LASSO_C_3,"auc_LASSO_C_3.csv")
write.csv(bi_LASSO_C_3,"bi_LASSO_C_3.csv")
write.csv(mse_LASSO_W_3,"mse_LASSO_W_3.csv")
write.csv(mAe_LASSO_W_3,"mAe_LASSO_W_3.csv")
write.csv(auc_LASSO_W_3,"auc_LASSO_W_3.csv")
write.csv(bi_LASSO_W_3,"bi_LASSO_W_3.csv")
write.csv(mse_LASSO_WO_3,"mse_LASSO_WO_3.csv")
write.csv(mAe_LASSO_WO_3,"mAe_LASSO_WO_3.csv")
write.csv(auc_LASSO_WO_3,"auc_LASSO_WO_3.csv")
write.csv(bi_LASSO_WO_3,"bi_LASSO_WO_3.csv")
write.csv(mse_LASSO_B_3,"mse_LASSO_B_3.csv")
write.csv(mAe_LASSO_B_3,"mAe_LASSO_B_3.csv")
write.csv(auc_LASSO_B_3,"auc_LASSO_B_3.csv")
write.csv(bi_LASSO_B_3,"bi_LASSO_B_3.csv")
write.csv(mse_LASSO_BR_3,"mse_LASSO_BR_3.csv")
write.csv(mAe_LASSO_BR_3,"mAe_LASSO_BR_3.csv")
write.csv(auc_LASSO_BR_3,"auc_LASSO_BR_3.csv")
write.csv(bi_LASSO_BR_3,"bi_LASSO_BR_3.csv")
write.csv(mse_LASSO_WB_3,"mse_LASSO_WB_3.csv")
write.csv(mAe_LASSO_WB_3,"mAe_LASSO_WB_3.csv")
write.csv(auc_LASSO_WB_3,"auc_LASSO_WB_3.csv")
write.csv(bi_LASSO_WB_3,"bi_LASSO_WB_3.csv")
write.csv(mse_LASSO_WOB_3,"mse_LASSO_WOB_3.csv")
write.csv(mAe_LASSO_WOB_3,"mAe_LASSO_WOB_3.csv")
write.csv(auc_LASSO_WOB_3,"auc_LASSO_WOB_3.csv")
write.csv(bi_LASSO_WOB_3,"bi_LASSO_WOB_3.csv")
write.csv(mse_LASSO_WOBR_3,"mse_LASSO_WOBR_3.csv")
write.csv(mAe_LASSO_WOBR_3,"mAe_LASSO_WOBR_3.csv")
write.csv(auc_LASSO_WOBR_3,"auc_LASSO_WOBR_3.csv")
write.csv(bi_LASSO_WOBR_3,"bi_LASSO_WOBR_3.csv")
write.csv(mse_RF_C_3,"mse_RF_C_3.csv")
write.csv(mAe_RF_C_3,"mAe_RF_C_3.csv")
write.csv(auc_RF_C_3,"auc_RF_C_3.csv")
write.csv(bi_RF_C_3,"bi_RF_C_3.csv")
write.csv(mse_RF_W_3,"mse_RF_W_3.csv")
write.csv(mAe_RF_W_3,"mAe_RF_W_3.csv")
write.csv(auc_RF_W_3,"auc_RF_W_3.csv")
write.csv(bi_RF_W_3,"bi_RF_W_3.csv")
write.csv(mse_RF_WO_3,"mse_RF_WO_3.csv")
write.csv(mAe_RF_WO_3,"mAe_RF_WO_3.csv")
write.csv(auc_RF_WO_3,"auc_RF_WO_3.csv")
write.csv(bi_RF_WO_3,"bi_RF_WO_3.csv")
write.csv(mse_RF_B_3,"mse_RF_B_3.csv")
write.csv(mAe_RF_B_3,"mAe_RF_B_3.csv")
write.csv(auc_RF_B_3,"auc_RF_B_3.csv")
write.csv(bi_RF_B_3,"bi_RF_B_3.csv")
write.csv(mse_RF_BR_3,"mse_RF_BR_3.csv")
write.csv(mAe_RF_BR_3,"mAe_RF_BR_3.csv")
write.csv(auc_RF_BR_3,"auc_RF_BR_3.csv")
write.csv(bi_RF_BR_3,"bi_RF_BR_3.csv")
write.csv(mse_RF_WB_3,"mse_RF_WB_3.csv")
write.csv(mAe_RF_WB_3,"mAe_RF_WB_3.csv")
write.csv(auc_RF_WB_3,"auc_RF_WB_3.csv")
write.csv(bi_RF_WB_3,"bi_RF_WB_3.csv")
write.csv(mse_RF_WOB_3,"mse_RF_WOB_3.csv")
write.csv(mAe_RF_WOB_3,"mAe_RF_WOB_3.csv")
write.csv(auc_RF_WOB_3,"auc_RF_WOB_3.csv")
write.csv(bi_RF_WOB_3,"bi_RF_WOB_3.csv")
write.csv(mse_RF_WOBR_3,"mse_RF_WOBR_3.csv")
write.csv(mAe_RF_WOBR_3,"mAe_RF_WOBR_3.csv")
write.csv(auc_RF_WOBR_3,"auc_RF_WOBR_3.csv")
write.csv(bi_RF_WOBR_3,"bi_RF_WOBR_3.csv")
write.csv(mse_logit_C_3,"mse_logit_C_3.csv")
write.csv(mAe_logit_C_3,"mAe_logit_C_3.csv")
write.csv(auc_logit_C_3,"auc_logit_C_3.csv")
write.csv(bi_logit_C_3,"bi_logit_C_3.csv")
write.csv(mse_logit_W_3,"mse_logit_W_3.csv")
write.csv(mAe_logit_W_3,"mAe_logit_W_3.csv")
write.csv(auc_logit_W_3,"auc_logit_W_3.csv")
write.csv(bi_logit_W_3,"bi_logit_W_3.csv")
write.csv(mse_logit_WO_3,"mse_logit_WO_3.csv")
write.csv(mAe_logit_WO_3,"mAe_logit_WO_3.csv")
write.csv(auc_logit_WO_3,"auc_logit_WO_3.csv")
write.csv(bi_logit_WO_3,"bi_logit_WO_3.csv")
write.csv(mse_logit_B_3,"mse_logit_B_3.csv")
write.csv(mAe_logit_B_3,"mAe_logit_B_3.csv")
write.csv(auc_logit_B_3,"auc_logit_B_3.csv")
write.csv(bi_logit_B_3,"bi_logit_B_3.csv")
write.csv(mse_logit_BR_3,"mse_logit_BR_3.csv")
write.csv(mAe_logit_BR_3,"mAe_logit_BR_3.csv")
write.csv(auc_logit_BR_3,"auc_logit_BR_3.csv")
write.csv(bi_logit_BR_3,"bi_logit_BR_3.csv")
write.csv(mse_logit_WB_3,"mse_logit_WB_3.csv")
write.csv(mAe_logit_WB_3,"mAe_logit_WB_3.csv")
write.csv(auc_logit_WB_3,"auc_logit_WB_3.csv")
write.csv(bi_logit_WB_3,"bi_logit_WB_3.csv")
write.csv(mse_logit_WOB_3,"mse_logit_WOB_3.csv")
write.csv(mAe_logit_WOB_3,"mAe_logit_WOB_3.csv")
write.csv(auc_logit_WOB_3,"auc_logit_WOB_3.csv")
write.csv(bi_logit_WOB_3,"bi_logit_WOB_3.csv")
write.csv(mse_logit_WOBR_3,"mse_logit_WOBR_3.csv")
write.csv(mAe_logit_WOBR_3,"mAe_logit_WOBR_3.csv")
write.csv(auc_logit_WOBR_3,"auc_logit_WOBR_3.csv")
write.csv(bi_logit_WOBR_3,"bi_logit_WOBR_3.csv")
write.csv(mse_BDM_3,"mse_BDM_3.csv")
write.csv(mAe_BDM_3,"mAe_BDM_3.csv")
write.csv(auc_BDM_3,"auc_BDM_3.csv")
write.csv(bi_BDM_3,"bi_BDM_3.csv")
write.csv(mse_Prob,"mse_Prob3.csv")
write.csv(mAe_Prob,"mAe_Prob3.csv")
write.csv(auc_Prob,"auc_Prob3.csv")
write.csv(bi_Prob,"bi_Prob3.csv")
write.csv(ACC_LASSO_C,"ACC_LASSO_C3.csv")
write.csv(FP_LASSO_C,"FP_LASSO_C3.csv")
write.csv(FN_LASSO_C,"FN_LASSO_C3.csv")
write.csv(PREC_LASSO_C,"PREC_LASSO_C3.csv")
write.csv(ACC_LASSO_W,"ACC_LASSO_W3.csv")
write.csv(FP_LASSO_W,"FP_LASSO_W3.csv")
write.csv(FN_LASSO_W,"FN_LASSO_W3.csv")
write.csv(PREC_LASSO_W,"PREC_LASSO_W3.csv")
write.csv(ACC_LASSO_WO,"ACC_LASSO_WO3.csv")
write.csv(FP_LASSO_WO,"FP_LASSO_WO3.csv")
write.csv(FN_LASSO_WO,"FN_LASSO_WO3.csv")
write.csv(PREC_LASSO_WO,"PREC_LASSO_WO3.csv")
write.csv(ACC_LASSO_B,"ACC_LASSO_B3.csv")
write.csv(FP_LASSO_B,"FP_LASSO_B3.csv")
write.csv(FN_LASSO_B,"FN_LASSO_B3.csv")
write.csv(PREC_LASSO_B,"PREC_LASSO_B3.csv")
write.csv(ACC_LASSO_BR,"ACC_LASSO_BR3.csv")
write.csv(FP_LASSO_BR,"FP_LASSO_BR3.csv")
write.csv(FN_LASSO_BR,"FN_LASSO_BR3.csv")
write.csv(PREC_LASSO_BR,"PREC_LASSO_BR3.csv")
write.csv(ACC_LASSO_WB,"ACC_LASSO_WB3.csv")
write.csv(FP_LASSO_WB,"FP_LASSO_WB3.csv")
write.csv(FN_LASSO_WB,"FN_LASSO_WB3.csv")
write.csv(PREC_LASSO_WB,"PREC_LASSO_WB3.csv")
write.csv(ACC_LASSO_WOB,"ACC_LASSO_WOB3.csv")
write.csv(FP_LASSO_WOB,"FP_LASSO_WOB3.csv")
write.csv(FN_LASSO_WOB,"FN_LASSO_WOB3.csv")
write.csv(PREC_LASSO_WOB,"PREC_LASSO_WOB3.csv")
write.csv(ACC_LASSO_WOBR,"ACC_LASSO_WOBR3.csv")
write.csv(FP_LASSO_WOBR,"FP_LASSO_WOBR3.csv")
write.csv(FN_LASSO_WOBR,"FN_LASSO_WOBR3.csv")
write.csv(PREC_LASSO_WOBR,"PREC_LASSO_WOBR3.csv")
write.csv(ACC_RF_C,"ACC_RF_C3.csv")
write.csv(FP_RF_C,"FP_RF_C3.csv")
write.csv(FN_RF_C,"FN_RF_C3.csv")
write.csv(PREC_RF_C,"PREC_RF_C3.csv")
write.csv(ACC_RF_W,"ACC_RF_W3.csv")
write.csv(FP_RF_W,"FP_RF_W3.csv")
write.csv(FN_RF_W,"FN_RF_W3.csv")
write.csv(PREC_RF_W,"PREC_RF_W3.csv")
write.csv(ACC_RF_WO,"ACC_RF_WO3.csv")
write.csv(FP_RF_WO,"FP_RF_WO3.csv")
write.csv(FN_RF_WO,"FN_RF_WO3.csv")
write.csv(PREC_RF_WO,"PREC_RF_WO3.csv")
write.csv(ACC_RF_B,"ACC_RF_B3.csv")
write.csv(FP_RF_B,"FP_RF_B3.csv")
write.csv(FN_RF_B,"FN_RF_B3.csv")
write.csv(PREC_RF_B,"PREC_RF_B3.csv")
write.csv(ACC_RF_BR,"ACC_RF_BR3.csv")
write.csv(FP_RF_BR,"FP_RF_BR3.csv")
write.csv(FN_RF_BR,"FN_RF_BR3.csv")
write.csv(PREC_RF_BR,"PREC_RF_BR3.csv")
write.csv(ACC_RF_WB,"ACC_RF_WB3.csv")
write.csv(FP_RF_WB,"FP_RF_WB3.csv")
write.csv(FN_RF_WB,"FN_RF_WB3.csv")
write.csv(PREC_RF_WB,"PREC_RF_WB3.csv")
write.csv(ACC_RF_WOB,"ACC_RF_WOB3.csv")
write.csv(FP_RF_WOB,"FP_RF_WOB3.csv")
write.csv(FN_RF_WOB,"FN_RF_WOB3.csv")
write.csv(PREC_RF_WOB,"PREC_RF_WOB3.csv")
write.csv(ACC_RF_WOBR,"ACC_RF_WOBR3.csv")
write.csv(FP_RF_WOBR,"FP_RF_WOBR3.csv")
write.csv(FN_RF_WOBR,"FN_RF_WOBR3.csv")
write.csv(PREC_RF_WOBR,"PREC_RF_WOBR3.csv")
write.csv(ACC_logit_C,"ACC_logit_C3.csv")
write.csv(FP_logit_C,"FP_logit_C3.csv")
write.csv(FN_logit_C,"FN_logit_C3.csv")
write.csv(PREC_logit_C,"PREC_logit_C3.csv")
write.csv(ACC_logit_W,"ACC_logit_W3.csv")
write.csv(FP_logit_W,"FP_logit_W3.csv")
write.csv(FN_logit_W,"FN_logit_W3.csv")
write.csv(PREC_logit_W,"PREC_logit_W3.csv")
write.csv(ACC_logit_WO,"ACC_logit_WO3.csv")
write.csv(FP_logit_WO,"FP_logit_WO3.csv")
write.csv(FN_logit_WO,"FN_logit_WO3.csv")
write.csv(PREC_logit_WO,"PREC_logit_WO3.csv")
write.csv(ACC_logit_B,"ACC_logit_B3.csv")
write.csv(FP_logit_B,"FP_logit_B3.csv")
write.csv(FN_logit_B,"FN_logit_B3.csv")
write.csv(PREC_logit_B,"PREC_logit_B3.csv")
write.csv(ACC_logit_BR,"ACC_logit_BR3.csv")
write.csv(FP_logit_BR,"FP_logit_BR3.csv")
write.csv(FN_logit_BR,"FN_logit_BR3.csv")
write.csv(PREC_logit_BR,"PREC_logit_BR3.csv")
write.csv(ACC_logit_WB,"ACC_logit_WB3.csv")
write.csv(FP_logit_WB,"FP_logit_WB3.csv")
write.csv(FN_logit_WB,"FN_logit_WB3.csv")
write.csv(PREC_logit_WB,"PREC_logit_WB3.csv")
write.csv(ACC_logit_WOB,"ACC_logit_WOB3.csv")
write.csv(FP_logit_WOB,"FP_logit_WOB3.csv")
write.csv(FN_logit_WOB,"FN_logit_WOB3.csv")
write.csv(PREC_logit_WOB,"PREC_logit_WOB3.csv")
write.csv(ACC_logit_WOBR,"ACC_logit_WOBR3.csv")
write.csv(FP_logit_WOBR,"FP_logit_WOBR3.csv")
write.csv(FN_logit_WOBR,"FN_logit_WOBR3.csv")
write.csv(PREC_logit_WOBR,"PREC_logit_WOBR3.csv")
write.csv(ACC_BDM,"ACC_BDM3.csv")
write.csv(FP_BDM,"FP_BDM3.csv")
write.csv(FN_BDM,"FN_BDM3.csv")
write.csv(PREC_BDM,"PREC_BDM3.csv")
write.csv(ACC_Prob,"ACC_Prob3.csv")
write.csv(FP_Prob,"FP_Prob3.csv")
write.csv(FN_Prob,"FN_Prob3.csv")
write.csv(PREC_Prob,"PREC_Prob3.csv")
write.csv(mse_BDM_GoS,"mse_BDM_GoS3.csv")
write.csv(mAe_BDM_GoS,"mAe_BDM_GoS3.csv")
write.csv(auc_BDM_GoS,"auc_BDM_GoS3.csv")
write.csv(bi_BDM_GoS,"bi_BDM_GoS3.csv")
write.csv(ACC_BDM_GoS,"ACC_BDM_GoS3.csv")
write.csv(FP_BDM_GoS,"FP_BDM_GoS3.csv")
write.csv(FN_BDM_GoS,"FN_BDM_GoS3.csv")
write.csv(PREC_BDM_GoS,"PREC_BDM_GoS3.csv")

write.csv(MSE_average_over_50_runs,"MSE_average_over_50_runs_3.csv")
write.csv(MAE_average_over_50_runs,"MAE_average_over_50_runs_3.csv")
write.csv(AUC_average_over_50_runs,"AUC_average_over_50_runs_3.csv")
write.csv(Bi_Dev_average_over_50_runs,"Bi_Dev_average_over_50_runs_3.csv")
write.csv(Accuracy_average_over_50_runs,"Accuracy_average_over_50_runs_3.csv")
write.csv(False_P_average_over_50_runs,"False_P_average_over_50_runs_3.csv")
write.csv(False_N_average_over_50_runs,"False_N_average_over_50_runs_3.csv")
write.csv(Precision_average_over_50_runs,"Precision_average_over_50_runs_3.csv")
write.csv(SE_of_MSEs_largest_set,"SE_of_MSEs_largest_set_3.csv")


##Figure 2(a)

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"

#Create food names 
newdata$food_name[newdata$item_id ==1]<-"BC"	
newdata$food_name[newdata$item_id ==2]<-"CM"	
newdata$food_name[newdata$item_id ==3]<-"CK"	
newdata$food_name[newdata$item_id ==4]<-"GC"	
newdata$food_name[newdata$item_id ==5]<-"GB"	
newdata$food_name[newdata$item_id ==6]<-"HS"	
newdata$food_name[newdata$item_id ==7]<-"JP"	
newdata$food_name[newdata$item_id ==8]<-"KN"	
newdata$food_name[newdata$item_id ==9]<-"LC"	
newdata$food_name[newdata$item_id ==10]<-"NG"	
newdata$food_name[newdata$item_id ==11]<-"NM"	
newdata$food_name[newdata$item_id ==12]<-"NB"	
newdata$food_name[newdata$item_id ==13]<-"NV"	
newdata$food_name[newdata$item_id ==14]<-"OP"	
newdata$food_name[newdata$item_id ==15]<-"PC"	
newdata$food_name[newdata$item_id ==16]<-"PO"	
newdata$food_name[newdata$item_id ==17]<-"RB"	
newdata$food_name[newdata$item_id ==18]<-"SB"	
newdata$food_name[newdata$item_id ==19]<-"SF"	
newdata$food_name[newdata$item_id ==20]<-"VC"	

# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/2a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

boxplot(wtp~reorder(food_name,wtp,median),data=newdata, main="WTP for Each Item ", xlab="Items", ylab="WTP", las = 2, col="white")

dev.off()




##Figure 2(b)

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"

#Create food names 
newdata$food_name[newdata$item_id ==1]<-"BC"	
newdata$food_name[newdata$item_id ==2]<-"CM"	
newdata$food_name[newdata$item_id ==3]<-"CK"	
newdata$food_name[newdata$item_id ==4]<-"GC"	
newdata$food_name[newdata$item_id ==5]<-"GB"	
newdata$food_name[newdata$item_id ==6]<-"HS"	
newdata$food_name[newdata$item_id ==7]<-"JP"	
newdata$food_name[newdata$item_id ==8]<-"KN"	
newdata$food_name[newdata$item_id ==9]<-"LC"	
newdata$food_name[newdata$item_id ==10]<-"NG"	
newdata$food_name[newdata$item_id ==11]<-"NM"	
newdata$food_name[newdata$item_id ==12]<-"NB"	
newdata$food_name[newdata$item_id ==13]<-"NV"	
newdata$food_name[newdata$item_id ==14]<-"OP"	
newdata$food_name[newdata$item_id ==15]<-"PC"	
newdata$food_name[newdata$item_id ==16]<-"PO"	
newdata$food_name[newdata$item_id ==17]<-"RB"	
newdata$food_name[newdata$item_id ==18]<-"SB"	
newdata$food_name[newdata$item_id ==19]<-"SF"	
newdata$food_name[newdata$item_id ==20]<-"VC"	

# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/2b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

boxplot(wtp~reorder(subj_idx,wtp,median),data=newdata, main="WTP for Each Individual ", xlab="", ylab="WTP", xaxt='n', las = 2, col="white")
title(xlab="Individuals", line=0.5, xaxt='n')

dev.off()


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


## After running the code for main analyses, import the output files 

MSE_RAW <-read.csv("MSE_average_over_50_runs.csv")
AUC_RAW <-read.csv("AUC_average_over_50_runs.csv")
MSE_RAW <-MSE_RAW[,c(-1)]
AUC_RAW <-AUC_RAW[,c(-1)]


colnames(MSE_RAW) <- c("n","BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")
colnames(AUC_RAW) <- c("n","BDM","BDM_GoS","Prob(Buy)","logit(C)","logit(W)","logit(WO)","logit(B)","logit(BR)","logit(WB)","logit(WOB)","logit(WOBR)","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(BR)","lasso(WB)","lasso(WOB)","lasso(WOBR)","rf(C)","rf(W)","rf(WO)","rf(B)","rf(BR)","rf(WB)","rf(WOB)","rf(WOBR)")



#Figure 4(a)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","logit(W)","logit(WO)")]


#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","purple","purple")


pdf(file = "/Users/JAE JOON LEE/Documents/4a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.10, 0.25))+
  scale_y_continuous(breaks=c(0.10,0.125,0.15,0.175,0.2,0.225,0.25))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure 4(b)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","lasso(W)","lasso(WO)","rf(W)","rf(WO)")]


#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","red","red","blue","blue")


pdf(file = "/Users/JAE JOON LEE/Documents/4b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.10, 0.25))+
  scale_y_continuous(breaks=c(0.10,0.125,0.15,0.175,0.2,0.225,0.25))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()




#Figure 4(c)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","logit(B)")]


#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","purple")


pdf(file = "/Users/JAE JOON LEE/Documents/4c.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.10, 0.25))+
  scale_y_continuous(breaks=c(0.10,0.125,0.15,0.175,0.2,0.225,0.25))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure 4(d)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","lasso(B)", "rf(B)")]


#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","red","blue")


pdf(file = "/Users/JAE JOON LEE/Documents/4d.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.10, 0.25))+
  scale_y_continuous(breaks=c(0.10,0.125,0.15,0.175,0.2,0.225,0.25))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure 5(a)

msedata = MSE_RAW[, c("n","rf(C)","rf(W)","rf(WO)","rf(B)","rf(WB)","rf(WOB)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("blue","blue","blue","blue","blue","blue")

pdf(file = "C:/Users/JAE JOON LEE/Documents/5a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.08, 0.18))+
  scale_y_continuous(breaks=c(0.10, 0.12, 0.14, 0.16, 0.18))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure 5(b)

msedata = MSE_RAW[, c("n","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(WB)","lasso(WOB)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("red","red","red","red","red","red")

pdf(file = "C:/Users/JAE JOON LEE/Documents/5b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.08, 0.18))+
  scale_y_continuous(breaks=c(0.10, 0.12, 0.14, 0.16, 0.18))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure C4(a)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","logit(W)", "logit(WO)")]

#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","purple","purple")


pdf(file = "/Users/JAE JOON LEE/Documents/C4a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.1, 0.45))+
  scale_y_continuous(breaks=c(0.1, 0.15, 0.2, 0.25, 0.3, 0.35, 0.4, 0.45))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure C4(b)

msedata = MSE_RAW[, c("n","Prob(Buy)","BDM","BDM_GoS","logit(B)")]

#If you have not installed reshape2 package, please install it first:
#install.packages("reshape2")

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","black","black","purple")


pdf(file = "C:/Users/JAE JOON LEE/Documents/C4b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "MSE") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.1, 0.35))+
  scale_y_continuous(breaks=c(0.1, 0.15, 0.2, 0.25, 0.3, 0.35))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure C5(a)

msedata = AUC_RAW[, c("n","BDM","logit(W)","logit(WO)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","purple","purple")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C5a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.5, 0.95))+
  scale_y_continuous(breaks=c(0.5,0.6,0.7,0.8,0.9))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure C5(b)

msedata = AUC_RAW[, c("n","BDM","logit(B)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","purple")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C5b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.5, 0.95))+
  scale_y_continuous(breaks=c(0.5,0.6,0.7,0.8,0.9))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure C5(c)

msedata = AUC_RAW[, c("n","BDM","lasso(W)","lasso(WO)","rf(W)","rf(WO)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","red","red","blue","blue")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C5c.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.85, 0.94))+
  scale_y_continuous(breaks=c(0.86,0.88,0.90,0.92,0.94))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()




#Figure C5(d)

msedata = AUC_RAW[, c("n","BDM","lasso(B)","rf(B)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("black","red","blue")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C5d.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.85, 0.94))+
  scale_y_continuous(breaks=c(0.86,0.88,0.90,0.92,0.94))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()




#Figure C6(a)

msedata = AUC_RAW[, c("n","rf(C)","rf(W)","rf(WO)","rf(B)","rf(WB)","rf(WOB)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("blue","blue","blue","blue","blue","blue")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C6a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.80, 0.96))+
  scale_y_continuous(breaks=c(0.80,0.82,0.84,0.86,0.88,0.90,0.92,0.94,0.96))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()



#Figure C6(b)

msedata = AUC_RAW[, c("n","lasso(C)","lasso(W)","lasso(WO)","lasso(B)","lasso(WB)","lasso(WOB)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("red","red","red","red","red","red")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C6b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.80, 0.96))+
  scale_y_continuous(breaks=c(0.80,0.82,0.84,0.86,0.88,0.90,0.92,0.94,0.96))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure C7(a)

msedata = MSE_RAW[, c("n","rf(C)","rf(B)","rf(BR)","rf(WOB)","rf(WOBR)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("blue","blue","blue","blue","blue")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C7a.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.08, 0.18))+
  scale_y_continuous(breaks=c(0.10, 0.12, 0.14, 0.16, 0.18))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure C7(b)

msedata = MSE_RAW[, c("n","lasso(C)","lasso(B)","lasso(BR)","lasso(WOB)","lasso(WOBR)")]

library("reshape2")
mdata<-melt(msedata, id="n")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)
color_group <- c("red","red","red","red","red")

pdf(file = "C:/Users/JAE JOON LEE/Documents/C7b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(mdata, aes(x=n, y=value, color=Models)) +
  geom_line(aes(linetype=Models), size=0.5) +
  geom_point(aes(shape=Models),size=1.5)+
  scale_colour_manual(values=color_group)+
  labs(y = "AUC") + 
  labs(x ="samples")+
  coord_cartesian(ylim = c(0.08, 0.18))+
  scale_y_continuous(breaks=c(0.10, 0.12, 0.14, 0.16, 0.18))+
  theme(panel.background = element_blank())+
  theme(panel.border = element_rect(colour = "black", fill=NA, size=1))+
  theme(axis.title = element_text(size = 13), axis.text=element_text(size = 11))+
  theme(legend.title = element_blank(), legend.position="right")

dev.off()


#Figure 6 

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
#install.packages("dplyr")
#install.packages("reshape2")

library(caret)
library(glmnet)
library(randomForest)
library(pROC)
library(dismo)
library(gbm)
library(InformationValue)


q_yes_val_buy = mean(mydata$response_buy)

#Sampling from 5 stratification based on % of Buy decisions 

mydata_1<- subset(mydata, yes_percent <= 0.4125)
mydata_2<- subset(mydata, (yes_percent > 0.4125)&(yes_percent <= 0.5376))
mydata_3<- subset(mydata, (yes_percent > 0.5376)&(yes_percent <= 0.6100))
mydata_4<- subset(mydata, (yes_percent > 0.6100)&(yes_percent <= 0.6900))
mydata_5<- subset(mydata,yes_percent > 0.6900)

BDM <- matrix(0,440,50)
BDM_GoS <- matrix(0,440,50)
RF_WO <- matrix(0,440,50)
RF_B  <- matrix(0,440,50)
RF_WOB <- matrix(0,440,50)
DIFFERENCE <- matrix(0,440,50)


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
  
  #BDM
  
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, 1, 0)
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted2 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  BDM[,i] <-((y-pred)^2)
  
  #BDM_GoS
  #For Binomial deviance, I used 0.9999999999999999 instead of 1. 
  
  train_g.data = subset(train.data, train.data$wtp != train.data$price)
  train_g.data$predicted1 = ifelse(train_g.data$wtp > train_g.data$price, 1, 0)
  train_g.data$true = ifelse(train_g.data$response_buy == train_g.data$predicted1, 1, 0)
  bdm_true = mean(train_g.data$true)
  bdm_false = 1 - bdm_true
  
  test_q.data = test.data
  test_q.data$predicted1 = ifelse(test_q.data$wtp > test_q.data$price, bdm_true, 0)
  test_q.data$predicted2 = ifelse(test_q.data$wtp < test_q.data$price, bdm_false, 0)  
  sub_mean = subset(train.data, train.data$wtp == train.data$price)
  q_yes_val = mean(sub_mean$response_buy)
  test_q.data$predicted3 = ifelse(test_q.data$wtp == test_q.data$price, q_yes_val, 0)   
  test_q.data$predicted = test_q.data$predicted1 + test_q.data$predicted2 + test_q.data$predicted3
  y=test_q.data$response_buy 
  pred=test_q.data$predicted
  
  BDM_GoS[,i] <-((y-pred)^2)
  
  #rf(WO)
  
  rfx3 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,price,price2,price3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  mtry3 <- tuneRF(rfx3,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m3 <- mtry3[mtry3[, 2] == min(mtry3[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):wtp+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price,data=train.data, mtry=best.m3, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  
  RF_WO[,i] <-(predictions[,2]-y_test)^2
  
  
  #rf(B)	 
  
  rfx4 = subset(train.data, select = c(subj_idx,item_id,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry4 <- tuneRF(rfx4,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m4 <- mtry4[mtry4[, 2] == min(mtry4[, 2]), 1]
  rf <-randomForest(response_buy2~price2+price3+price*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m4, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  RF_B[,i] <-(predictions[,2]-y_test)^2
  
  
  #rf(WOB)
  
  rfx7 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))
  
  mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
  best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
  rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)
  predictions <- predict(object=rf, test.data, type='prob')
  y_test=test.data$response_buy
  
  RF_WOB[,i] <-(predictions[,2]-y_test)^2
  
  
  #Surplus (WTP-Price)
  DIFFERENCE[,i]<- test.data$wtp - test.data$price
}


BDM_row = c(BDM)
BDM_GoS_row = c(BDM_GoS)
WO_row = c(RF_WO)
B_row = c(RF_B)
WOB_row = c(RF_WOB)
Surplus_row = c(DIFFERENCE)


all_rows =as.matrix(cbind(Surplus_row,BDM_row,BDM_GoS_row,WO_row,B_row,WOB_row))
colnames(all_rows) <- c("difference","BDM","BDM_GoS","rf_WO","rf_B","rf_WOB")


data_all_rows<-as.data.frame(all_rows)

#Figure 6a

library(dplyr)
summary_fig6 <-data_all_rows %>%
  group_by(difference) %>%
  summarise(difference=mean(difference),BDM = mean(BDM), BDM_GoS=mean(BDM_GoS),rf_WO=mean(rf_WO),rf_B=mean(rf_B),rf_WOB=mean(rf_WOB))

colnames(summary_fig6) <- c("difference","BDM","BDM GoS","rf(WO)","rf(B)","rf(WOB)")

write.csv(summary_fig6,"summary_fig6.csv")

library("reshape2")
mdata<-melt(summary_fig6, id="difference")
colnames(mdata)[colnames(mdata)=="variable"] <- "Models"
library(ggplot2)

pdf(file = "/Users/JAE JOON LEE/Documents/6.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

color_group <- c("black","black","blue","blue","blue")
ggplot(data=mdata, aes(x=difference, y=value, group=Models, color=Models))+scale_colour_manual(values=color_group) + geom_line(aes(linetype=Models))+ geom_point(aes(shape=Models))+theme(panel.grid.major = element_blank(), panel.grid.minor = element_blank(),panel.background = element_blank(), axis.line = element_line(colour = "black"),legend.box.background = element_rect(color="gray", size=1)) + labs(y = "MSE") + labs(x = "WTP-Price") + scale_x_continuous(breaks = c(-3,-2,-1,0,1,2,3), limits = c(-3, 3))

dev.off()

#Figure 6b

difference2<-Surplus_row
difference2<-as.data.frame(difference2)

library(ggplot2)

pdf(file = "/Users/JAE JOON LEE/Documents/6b.pdf",  
    width = 6, # The width of the plot in inches
    height = 4) # The height of the plot in inches

ggplot(difference2, aes(x=difference2)) + geom_histogram(color="black", fill="blue",binwidth=0.25)+
  theme(panel.background = element_blank(),axis.line = element_line(colour = "black"))+
  labs(y = "Frequency") + 
  labs(x ="WTP-Price") +
  coord_cartesian(xlim = c(-3, 3))+
  scale_x_continuous(breaks=c(-3,-2,-1,0,1,2,3))

dev.off()

write.csv(difference2,"difference.csv")

###Figure 7 
###Use the output data from main analyses
#If you have not installed ggplot2, please install
#install.packages("ggplot2")

within_between<-read.csv("MSE_average_over_50_runs.csv")
within_between<-as.matrix(within_between)
within_between<-within_between[,-c(1,2)]
within_between<-within_between[,c(13,14,15,17,18,21,22,23,25,26)]
within_between<-within_between[18,]
within_between<-rbind(within_between,c("lasso(W)","lasso(WO)","lasso(B)","lasso(WB)","lasso(WOB)","rf(W)","rf(WO)","rf(B)","rf(WB)","rf(WOB)"))
prediction<-matrix("Within&Between Subjects",1,10)
within_between<-rbind(within_between,prediction)
colnames(within_between)<-NULL
rownames(within_between)<-c("MSE","Model","Prediction")
within_between<-t(within_between)


Between<-read.csv("MSE_average_over_50_runs_2.csv")
Between<-as.matrix(Between)
Between<-Between[,-c(1)]
Between<-Between[c(13,14,15,17,18,21,22,23,25,26)]
Between<-rbind(Between,c("lasso(W)","lasso(WO)","lasso(B)","lasso(WB)","lasso(WOB)","rf(W)","rf(WO)","rf(B)","rf(WB)","rf(WOB)"))
prediction2<-matrix("Between-Subjects",1,10)
Between<-rbind(Between,prediction2)
colnames(Between)<-NULL
rownames(Between)<-c("MSE","Model","Prediction")
Between<-t(Between)


Item<-read.csv("MSE_average_over_50_runs_3.csv")
Item<-as.matrix(Item)
Item<-Item[,-c(1)]
Item<-Item[c(13,14,15,17,18,21,22,23,25,26)]
Item<-rbind(Item,c("lasso(W)","lasso(WO)","lasso(B)","lasso(WB)","lasso(WOB)","rf(W)","rf(WO)","rf(B)","rf(WB)","rf(WOB)"))
prediction3<-matrix("Between-Items",1,10)
Item<-rbind(Item,prediction3)
colnames(Item)<-NULL
rownames(Item)<-c("MSE","Model","Prediction")
Item<-t(Item)

merged_fig7<-rbind(within_between,Between,Item)
merged_fig7<-as.data.frame(merged_fig7)

merged_fig7$Model <- factor(merged_fig7$Model, levels = c('lasso(W)','lasso(WO)','lasso(B)','lasso(WB)','lasso(WOB)','rf(W)','rf(WO)','rf(B)','rf(WB)','rf(WOB)'))
merged_fig7$Prediction <- factor(merged_fig7$Prediction, levels = c('Within&Between Subjects','Between-Subjects','Between-Items'))


library("ggplot2")

pdf(file = "/Users/JAE JOON LEE/Documents/7.pdf",  
    width = 6, # The width of the plot in inches
    height = 7) # The height of the plot in inches

ggplot(merged_fig7,                                      
       aes(x = Model,
           y = as.numeric(MSE),
           fill = Prediction)) +
  geom_bar(stat = "identity",
           position = "dodge")+
  labs(y = "MSE") +
  coord_cartesian(ylim = c(0.075, 0.175))+
  scale_y_continuous(breaks=c(0.075,0.100,0.125,0.150,0.175))+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1))+
  theme(legend.position="top")+
  scale_fill_manual(values = c("darkslategray1","darkslategray3","deepskyblue4"))+
  guides(color=guide_legend(nrow=4))+
  theme(panel.background = element_blank())+
  theme(axis.line = element_line(colour = "black"))+
  theme(legend.direction="vertical")+
  theme(legend.key.height = unit(0.5, 'cm'),legend.key.width = unit(0.5, 'cm'))

dev.off()


## Figure 8

##prepare a new dataset after dropping duplicated rows without price terms.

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

newdata <- subset(train.data , select = -c(priceXrt1,priceXrt2,priceXrt3,priceXrt4,priceXrt5,priceXrt6,priceXrt7,priceXrt8,priceXrt9,priceXrt10,priceXrt11,priceXrt12,priceXrt13,priceXrt14,priceXrt15,priceXrt16,priceXrt17,priceXrt18,priceXrt19,priceXrt20))
newdata <- subset(newdata , select = -c(priceXcount1,priceXcount2,priceXcount3,priceXcount4,priceXcount5,priceXcount6,priceXcount7,priceXcount8,priceXcount9,priceXcount10,priceXcount11,priceXcount12,priceXcount13,priceXcount14,priceXcount15,priceXcount16,priceXcount17,priceXcount18,priceXcount19,priceXcount20))
newdata <- subset(newdata , select = -c(price,price2,price3,price4))
newdata <- subset(newdata , select = -c(surplus,response_buy,response_buy2,yes_percent))

newdata <-newdata[!duplicated(newdata), ]
newdata_raw <-newdata

write.csv(newdata_raw,"reduced_data.csv")

###optimal pricing ###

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

write.csv(price_mat_5, "price_mat_fig8.csv")

#Figure 8a

FIGURE8a <-price_mat_5

colnames(FIGURE8a)<-c("rf_WO","WTP")
FIGURE8a <-as.data.frame(FIGURE8a)

pdf(file = "/Users/JAE JOON LEE/Documents/8a.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

attach(FIGURE8a)
all = c(rf_WO,WTP)
range = c(0.00, 6.00)
plot(jitter(WTP), jitter(rf_WO), main="", xlab="WTP", ylab="Optimal rf(WO) price", xlim=range, ylim=range)
#xaxs ="i", yaxs = "i" ->origin = 0 
abline(0, 1, untf = TRUE)

dev.off()



#Figure 8b: Expected revenue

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


# Estimate rf(WOB) as a base model 

rfx7 = subset(train.data, select = c(subj_idx,item_id,wtp,wtp2,wtp3,wtp_1,wtp_2,wtp_3,wtp_4,wtp_5,wtp_6,wtp_7,wtp_8,wtp_9,wtp_10,wtp_11,wtp_12,wtp_13,wtp_14,wtp_15,wtp_16,wtp_17,wtp_18,wtp_19,wtp_20,price,price2,price3,choice1,choice2,choice3,choice4,choice5,choice6,choice7,choice8,choice9,choice10,choice11,choice12,choice13,choice14,choice15,choice16,choice17,choice18,choice19,choice20,price,price2,price3,item_frac,chosen_number,chosen_number1,chosen_number2,chosen_number3,chosen_number4,chosen_number5,chosen_number6,chosen_number7,chosen_number8,chosen_number9,chosen_number10,chosen_number11,chosen_number12,chosen_number13,chosen_number14,chosen_number15,chosen_number16,chosen_number17,chosen_number18,chosen_number19,chosen_number20,rank,rank1,rank2,rank3,rank4,rank5,rank6,rank7,rank8,rank9,rank10,rank11,rank12,rank13,rank14,rank15,rank16,rank17,rank18,rank19,rank20,stdCount,stdCount_2,stdCount_3,item1,item2,item3,item4,item5,item6,item7,item8,item9,item10,item11,item12,item13,item14,item15,item16,item17,item18,item19,item20,subj_idx1,subj_idx2,subj_idx3,subj_idx4,subj_idx5,subj_idx6,subj_idx7,subj_idx8,subj_idx9,subj_idx10,subj_idx11,subj_idx12,subj_idx13,subj_idx14,subj_idx15,subj_idx16,subj_idx17,subj_idx18,subj_idx19,subj_idx20,subj_idx21,subj_idx22,subj_idx23,subj_idx24,subj_idx25,subj_idx26,subj_idx27,subj_idx28,subj_idx29,subj_idx30,subj_idx31,subj_idx32,subj_idx33,subj_idx34,subj_idx35,subj_idx36,subj_idx37,subj_idx38,subj_idx39,subj_idx40,subj_idx41,subj_idx42,subj_idx43,subj_idx44,subj_idx45,subj_idx46,subj_idx47,subj_idx48,subj_idx49,subj_idx50,subj_idx51,subj_idx52,subj_idx53,subj_idx54,subj_idx55))

mtry7 <- tuneRF(rfx7,train.data$response_buy2, ntreeTry=500, stepFactor=1.5,improve=0.01, trace=TRUE, plot=TRUE)
best.m7 <- mtry7[mtry7[, 2] == min(mtry7[, 2]), 1]
rf <-randomForest(response_buy2~wtp2+wtp3+price2+price3+(price+wtp+wtp_1+wtp_2+wtp_3+wtp_4+wtp_5+wtp_6+wtp_7+wtp_8+wtp_9+wtp_10+wtp_11+wtp_12+wtp_13+wtp_14+wtp_15+wtp_16+wtp_17+wtp_18+wtp_19+wtp_20)*item_id.f+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55):price+choice1+choice2+choice3+choice4+choice5+choice6+choice7+choice8+choice9+choice10+choice11+choice12+choice13+choice14+choice15+choice16+choice17+choice18+choice19+choice20+chosen_number1+chosen_number2+chosen_number3+chosen_number4+chosen_number5+chosen_number6+chosen_number7+chosen_number8+chosen_number9+chosen_number10+chosen_number11+chosen_number12+chosen_number13+chosen_number14+chosen_number15+chosen_number16+chosen_number17+chosen_number18+chosen_number19+chosen_number20+chosen_number+chosen_number:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+chosen_number:item_id.f+stdCount+stdCount_2+stdCount_3+rank1+rank2+rank3+rank4+rank5+rank6+rank7+rank8+rank9+rank10+rank11+rank12+rank13+rank14+rank15+rank16+rank17+rank18+rank19+rank20+rank+rank:(subj_idx2+subj_idx3+subj_idx4+subj_idx5+subj_idx6+subj_idx7+subj_idx8+subj_idx9+subj_idx10+subj_idx11+subj_idx12+subj_idx13+subj_idx14+subj_idx15+subj_idx16+subj_idx17+subj_idx18+subj_idx19+subj_idx20+subj_idx21+subj_idx22+subj_idx23+subj_idx24+subj_idx25+subj_idx26+subj_idx27+subj_idx28+subj_idx29+subj_idx30+subj_idx31+subj_idx32+subj_idx33+subj_idx34+subj_idx35+subj_idx36+subj_idx37+subj_idx38+subj_idx39+subj_idx40+subj_idx41+subj_idx42+subj_idx43+subj_idx44+subj_idx45+subj_idx46+subj_idx47+subj_idx48+subj_idx49+subj_idx50+subj_idx51+subj_idx52+subj_idx53+subj_idx54+subj_idx55)+rank:item_id.f,data=train.data, mtry=best.m7, importance=TRUE,ntree=500)


#expected revenue from BDM 
library(dplyr)

newdata <-newdata_raw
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

predictions <- predict(object=rf, newdata, type='prob')
profit_BDM[,1] = a*predictions[,2]


# Expected revenue from rf(WO)

library(dplyr)
newdata <-newdata_raw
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

predictions <- predict(object=rf, newdata, type='prob')
profit_RF[,1] = a*predictions[,2]

write.csv(profit_RF,"profit_RF.csv")
write.csv(profit_BDM,"profit_BDM.csv")

#Figure 8b

difference<- profit_RF - profit_BDM

pdf(file = "/Users/JAE JOON LEE/Documents/8b.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(difference, breaks=seq(-1.0,3.6,by=0.1), main="",xlab="",col="blue",ylim=c(0,400))

dev.off()

write.csv(difference,"fig_8b.csv")

print(cor(FIGURE8a$WTP,FIGURE8a$rf_WO))
FIGURE8a$difference <- (FIGURE8a$WTP - FIGURE8a$rf_WO)
FIGURE8a$abs_difference <- abs(FIGURE8a$WTP - FIGURE8a$rf_WO)

colMeans(FIGURE8a)

mean(profit_BDM)
mean(profit_RF)
(mean(profit_RF)-mean(profit_BDM))/mean(profit_BDM)
sum(difference > 0, na.rm=TRUE)/1100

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


#C1(a) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='1'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_a.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(b) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='2'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_b.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(c) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='3'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_c.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(d) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='4'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_d.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(e) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='5'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_e.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(f) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='6'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_f.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()


#C1(g) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='7'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_g.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(h) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='8'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_h.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()




#C1(i) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='9'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_i.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()




#C1(j) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='10'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_j.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()




#C1(k) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='11'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_k.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(l) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='12'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_l.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()


#C1(m) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='13'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_m.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()


#C1(n) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='14'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_n.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(o) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='15'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_o.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()


#C1(p) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='16'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_p.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()


#C1(q) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='17'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_q.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



#C1(r) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='18'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_r.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()




#C1(s) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='19'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_s.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()




#C1(t) 

#Data loading 
mydata = read.csv("combined_main_data.csv")

newdata = data.frame(mydata$subj_idx, mydata$item_id,mydata$wtp, mydata$real_p)
newdata<- newdata[!duplicated(newdata),]

names(newdata)[names(newdata) == "mydata.subj_idx"] <- "subj_idx"
names(newdata)[names(newdata) == "mydata.item_id"] <- "item_id"
names(newdata)[names(newdata) == "mydata.wtp"] <- "wtp"
names(newdata)[names(newdata) == "mydata.real_p"] <- "real_p"


data <- newdata[ which(newdata$item_id=='20'),]
k=mean(data$real_p)
a=k-0.125


# Specify the directory you want to save the file in

pdf(file = "/Users/JAE JOON LEE/Documents/c1_t.pdf",  
    width = 7, # The width of the plot in inches
    height = 5) # The height of the plot in inches

hist(data$wtp, main=NULL, xlab='WTP', xaxt='n', ylim=c(0,12),breaks =seq(from=-0.25, to=6, by=0.25))

axis(1, at = c(-0.125, 0.375, 0.875, 1.375, 1.875,2.375,2.875,3.375,3.875,4.375,4.875,5.375,5.875), labels = c("0","0.5","1","1.5","2","2.5","3","3.5","4","4.5","5","5.5","6"))
lines(x=c(a,a), y=c(0,12), col = "blue", lwd = 2)

dev.off()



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

#Table C3

within_between<-read.csv("MSE_average_over_50_runs.csv")
within_between<-as.matrix(within_between)
within_between<-within_between[,-c(1,2,5)]
within_between<-within_between[18,]
within_between_MSE<-as.numeric(within_between)
within_between_MSE<-round(within_between_MSE, digits = 4)

SE_1<-read.csv("SE_of_MSEs_largest_set.csv")
SE_1<-as.matrix(SE_1)
SE_1<-SE_1[-c(3),]
SE_1<-SE_1[,-c(1)]
within_between_SE<-as.numeric(SE_1)
within_between_SE<-round(within_between_SE, digits = 4)

Between<-read.csv("MSE_average_over_50_runs_2.csv")
Between<-as.matrix(Between)
Between<-Between[-c(3),]
models<-Between[,c(1)]
Between<-Between[,-c(1)]
Between_MSE<-as.numeric(Between)
Between_MSE<-round(Between_MSE, digits = 4)

SE_2<-read.csv("SE_of_MSEs_largest_set_2.csv")
SE_2<-as.matrix(SE_2)
SE_2<-SE_2[-c(3),]
SE_2<-SE_2[,-c(1)]
Between_SE<-as.numeric(SE_2)
Between_SE<-round(Between_SE, digits = 4)

Item<-read.csv("MSE_average_over_50_runs_3.csv")
Item<-as.matrix(Item)
Item<-Item[-c(3),]
Item<-Item[,-c(1)]
Item_MSE<-as.numeric(Item)
Item_MSE<-round(Item_MSE, digits = 4)

SE_3<-read.csv("SE_of_MSEs_largest_set_3.csv")
SE_3<-as.matrix(SE_3)
SE_3<-SE_3[-c(3),]
SE_3<-SE_3[,-c(1)]
Item_SE<-as.numeric(SE_3)
Item_SE<-round(Item_SE, digits = 4)

merged<-rbind(within_between_MSE,within_between_SE,Between_MSE,Between_SE,Item_MSE,Item_SE)
merged<-t(merged)
merged<-as.data.frame(merged)
rownames(merged)<-models

write.csv(merged,"table_C3.csv")

#Table C4

accu<-read.csv("Accuracy_average_over_50_runs.csv")
accu<-as.matrix(accu)
accu<-accu[,-c(1,2,5)]
accu<-accu[18,]
Classification_Accuracy<-as.numeric(accu)
Classification_Accuracy<-round(Classification_Accuracy, digits = 4)

FN<-read.csv("False_N_average_over_50_runs.csv")
FN<-as.matrix(FN)
FN<-FN[,-c(1,2,5)]
FN<-FN[18,]
False_Negative_Rate<-as.numeric(FN)
False_Negative_Rate<-round(False_Negative_Rate, digits = 4)

FP<-read.csv("False_P_average_over_50_runs.csv")
FP<-as.matrix(FP)
FP<-FP[,-c(1,2,5)]
FP<-FP[18,]
False_Positive_Rate<-as.numeric(FP)
False_Positive_Rate<-round(False_Positive_Rate, digits = 4)

merged2<-rbind(Classification_Accuracy,False_Negative_Rate,False_Positive_Rate)
merged2<-t(merged2)
merged2<-as.data.frame(merged2)
rownames(merged2)<-models

write.csv(merged2,"table_C4.csv")









