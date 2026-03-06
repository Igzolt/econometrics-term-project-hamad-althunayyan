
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
