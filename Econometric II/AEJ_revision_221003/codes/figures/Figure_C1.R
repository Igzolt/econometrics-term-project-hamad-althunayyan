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







