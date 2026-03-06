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

