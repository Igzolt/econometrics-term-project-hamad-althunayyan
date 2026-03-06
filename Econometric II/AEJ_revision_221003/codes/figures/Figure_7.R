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

