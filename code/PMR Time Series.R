library(tidyverse)
library(gridExtra)
library(patchwork)
library(ggpubr)

analyte="ATR"
#title= 'Minn. 7050 acetochlor chronic standard = 3,600 ng/L'
title= 'Minn. 7050 atrazine chronic standard = 10,000 ng/L'
#title='USEPA clothianidin chronic invertebrate benchmark = 50 ng/L'
#title='USEPA imidacloprid chronic invertebrate benchmark = 10 ng/L'

cap=''
#cap=paste('    Monitoring intensity increased in 2018 in agricultural regions.  Shading indicates MRL = 20 ng/L (2013-2023); 5 ng/L (2024-current)')
#cap=paste('    Monitoring intensity increased in 2018 in agricultural regions.  Shading indicates MRL = 20 ng/L (2013-2017); 10 ng/L (2018); 5 ng/L (2019-current)')
win<-250
mrl1<-c(9999)

pmrConcentration<-read_csv(paste("pmr",analyte,".csv",sep=""),show_col_types = F)%>%
  select(!contains(c("75","DF")))%>%
  pivot_longer(!`Year`,names_to = "DL",values_to = "Concentration")%>%
  mutate(PMR= str_sub(`DL`,end=-10),Level = str_sub(`DL`,start=-4))%>%
  select(Year,PMR,Level,Concentration)

pmrDF<-read_csv(paste("pmr",analyte,".csv",sep=""),show_col_types = F)%>%
  select(contains(c("Year","DF")))%>%
  pivot_longer(!`Year`,names_to = "DF",values_to = "Detection Frequency")%>%
  mutate(PMR = str_sub(`DF`,end=-8))%>%
  select(Year,PMR,`Detection Frequency`)

pmr<-c("PMR 1","PMR 4","PMR 5","PMR 6","PMR 7","PMR 8","PMR 9","PMR 10A","PMR 10U")

plots<-list()


for(i in 1:9){
  p<-pmr[i]
  c50Data<-filter(pmrConcentration,PMR==p)%>%filter(Level=="50th")
  c90Data<-filter(pmrConcentration,PMR==p)%>%filter(Level=="90th")
  dData<-filter(pmrDF,PMR==p)
  
  max<-(win * ceiling((max(c(max(c50Data$Concentration,na.rm=T),max(c90Data$Concentration,na.rm=T))))/win))
  if (max ==0){max=win}
  conY<-seq(0,max,length.out=6)
  dfY<-seq(0,100,length.out=6)
  time<-select(c50Data,Year)%>%unique()%>%deframe()
  dData<-mutate(dData,`Detection Frequency`=`Detection Frequency`*max/101.5)
  mrlen<-length(mrl1)
  pl1<-ggplot()+
    #geom_smooth(data=c50Data,aes(x=Year,y=Concentration,color="50th"),method="lm",formula = y ~ poly(x, 4),linetype=1,se=F,linewidth=.5)+
    #geom_smooth(data=c90Data,aes(x=Year,y=Concentration,color="90th"),method="lm",formula = y ~ poly(x, 4),linetype=4,se=F,linewidth=.5)
    geom_smooth(data=c50Data,aes(x=Year,y=Concentration,color="50th"),span=.8,
                linetype=1,se=F,linewidth=.5)+
    geom_smooth(data=c90Data,aes(x=Year,y=Concentration,color="90th"),span=.8,
                linetype=4,se=F,linewidth=.5)
  if (mrlen==1){
    pl1<-pl1+
      #geom_smooth(data=subset(dData,Year<mrl1),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),method="lm",formula = y ~ poly(x, 4),linetype=1,se=F,linewidth=.6)
      geom_smooth(data=subset(dData,Year<mrl1[1]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),span=.8,
                  linetype=1,se=F,linewidth=.6)
  }else if (mrlen==2){
    pl1<-pl1+
      #geom_smooth(data=subset(dData,Year<mrl1),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),method="lm",formula = y ~ poly(x, 4),linetype=1,se=F,linewidth=.6)+
      geom_smooth(data=subset(dData,Year<mrl1[2]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),span=.8,
                  linetype=1,se=F,linewidth=.6)+
      geom_line(data=subset(dData,Year>=mrl1[2]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),linetype=1,se=F,linewidth=.6)+
      annotate("rect", xmin = mrl1[2]-.5, xmax = max(time)+.5, ymin = conY[1], ymax = conY[6],alpha=.2)
  }else if (mrlen==3){
    pl1<-pl1+  
      geom_smooth(data=subset(dData,Year<mrl1[2]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),span=1.5,
                  linetype=1,se=F,linewidth=.6)+
      geom_smooth(data=subset(dData,Year>mrl1[2]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),span=1.5,
                linetype=1,se=F,linewidth=.6)+
      geom_point(data=subset(dData,Year==mrl1[2]),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),shape=45,size=5)+
      annotate("rect", xmin = mrl1[2]-.5, xmax = mrl1[2]+.5, ymin = conY[1], ymax = conY[6],alpha=.2,fill="cornflowerblue")+
      annotate("rect", xmin = mrl1[3]-.5, xmax = max(time)+.5, ymin = conY[1], ymax = conY[6],alpha=.2)
  }
    
  pl1<-pl1+
      geom_point(data=c50Data,aes(x=Year,y=Concentration,color="50th"),shape = 16,size=1)+
      geom_point(data=c90Data,aes(x=Year,y=Concentration,color="90th"),shape=17,size=1)+  
      #geom_point(data=tail(dData,1),aes(x=Year,y=`Detection Frequency`,color="Detection Frequency"),shape=18,size=1.5)+
      scale_y_continuous(name="Concentration (ng/L)",breaks = conY,labels=conY,
                       limits = c(0,max),
                       expand = c(0,0))+
      scale_x_continuous(breaks=seq(min(time), max(time), by = 2),labels = seq(min(time), max(time), by = 2))+
      scale_color_manual(values = c("50th"="gray8","90th"="red4","Detection Frequency"="gray70"),
                      #labels=c("Median","90th Percentile","Detection Frequency (2025 Value Marked)"))+
                      labels=c("Median","90th Percentile","Detection Frequency"))+
      ggtitle(p)
    
    
  pl1<-pl1+
    annotate("text", x = max(time)+1, y = conY[1], label = dfY[1], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1, y = conY[2], label = dfY[2], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1, y = conY[3], label = dfY[3], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1, y = conY[4], label = dfY[4], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1, y = conY[5], label = dfY[5], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1.1, y = conY[6], label = dfY[6], parse = TRUE,size=2.2) +
    annotate("text", x = max(time)+1.99, y = (conY[3]+conY[4])/2, label = 'Detection Frequency (%)',angle=-90,size=2.4) +
    coord_cartesian(xlim = c(min(time)-.5, max(time)+.5), 
                    ylim = c(min(conY), max(conY)),
                    expand=FALSE, 
                    clip="off")+
    theme_linedraw()+
    theme(legend.position = "bottom",
          panel.grid.major.x = element_blank(),
          panel.grid.minor = element_blank(),
          axis.title.x=element_blank(),
          axis.title.y = element_text(size=7.2),
          axis.text = element_text(size=7),
          plot.title = element_text(hjust=.5,size=8,face="bold"),
          plot.margin = margin(5, 30, 0,5)
          )
  plots[[i]]<-pl1
}
  
 
  
library(patchwork)  
plot<-(plots[[1]]+plots[[2]]+plots[[3]])/
      (plots[[4]]+plots[[5]]+plots[[6]])/
        (plots[[7]]+plots[[8]]+plots[[9]])
plot<- plot + plot_annotation(
  title = title,
  caption = cap,
  theme = theme(plot.title = element_text(hjust = 0.5,face = "bold",size=11),
                plot.caption = element_text(hjust = .5,size=8.5)))+
  plot_layout(guides='collect') & theme(legend.position = 'bottom',
                                        legend.title = element_blank(),
                                        legend.key.size = unit(1,'cm'),
                                        legend.box.spacing = unit(0.01,'cm'))


ggsave(paste("plots/pmr",analyte,".tiff",sep=""),plot=plot,width=8,height=5.9,units="in",dpi=400)
#ggsave(paste("plots/pmr",analyte,"-mark.tiff",sep=""),plot=plot,width=8,height=5.9,units="in",dpi=400)
