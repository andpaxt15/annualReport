library(tidyverse)
library(ggpattern)
library(extrafont)
library(scales)

analyte<-"all"
year<-2025
type<-"rv10"

#loadfonts()

aref<-read_csv(paste("reference data/analyteReference.csv",sep=""),show_col_types = F)%>%
  filter(`Chart Type`==type)

dlevel<-filter(aref,Analyte==analyte)%>%select(`Detection Level`)%>%drop_na()%>%deframe()

dlabel<-filter(aref,Analyte==analyte)%>%select(`Standard`)%>%replace(is.na(.)," ")

dtitle<-filter(aref,Analyte==analyte)%>%select(`Title`)

stYear<-filter(aref,Analyte==analyte)%>%select(`Year Start`)%>% drop_na()%>%deframe()

title<-str_flatten(dtitle$Title,'\n',na.rm=T)

label<-str_flatten(dlabel$Standard,'\n',na.rm=T)

ad<-read_csv(paste("reference data/10RV/10RV",year,".csv",sep=""),show_col_types = F)


color=tail(c(rgb(0/256,0/256,0/256),rgb(217/256,217/256,214/256),
            rgb(224/256,122/256,63/256),rgb(166/256,25/256,46/256)),length(dlevel))
pattern=tail(c("circle","none",'stripe',"none"),length(dlevel))

ad1<-pivot_longer(ad,cols = !c(Analyte),
                  names_to = "Detection Level",
                  values_to = "Percentage of Samples")%>%
  mutate("Detection Level"=fct_relevel(`Detection Level`,dlevel))

breaks<-ad1%>%select(Analyte)%>%unique()%>%deframe()

ad1$Analyte<-as.factor(ad1$Analyte)%>%fct_relevel(breaks)


pmax<-ad1%>%group_by(Analyte)%>%summarize(ptotal=sum(`Percentage of Samples`,na.rm=T))
maxpct<- (5 * ceiling(round((max(pmax$ptotal)+3)/5, 2)))

standardloc=maxpct-.35*maxpct

labels<-mutate(ad1,label=paste(Analyte),sep="")%>%
  select(label)%>%unique()%>%deframe()



p1<- ggplot(ad1,aes(x=Analyte,y=`Percentage of Samples`,fill=`Detection Level`)) +
  geom_col_pattern(aes(pattern=`Detection Level`,fill=`Detection Level`),
                   color="black",
                   width=.65,
                   pattern_spacing=.02,
                   pattern_density=.3,
                   pattern_color="gray94",
                   pattern_fill="gray94",
                   pattern_angle=30,
                   pattern_type="plain")+
  scale_pattern_manual(values=pattern)+
  scale_fill_manual(values=color)+
  scale_y_continuous(limits = c(-.01,maxpct), expand = c(.001, 0))+
  scale_x_discrete(breaks=breaks,expand=c(.01,.6))+
  geom_text(aes(x=breaks[1],y=standardloc,label=label),
            hjust=0,nudge_x = 4.5,fontface="plain",size=11, size.unit = "pt")+
  labs(title=paste(title," ",stYear,"-",year,sep=""),
       y= "Percentage of Samples (%)\n")+
  theme_linedraw()+
  theme(
    text = element_text(family = "Calibri"),
    plot.subtitle = element_text(size=112),
    plot.title = element_text(size=18,face="bold",hjust = 0.5),
    legend.margin = margin(0, 0, 0, 0),
    legend.position = "top",
    legend.justification.top = "left",
    axis.title.x =  element_blank(),
    axis.title.y =  element_text(face="bold",
                                 size=14,color="black"),
    axis.text.x = element_text(angle=45,hjust=1,vjust=1,face="bold",
                               size=12,color="black"),
    axis.text.y = element_text(angle=0,hjust=.5,vjust=.5,face="bold",
                               size=12,color="black"),
    axis.line.x = element_line(linewidth = 1),
    axis.line.y = element_line(linewidth = 1),
    axis.title = element_text(face="bold"),
    axis.ticks = element_line(color="black",linewidth=.4),
    panel.grid.major.x = element_blank(),
    panel.grid.minor = element_blank(),
    legend.title = element_blank(),
    legend.text = element_text(size=11),
    panel.border = element_blank())


  p1<- p1 + scale_x_discrete(breaks=breaks,labels = labels,
                               expand=c(.01,.6))


ggsave(paste("results/",type,analyte,year,".tiff",sep=""),p1,width=7.5,height = 4.5,units = "in",dpi = 300)

