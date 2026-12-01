library(tidyverse)
library(ggpattern)
library(extrafont)
library(scales)

analyte<-"Clothianidin"
year<-2025
type<-"alb"

#loadfonts()

aref<-read_csv(paste("analyteReference.csv",sep=""),show_col_types = F)%>%
  filter(`Chart Type`==type)

dlevel<-filter(aref,Analyte==analyte)%>%select(`Detection Level`)%>% drop_na()%>%deframe()

dlabel<-filter(aref,Analyte==analyte)%>%select(`Standard`)%>%drop_na()

dtitle<-filter(aref,Analyte==analyte)%>%select(`Title`)%>%drop_na()

stYear<-filter(aref,Analyte==analyte)%>%select(`Year Start`)%>% drop_na()%>%deframe()

title<-str_flatten(dtitle$Title,'\n',na.rm=T)

label<-str_flatten(dlabel$Standard,'\n',na.rm=T)

ad<-read_csv(paste(type,str_to_title(analyte),year,".csv",sep=""),show_col_types = F)


color=c(rgb(224/256,122/256,63/256),rgb(166/256,25/256,46/256))
pattern=c('stripe',"none")
ad<-mutate(ad,dt=Year)%>%select(!Year)%>%filter(dt>=2018)

ad1<-pivot_longer(ad,cols = !c(dt),
                  names_to = "Detection Level",
                  values_to = "Number of 21-day Average Concentrations")%>%
  mutate("Detection Level"=fct_relevel(`Detection Level`,dlevel))


pmax<-ad1%>%group_by(dt)%>%summarize(ptotal=sum(`Number of 21-day Average Concentrations`,na.rm=T))
maxpct<- (10 * ceiling(round((max(pmax$ptotal)+5)/10, 2)))
breaks<-ad1%>%select(dt)%>%unique()%>%deframe()
standardloc=maxpct-.22*maxpct

daynumA<-ad1%>%filter(`Detection Level`== "50% < Chronic Aquatic Life Benchmark (ALB)")%>%left_join(pmax)%>%
  mutate(loc=ifelse(ptotal<(.00001*maxpct),.35*maxpct,
                    (ptotal-`Number of 21-day Average Concentrations`)+`Number of 21-day Average Concentrations`*.60))
daynumB<-ad1%>%filter(`Detection Level`== "≥ Chronic Aquatic Life Benchmark (ALB)")%>%left_join(pmax)%>%
  mutate(loc=ifelse(`Number of 21-day Average Concentrations`<(.00001*maxpct) & ptotal<(.25*maxpct),
                    .27*maxpct,`Number of 21-day Average Concentrations`*.60))

labels<-mutate(ad1,label=paste(dt,sep=""))%>%
  select(label)%>%unique()%>%deframe()

p1<- ggplot(ad1,aes(x=dt,y=`Number of 21-day Average Concentrations`,fill=`Detection Level`)) +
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
  geom_text(aes(x=breaks[1],y=standardloc,label=label),hjust=ifelse(type=="monthly",.1,0),
            fontface="plain",size=10, size.unit = "pt")+
  geom_label(data=daynumA,aes(x=dt,y=loc,label=`Number of 21-day Average Concentrations`),,fontface="bold",color="gray4",
            fill=rgb(244/256,244/256,244/256),label.size = NA,label.padding = unit(.1,"lines"),size = 11,size.unit = "pt")+
  geom_label(data=daynumB,aes(x=dt,y=loc,label=`Number of 21-day Average Concentrations`),fontface="bold",color="gray88",
             fill=rgb(166/256,25/256,46/256),label.size = NA,label.padding = unit(.1,"lines"),size = 10.6,size.unit = "pt")+
  labs(title=paste(title," ",stYear,"-",year,sep=""),
       x= paste("\n",ifelse(type =="monthly","Month","Year"),sep=""),
       y= "Number of 21-day\nAverage Concentrations")+
  theme_linedraw()+
  theme(
    text = element_text(family = "Calibri"),
    plot.subtitle = element_text(size=112),
    plot.title = element_text(size=18,face="bold",hjust = 0.5),
    legend.margin = margin(0, 0, 0, 0),
    legend.position = "top",
    legend.justification.top = "left",
    axis.title.x =  element_text(face="bold",
                                 size=14,color="black"),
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


  p1<- p1 + scale_x_continuous(breaks=breaks,labels = labels,
                               expand=c(.01,0))


ggsave(paste(type,analyte,year,".tiff",sep=""),p1,width=7.5,height = 4.5,units = "in",dpi = 300)

p1
