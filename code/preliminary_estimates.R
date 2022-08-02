#script for graphs of scoping for meta-analyses
#on the impacts of different natural disturbances on soil biota

#load packages
library(tidyverse)
library(cowplot)

#load data
synth_data<-read.csv("data/preliminary_dis_group_estimates.csv")
head(synth_data)

#change labels for disturbance
synth_data$Disturbance<-ifelse(synth_data$Disturbance=="Precip_inc","Precipitation\nincrease",synth_data$Disturbance)

#heatplot of disturbance and taxa - number of studies
ggplot(data=synth_data,aes(x=Disturbance,y=Size_group,fill=Count))+geom_tile()+theme_cowplot()+
  scale_fill_gradient("No. of studies",low ="light grey",high="#0000B0",na.value = "white")+theme(text=element_text(size=20),axis.text = element_text(size = 16))


#estimated total numbers
synth_data%>%
  mutate(Size_group,Size_group=fct_relevel(Size_group,
        "Unclear","Microfauna","Mesofauna","Macrofauna","Megafauna"))%>%
  ggplot(aes(x=Disturbance,y=Size_group,fill=post_screening))+
  geom_tile(colour = "black")+
  geom_text(aes(label=round(post_screening)))+
  theme_cowplot()+
  scale_fill_gradient("No. of studies",low ="white",high="#0000B0",na.value = "white",
                      breaks=c(0,25,50,75,100),limits=c(0,120))+
  theme(text=element_text(size=16),axis.text = element_text(size = 14))+
  ylab("Size category")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))
ggsave("figures/preliminary_estimates.pdf",width = 10,height = 6.5,units = "in",dpi=300)
ggsave("figures/preliminary_estimates.png",width = 12,height = 8,units = "in",dpi=300)
