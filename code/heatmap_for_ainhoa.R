##############################
#knowledge gaps and clusters##
##############################
rm(list=ls())

library(tidyverse)
library(cowplot)

#load in data
fact_table<-read.csv("data/extracted/fact_table_2022_08_08.csv")


#outcome vs disturbance heatmap

#create dataframe with counts of different disturbance and outcome combinations
table_check<-fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  group_by(disturbance_type,outcome,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(outcome, disturbance_type, fill = list(heat_count = 0))


ggplot(data=table_check,aes(x=disturbance_type,y=reorder(outcome,desc(outcome)),
                            fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=12),axis.text = element_text(size = 12))+
  ylab("Outcome")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")+
  theme(axis.text=element_text(size=16),
        text=element_text(size=16))+
  theme(legend.key.height = unit(1,"cm"))
ggsave(filename = "figures/for_presentations/outcome_disturbance_heatmap.png",height=17,width=30,dpi = 300,units = "cm")
