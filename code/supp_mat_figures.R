#figures for supplementary materials

#load packages
library(tidyverse)
library(cowplot)


#load in data on studies
studies<-read.csv("data/extracted/studies_2023_05_03.csv")

###############################################################################
#1 - figure to show year-on-year increase in the number of studies#############
###############################################################################

years_blank<-data.frame(Year=seq(1936,2021,1))

studies%>%
  group_by(Year)%>%
  summarise(no_studies=length(Study_name))%>%
  right_join(years_blank)%>%
  mutate(no_studies=if_else(is.na(no_studies),0,no_studies))%>%#fix this
  ggplot(aes(x=Year,y=no_studies))+
  geom_line()+
  geom_point()+
  theme_cowplot()+
  xlab("Year")+
  ylab("Number of studies")+
  scale_x_continuous(limits=c(1936,2022),expand = c(0, 0))+
  scale_y_continuous(limits=c(-1,18),expand = c(0, 0))
ggsave("figures/for_paper/no_studies_per_year.png",width = 12,height = 12,dpi = 300,units = "cm")
