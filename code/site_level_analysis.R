#analysis of study record data

rm(list = ls())

library(tidyverse)
library(cowplot)

#load data

facts<-read.csv("data/extracted/fact_table_2022_08_02.csv")

facts%>%distinct(Site_name,.keep_all = TRUE)%>%
  ggplot(aes(x=sampling_depth))+
  geom_histogram()+
  theme_cowplot()+
  geom_vline(xintercept = median(sampling_depth,na.rm = TRUE),lty=2)
