library(irr)
library(tidyverse)


inclusion<-read.csv("data/screening/UserAnswers_P98916_1126_A879.csv")

head(inclusion)

#need to first remove papers that leti hasn't scored

#select papers that leti has scored
dist_include<-inclusion%>%distinct(Title,User.Name,Include)%>%
  group_by(Title)%>%mutate(leti_score=ifelse(User.Name=="leticia.perez",1,0))%>%
  mutate(mean_leti_score=mean(leti_score))%>%
  filter(mean_leti_score>0)%>%
  group_by(Title)%>%
  summarise(leti=if_else(User.Name=="leticia.perez"&Include=="true",1,0),
            phil=if_else(User.Name=="phil.martin.research"&Include=="true",1,0))%>%
            group_by(Title)%>%summarise(leti_inc=max(leti),phil_inc=max(phil))

agree(inclusion_summary[,2:3],tolerance = 0)
kappa2(inclusion_summary[,2:3])

