#figure on increasing number of papers

library(tidyverse)
library(cowplot)

studies<-read.csv("data/extracted/studies_2022_07_01.csv")
all_years<-data.frame(Year=seq(min(studies$Year,na.rm = T),max(studies$Year,na.rm = T),1),
                      year_sum_null=0)

#plot years of studies
studies%>%
  group_by(Year)%>%
  summarise(year_sum=length(Year))%>%
  full_join(x=.,y=all_years)%>%
  group_by(Year)%>%
  summarise(new_sum=year_sum+year_sum_null)%>%
  mutate(tidy_sum=if_else(is.na(new_sum),0,new_sum))%>%
  ggplot(aes(Year,tidy_sum))+
  geom_point(size=3,alpha=0.5)+
  theme_cowplot()+
  geom_line(size=1)+
  ylab("Number of papers published per year")+
  theme(axis.text = element_text(size=20),
        axis.title = element_text(size=30))

ggsave("figures/for_presentations/papers_per_year.png",
       width=30,height=20,units="cm",dpi=300)


#figure on effect sizes
