#quick figures for Helsinki meeting

rm(list = ls())

#load packages
library(tidyverse)
library(cowplot)

#load data
sites<-read.csv("data/extracted/sites_2022_06_08.csv")
taxonomy<-read.csv("data/extracted/taxonomy_2022_05_09.csv")
facts<-read.csv("data/extracted/fact_table_2022_05_09.csv")
facts_holi<-read.csv("data/extracted/fact_table_2022_05_09_holisoils.csv")

#taxonomic heatmap
facts%>%filter(Highest_taxonomic_resolution!="Macroarthropods"&
               Highest_taxonomic_resolution!="Microarthropods"&
               Highest_taxonomic_resolution!="Arthropods")%>%
  left_join(taxonomy,by = "Highest_taxonomic_resolution")%>%
  group_by(Functional_group_size ,outcome,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(Functional_group_size, outcome, fill = list(heat_count = 0))%>%
  ggplot(aes(x=outcome,y=reorder(Functional_group_size ,desc(Functional_group_size )),
             fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_gradient("No. of measurements",low ="white",high="#0000B0",na.value = "white",
                      breaks=c(0,10,20),limits=c(0,20))+
  theme(text=element_text(size=16),axis.text = element_text(size = 14))+
  ylab("Taxonomic group")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))
ggsave("figures/drought_fauna_outcomes.png",width = 12,height = 6,units = "in",dpi=300)

#taxonomic heatmap including holisoils sites
facts_holi%>%filter(Highest_taxonomic_resolution!="Macroarthropods"&
                 Highest_taxonomic_resolution!="Microarthropods"&
                 Highest_taxonomic_resolution!="Arthropods")%>%
  left_join(taxonomy,by = "Highest_taxonomic_resolution")%>%
  group_by(Functional_group_size ,outcome,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(Functional_group_size, outcome, fill = list(heat_count = 0))%>%
  ggplot(aes(x=outcome,y=reorder(Functional_group_size ,desc(Functional_group_size )),
             fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_gradient("No. of measurements",low ="white",high="#0000B0",na.value = "white",
                      breaks=c(0,10,20),limits=c(0,25))+
  theme(text=element_text(size=16),axis.text = element_text(size = 14))+
  ylab("Taxonomic group")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))
ggsave("figures/drought_fauna_outcomes_holi.png",width = 12,height = 6,units = "in",dpi=300)


#could do something similar but with size groups or functional groups

#time after disturbance
ggplot(data=sites,aes(x=Max_after_disturbance/365))+geom_histogram(fill="#0000B0",alpha=0.6)+
  theme_cowplot()+
  scale_x_continuous(expand = c(0,0))+
  scale_y_continuous(expand = c(0,0))+
  xlab("Maximum time after disturbance (years)")+
  ylab("Number of studies")+
  geom_vline(xintercept = median(sites$Max_after_disturbance/365),lty=2,colour="black",size=2)+
  theme(text=element_text(size=16))
ggsave("figures/max_time_after_disturbance.png",width = 8,height = 6,units = "in",dpi=300)

#what types of methodologies have been used
sites%>%
  group_by(exp_obs)%>%
  summarise(obs_count=n())%>%
  ggplot(aes(y=obs_count,x=exp_obs))+
  geom_bar(stat = "identity",fill="#0000B0",alpha=0.6)+
  theme_cowplot()+
  xlab("Study type")+
  ylab("Number of studies")+
  theme(text=element_text(size=16))+
  scale_y_continuous(expand = c(0,0))
ggsave("figures/obs_experimental.png",width = 8,height = 8,units = "in",dpi=300)
