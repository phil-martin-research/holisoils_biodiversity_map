#script for graphs of scoping for meta-analyses
#on the impacts of different natural disturbances on soil biota

#load packages
library(tidyverse)
library(cowplot)

#load data
synth_data<-read.csv("data/scoping_searches/included_papers/synthesis_metadata.csv")
head(synth_data)



#change labels for disturbance
synth_data$disturbance<-ifelse(synth_data$disturbance=="precip_decrease/drought","precipication\ndecrease",synth_data$disturbance)
synth_data$disturbance<-ifelse(synth_data$disturbance=="precip_increase","precipication\nincrease",synth_data$disturbance)

#different disturbance types
synth_data%>%
  distinct_at(vars(title,disturbance),.keep_all = TRUE)%>%
ggplot(aes(x = disturbance))+geom_bar()+theme_cowplot()+theme(text=element_text(size=28),axis.text = element_text(size = 20))
ggsave("figures/disturbance_count.png",width = 25,height = 20,units="cm",dpi = 300)

#different taxa
synth_data%>%
  distinct_at(vars(title,taxa),.keep_all = TRUE)%>%
  filter(taxa!="")%>%
  mutate(taxa = fct_relevel(taxa, 
                            "microbes", "microfauna", "mesofauna", 
                            "macrofauna"))%>%
  ggplot(aes(x = taxa))+geom_bar()+theme_cowplot()+theme(text=element_text(size=28),axis.text = element_text(size = 20))
ggsave("figures/taxa_count.png",width = 25,height = 20,units="cm",dpi = 300)

#different outcomes
synth_data%>%
  distinct_at(vars(title,outcome),.keep_all = TRUE)%>%
  filter(outcome!="")%>%
  ggplot(aes(x = outcome))+geom_bar()+theme_cowplot()+theme(text=element_text(size=28),axis.text = element_text(size = 20))
ggsave("figures/outcome_count.png",width = 25,height = 20,units="cm",dpi = 300)

#different systems
synth_data%>%
  distinct_at(vars(title,ecosystem),.keep_all = TRUE)%>%
  filter(ecosystem!="")%>%
  ggplot(aes(x = ecosystem))+geom_bar()+theme_cowplot()+theme(text=element_text(size=28),axis.text = element_text(size = 20))
ggsave("figures/ecosystem_count.png",width = 25,height = 20,units="cm",dpi = 300)

#heatplot of disturbance and taxa - number of meta-analyses
synth_data%>%
  distinct_at(vars(title,taxa,disturbance),.keep_all = TRUE)%>%
  filter(taxa!="")%>%
  group_by(taxa,disturbance)%>%
  summarise(no_studies=length(unique(title)),.drop=FALSE)%>%
  ggplot(aes(x=disturbance,y=taxa,fill=no_studies))+geom_tile()+theme_cowplot()+
  scale_fill_viridis_c("No. of meta-analyses")+theme(text=element_text(size=20),axis.text = element_text(size = 16))
ggsave("figures/taxa_disturbance_count.png",width = 30,height = 20,units = "cm",dpi = 300)

#cumulative sum of analyses over time
#this code needs fixing!

synth_data%>%
  arrange(year)%>%
  mutate(csum = cumsum(no_comparisons))%>%
  ggplot(aes(x=year,y=csum))+geom_line()

