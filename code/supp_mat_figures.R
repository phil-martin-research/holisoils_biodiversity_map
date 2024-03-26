#figures for supplementary materials

#load packages
library(tidyverse)
library(cowplot)


#load in data on studies
studies<-read.csv("data/extracted/studies_2024_01_16.csv")
sites<-read.csv("data/extracted/sites_2024_01_16.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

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

################################################################################
#2 - figure to show number of studies by country################################
################################################################################

#count number of sites per country
site_country_count<-sites%>%
  group_by(Country)%>%
  summarise(no_sites=length(Study_ID))

ggplot(site_country_count,aes(x=reorder(Country,-no_sites),y=no_sites))+
  geom_bar(stat="identity")+
  theme_cowplot()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text=element_text(size=8),
        text=element_text(size=10))+
  xlab("Country")+
  ylab("Number of sites")+
  scale_y_continuous(expand=expansion(0,0))
ggsave("figures/for_paper/no_sites_per_country.png",width = 16,height = 12,dpi = 300,units = "cm")

################################################################################
#3 - functional forest type#####################################################
################################################################################

names(sites)

forest_type<-sites%>%
  group_by(forest_plant_functional_type,plantation,native_non_native_trees)%>%
  summarise(no_sites=length(Study_ID))%>%
  filter(forest_plant_functional_type!="mixed")%>%
  filter(!is.na(forest_plant_functional_type))%>%
  filter(!is.na(native_non_native_trees))%>%
  mutate(plantation_label=if_else(plantation==TRUE,"Plantation","Natural forest"))%>%
  mutate(plantation_label=if_else(is.na(plantation),"No details",plantation_label))

forest_type$plantation_label<-fct_relevel(forest_type$plantation_label, c("Natural forest","Plantation","No details"))

ggplot(forest_type,aes(x=forest_plant_functional_type,y=no_sites,fill=native_non_native_trees ))+
  geom_bar(stat="identity",position = "dodge2")+
  theme_cowplot()+
  theme(axis.text=element_text(size=8),
        text=element_text(size=10))+
  xlab("Dominant tree type")+
  ylab("Number of sites")+
  scale_y_continuous(expand=expansion(0,0))+
  facet_wrap(~plantation_label)+
  scale_fill_manual("Native/Non-native",values = c("#808af0","#ffdf4b"))
ggsave("figures/for_paper/no_sites_tree_type_plantation.png",width = 14,height = 10,dpi = 300,units = "cm")

################################################################################
#4 - plot and sample areas used#################################################
################################################################################

sites$plot_area<-as.numeric(sites$plot_area)

plain <- function(x,...) {
  format(x, ..., scientific = FALSE, trim = TRUE)
}

#figure to show the plot areas used for studies
plot_area<-ggplot(sites,aes(x=plot_area))+
  geom_histogram()+
  scale_x_log10(labels=plain,)+
  theme_cowplot()+
  scale_y_continuous(expand=expansion(0,0),limits = c(0,28))+
  labs(x = expression(paste("Plot area (", m^2,")")),
       y="Number of sites")+
  theme(text=element_text(size=8),
        axis.text=element_text(size=8))

#figure to show the sample area used for studies

fact_table$sample_area<-as.numeric(fact_table$sample_area)

sample_area<-fact_table%>%
  distinct(Site_name,sample_area,.keep_all=TRUE)

sample_area_plot<-ggplot(sample_area,aes(x=sample_area))+
  geom_histogram()+
  scale_x_log10(labels=plain,expand=expansion(0,1))+
  theme_cowplot()+
  scale_y_continuous(expand=expansion(0,0))+
  labs(x = expression(paste("Sample area (", cm^2,")")),
       y="Number of sites")+
  theme(text=element_text(size=8),
        axis.text=element_text(size=8))

#put the two figures together
area_sample_plot<-plot_grid(plot_area,sample_area_plot,labels = c("(a)","(b)"),nrow = 2,ncol=1)
save_plot("figures/for_paper/plot_sample_area.png",area_sample_plot,base_height = 20,base_width = 12,dpi=300,units="cm")

###########################################################################
#5 - frequency with which details of disturbance intensity are provided####
###########################################################################


dist_intensity_presence<-fact_table%>%
  distinct(Site_name,sample_area,.keep_all=TRUE)%>%
  mutate(disturbance_label=fct_recode(disturbance_type,
                                      "Fire"="fire",
                                      "Precipitation\nchange"="drought",
                                      "Precipitation\nchange"="precipication increases",
                                      "Windthrow"="windthrow",
                                      "Pests &\npathogens"="insect pests",
                                      "Pests &\npathogens"="pathogens",
                                      "Pests &\npathogens"="insect pests and drought"))%>%
  mutate(disturbance_label = factor(disturbance_label,levels=c("Fire","Precipitation\nchange",
                                              "Windthrow","Pests &\npathogens")))%>%
  mutate(disturbance_label=fct_relevel(disturbance_label,"Fire","Pests &\npathogens","Precipitation\nchange","Windthrow"))%>%
  group_by(disturbance_label)%>%
  summarise(intensity_details=sum(!is.na(disturbance_intensity)),
            no_intensity=sum(is.na(disturbance_intensity)))%>%
  mutate(perc_present=(intensity_details/(no_intensity+intensity_details))*100)
  

ggplot(dist_intensity_presence,aes(x=disturbance_label,y=perc_present,fill=disturbance_label))+
  geom_bar(stat = "identity",alpha=0.8)+
  theme_cowplot()+
  scale_y_continuous(expand = expansion(0,0))+
  scale_x_discrete(expand = expansion(0,0.5))+
  labs(x="Disturbance type",y="Percentage of sites in which disturbance intensity is given")+
  theme(text=element_text(size=10),
        axis.text = element_text(size=10))+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  theme(legend.position = "none")
ggsave("figures/for_paper/disturbance_intensity.png",width = 14,height = 10,dpi = 300,units = "cm")
