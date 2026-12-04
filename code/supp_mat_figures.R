#figures for supplementary materials

#load packages
pacman::p_load(tidyverse,cowplot,lemon)


#load in data on studies
studies<-read.csv("data/extracted/studies_2024_01_16.csv")
sites<-read.csv("data/extracted/sites_2024_01_16.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

################################################################################
#1 - functional forest type#####################################################
################################################################################

#are forests broadleaf, needleaf, mixed, or no detail?
functional_type_counts<-sites%>%
  mutate(forest_plant_functional_type=if_else(is.na(forest_plant_functional_type),"no details",forest_plant_functional_type),
         forest_plant_functional_type=fct_relevel(forest_plant_functional_type,"broadleaf","needleleaf","mixed","no details"))%>%
  group_by(forest_plant_functional_type)%>%
  summarise(no_sites=length(Study_ID),
            perc_sites=(no_sites/nrow(sites))*100)

forest_functional_plot<-ggplot(functional_type_counts,aes(forest_plant_functional_type,no_sites))+
  geom_bar(stat = "identity")+
  theme_cowplot()+
  scale_y_continuous(expand = c(0, 0))+
  labs(y="No. of sites",x="Forest type")

#are forests natural, plantation, or have no detail?
natural_plantation_counts<-sites%>%
  mutate(plantation_label=if_else(is.na(plantation),"No details",if_else(plantation==TRUE,"Plantation","Natural")),
         plantation_label=fct_relevel(plantation_label,"Natural","Plantation","No details"))%>%
  group_by(plantation_label)%>%
  summarise(no_sites=length(Study_ID),
            perc_sites=(no_sites/nrow(sites))*100)

plantation_plot<-ggplot(natural_plantation_counts,aes(plantation_label,no_sites))+
  geom_bar(stat = "identity")+
  theme_cowplot()+
  scale_y_continuous(limits = c(0,270),expand = expansion(mult=c(0, 0.1)))+
  labs(y="No. of sites",x="Forest type")

#arrange these plots into a combined figure

plot_grid(forest_functional_plot,plantation_plot,labels = c("(A)","(B)"),rel_widths = c(1,1),ncol = 2)
ggsave("figures/for_paper/Fig_S3.png",width = 22,height = 8,dpi = 300,units = "cm")
