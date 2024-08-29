#analysis of knowledge clusters and gaps

rm(list = ls())

pacman::p_load(cowplot,tidyverse,treemap,ggdendro,taxize,ggtree,grid,lemon,nflplotR)


#load in data
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")  
taxa<-read.csv("data/extracted/taxa_2024_01_18.csv")

#these are the colours to use in figures for the paper
#"#00348c", - navy blue
#"#808af0" - light blue
#"#e9ecff" - very light blue
#"#fdad00" - orange
#"#ffdf00" - yellow
#"#fffdae" - light yellow

#blue palette - '#00348c', '#4854a3', '#7377ba', '#9a9dd1', '#c2c4e8', '#e9ecff'

###################################################
#1- size class and taxonomic group vs disturbance##
###################################################

#to do:
#1 - tidy up this code so that it's more compact and easier to follow
#2 - fix problem of order in which disturbances plot - DONE
#3 - heatmap with taxonomic order vs disturbance type - DONE
#4 - similar heatmap with trophic information for a subset of studies
#5 - add numbers of sites to outcome heatmap - Done
#6 - rework study design figure - DONE
#7 - change labels for study length figure - DONE
#8 - change colours for disturbance intensity plot - DONE
#9 - combine all the code for figures in one script
#10 - produce code to clean and reformat data


#change names for disturbances for all later analyses

fact_table<-fact_table%>%mutate(disturbance_type=fct_recode(
  disturbance_type,
  "Multiple\ndisturbances"="insect pests and fire",
  "Multiple\ndisturbances"="insect pests and windthrow",
  "Multiple\ndisturbances"="insect pests and drought",
  "Precipitation\nchange"="drought",
  "Precipitation\nchange"="precipication increases",
  "Pests &\npathogens"="insect pests",
  "Pests &\npathogens"="pathogens",
  "Fire"="fire",
  "Windthrow"="windthrow"))

#count the number of sites where organisms were identified

order_count<-fact_table%>%
  complete(Highest_taxonomic_resolution,disturbance_type)%>%
  left_join(taxa,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution))%>%
  group_by(Common_name, Functional_group_size, disturbance_type)%>%
  summarise(site_count = n_distinct(Site_name,na.rm = TRUE))%>%
  ungroup() %>%
  filter(!is.na(Common_name) & Common_name != "")%>%
  mutate(
    sqrt_count = sqrt(site_count),
    disturbance_type = fct_relevel(disturbance_type, "Fire", "Precipitation\nchange", "Windthrow", "Pests &\npathogens", "Multiple\ndisturbances"),
    Functional_group_size = fct_relevel(Functional_group_size, "macrofauna", "mesofauna", "microfauna"),
    numeric_level = if_else(Functional_group_size == "macrofauna", 1,
                            if_else(Functional_group_size == "mesofauna", 2,
                                    if_else(Functional_group_size == "microfauna", 3, 4))),
    taxon = fct_reorder(Common_name, numeric_level,.desc = FALSE),
    taxon = fct_relevel(taxon,"No taxon given", after = Inf))

#plot this
taxon_plot<-ggplot(order_count,aes(y=disturbance_type,x=taxon,fill=site_count))+
  geom_tile(colour = "black",linewidth=0.25)+
  geom_text(aes(label=site_count),colour="black",size=2)+
  scale_fill_gradient("No. of\nsites",low = "white",high = "#984AB5",na.value ="white",trans = "sqrt")+
  theme_cowplot()+
  theme(axis.text.x = element_text(angle = 45,vjust = -0.1, hjust=-0.1,size=6),
        axis.text.y = element_text(size=8))+
  scale_x_discrete(position = "top",expand = c(0,0))+
  scale_y_discrete(limits=rev,expand = c(0,0))+
  xlab("Taxonomic group")+
  ylab("Disturbance")+
  facet_grid(~Functional_group_size,scales = "free_x",space='free',switch="both")+
  theme(legend.text=element_text(size=8),
        legend.title=element_text(size=9),
        strip.background = element_rect(linewidth = 0.25,fill="white",colour="black"),
        panel.border = element_rect(color = "black", fill = NA, linewidth = 0.5),
        axis.line = element_line(colour = 'black', linewidth = 0.25),
        strip.text.x = element_text(size=9))

taxon_plot

ggsave(filename = "figures/for_paper/taxa_disturbance_heatmap.png",height=8,width=20,dpi = 600,units = "cm")
ggsave(filename = "figures/for_paper/taxa_disturbance_heatmap.pdf",height=8,width=20,dpi = 600,units = "cm")

#####################################################################
#2 - The number of taxonomic groups and size classes for each study##
#####################################################################

unique(fact_table$outcome)

#number of taxonomic groups studied

taxonomic_diversity_plot<-fact_table%>%
  filter(outcome=="abundance"&disturbance_type!="Multiple\ndisturbances")%>%
  group_by(Site_name)%>%
  summarise(taxa_count=length(unique(Highest_taxonomic_resolution)))%>%
  ggplot(aes(taxa_count))+
  geom_histogram(binwidth = 1,fill= "#984AB5")+
  theme_cowplot()+
  scale_x_continuous(expand=c(0,0),limits = c(0,20))+
  scale_y_continuous(expand=c(0,0))+
  labs(x="Number of taxonomic groups",y="Number of study sites")+
  theme(text=element_text(size=10),
        axis.text = element_text(size=10))

#number of size classes studied

body_size_diversity_plot<-fact_table%>%
  filter(outcome=="abundance"&disturbance_type!="Multiple\ndisturbances")%>%
  complete(Highest_taxonomic_resolution,disturbance_type)%>%
  left_join(taxa,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution))%>%
  filter(!is.na(Functional_group_size))%>%
  group_by(Site_name)%>%
  summarise(functional_count=length(unique(Functional_group_size)))%>%
  ggplot(aes(functional_count))+
  geom_histogram(binwidth = 1,fill= "#984AB5")+
  theme_cowplot()+
  scale_x_continuous(expand=c(0,0),limits = c(0.4,3.6))+
  scale_y_continuous(expand=c(0,0))+
  labs(x="Number of body size classes",y="Number of study sites")+
  theme(text=element_text(size=10),
        axis.text = element_text(size=10))


#combine the two plots

combined_tax_size<-plot_grid(taxonomic_diversity_plot,body_size_diversity_plot,align = "vh",labels = c("(a)","(b)"),label_size = 10,hjust = -0.7)


ggsave(combined_tax_size,filename = "figures/for_paper/taxa_size_bar.png",height=8,width=15,dpi = 300,units = "cm")

################################################
#3 - outcomes###################################
################################################

#outcome vs disturbance heatmap

table_check<-fact_table%>%
  mutate(outcome_type=fct_recode(outcome,
                                 "Abundance"="abundance",
                                 "Alpha diversity"="alpha diversity",
                                 "Community\ncomposition"="beta diversity",
                                 "Community\ncomposition"="community composition",
                                 "Evenness"="evenness",
                                 "Networks"="network",
                                 "Networks"="network ",
                                 "Survival"="survival "))%>%
  group_by(disturbance_type,outcome_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(outcome_type, disturbance_type, fill = list(heat_count = 0))%>%
  mutate(disturbance_type = fct_relevel(disturbance_type, "Fire", "Precipitation\nchange", "Windthrow", "Pests &\npathogens", "Multiple\ndisturbances"),
         outcome_type = fct_relevel(outcome_type, "Abundance","Alpha diversity", "Evenness", "Community\ncomposition", "Networks","Survival"))

ggplot(data=table_check,aes(y=disturbance_type,x=outcome_type,fill=heat_count))+
  geom_tile(colour = "black")+
  geom_text(aes(label=heat_count),colour="black",size=4)+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#984AB5",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=8),axis.text = element_text(size = 8))+
  ylab("Disturbance")+
  scale_x_discrete(position = "top",expand = c(0,0))+
  scale_y_discrete(expand = c(0,0),limits=rev)+
  xlab("Outcome")+
  theme(legend.key.height=unit(1,"cm"),
        axis.text=element_text(size=12),
        text=element_text(size=12))+
  theme(axis.text.x = element_text(angle = 45, vjust = -5, hjust=0),
        panel.border = element_rect(colour = "black", fill=NA, linewidth=1))
ggsave(filename = "figures/for_paper/outcome_disturbance_heatmap.png",height=12,width=18,dpi = 300,units = "cm")

