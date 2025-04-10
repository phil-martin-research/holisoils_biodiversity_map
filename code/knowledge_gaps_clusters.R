#analysis of knowledge clusters and gaps

rm(list = ls())

pacman::p_load(cowplot,tidyverse,lemon,nflplotR,RColorBrewer)

#load in data
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")
taxa<-read.csv("data/extracted/taxa_2024_01_18.csv")
biomass_bias<-read.csv("data/taxonomy_bias.csv")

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


#count the number of sites for each disturbance
n_sites_disturbance<-fact_table%>%
  group_by(disturbance_type)%>%
  summarise(site_count = n_distinct(Site_name,na.rm = TRUE))%>%
  ungroup()

#count the number of sites where organisms were identified


order_count<-fact_table%>%
  complete(Highest_taxonomic_resolution,disturbance_type)%>%
  left_join(taxa,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution))%>%
  group_by(Common_name, Functional_group_size, disturbance_type)%>%
  summarise(site_count = n_distinct(Site_name,na.rm = TRUE))%>%
  ungroup() %>%
  filter(!is.na(Common_name) & Common_name != "")%>%
  mutate(
    disturbance_type = fct_relevel(disturbance_type, "Fire", "Precipitation\nchange", "Windthrow", "Pests &\npathogens", "Multiple\ndisturbances"),
    Functional_group_size = fct_relevel(Functional_group_size, "macrofauna", "mesofauna", "microfauna"),
    Functional_group_size = fct_recode(Functional_group_size,
                                       "Macrofauna" = "macrofauna",
                                       "Mesofauna" = "mesofauna",
                                       "Microfauna" = "microfauna"),
    numeric_level = if_else(Functional_group_size == "Macrofauna", 1,
                            if_else(Functional_group_size == "Mesofauna", 2,
                                    if_else(Functional_group_size == "Microfauna", 3, 4))),
    taxon = fct_reorder(Common_name, numeric_level,.desc = FALSE),
    taxon = fct_relevel(taxon,"No taxon given", after = Inf),
    perc_site = if_else(disturbance_type=="Fire",(site_count/282)*100,
                        if_else(disturbance_type=="Precipitation\nchange",(site_count/43)*100,
                                if_else(disturbance_type=="Windthrow",(site_count/33)*100,
                                        if_else(disturbance_type=="Pests &\npathogens",(site_count/16)*100,
                                                if_else(disturbance_type=="Multiple\ndisturbances",(site_count/6)*100,NA))))))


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


#do the same but with percentages
taxon_plot_perc<-ggplot(order_count,aes(y=disturbance_type,x=taxon,fill=perc_site))+
  geom_tile(colour = "black",linewidth=0.25)+
  geom_text(aes(label=round(perc_site,0)),colour="black",size=2)+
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

taxon_plot_perc

ggsave(filename = "figures/for_paper/taxa_disturbance_heatmap_percentage.png",height=8,width=20,dpi = 600,units = "cm")


#####################################################################
#2 - biases in the number of sites per taxonomic group###############
#####################################################################

#calculate the proportion of total biomass in different taxonomic groups according to the literature

biomass_bias_summary<-biomass_bias%>%
  group_by(Taxa)%>%
  summarise(mean_biomass=mean(biomass_estimate))%>%
  ungroup()%>%
  mutate(perc_biomass=(mean_biomass/sum(mean_biomass))*100)

#change taxa names to match those from the literature
site_count_bias<-order_count%>%
  filter(taxon=="Centipedes"|
         taxon=="Earthworms"|
         taxon=="Millipedes"|
         taxon=="Mites"|
         taxon=="Nematodes"|
         taxon=="Potworms"|
           taxon=="Scorpions"|
           taxon=="Spiders"|
           taxon=="Springtails"|
           taxon=="Termites")%>%
  filter(disturbance_type!="Multiple\ndisturbances")%>%
  mutate(taxon_match=fct_recode(taxon,
                                "Myriapoda"="Centipedes",
                                "Annelids"="Earthworms",
                                "Myriapoda"="Millipedes",
                                "Acari"="Mites",
                                "Nematoda"="Nematodes",
                                "Annelids"="Potworms",
                                "Spiders and Scorpions"="Scorpions",
                                "Spiders and Scorpions"="Spiders",
                                "Collembola"="Springtails",
                                "Isoptera"="Termites"))%>%
  group_by(taxon_match,disturbance_type)%>%
  summarise(n_sites=sum(site_count))%>%
  ungroup()%>%
  group_by(disturbance_type)%>%
  mutate(perc_sites=(n_sites/sum(n_sites))*100)


#join the two tables together
biomass_site_join<-site_count_bias%>%
left_join(biomass_bias_summary,by = join_by(taxon_match==Taxa))%>%
mutate(perc_diff=perc_sites-perc_biomass,
       taxon_label=fct_recode(taxon_match,
                              "Spiders &\nscorpions"="Spiders and Scorpions",
                              "Mites"="Acari",
                              "Earthworms &\npotworms"="Annelids",
                              "Springtails"="Collembola",
                              "Centipedes &\nmillipedes"="Myriapoda",
                              "Nematodes"="Nematoda"))


taxon_bias_plot<-ggplot(biomass_site_join,aes(taxon_label,disturbance_type,fill=perc_diff))+
  geom_tile(colour = "black",linewidth=0.25)+
  geom_text(aes(label=paste(round(perc_diff,0),"%",sep="")),colour="black",size=3)+
  scale_fill_distiller("Difference in\nrepresentation (%)",palette = "RdBu",direction = "horizontal")+
  scale_x_discrete(position = "top",expand = c(0,0))+
  scale_y_discrete(limits=rev,expand = c(0,0))+
  theme_cowplot()+
  xlab("Taxonomic group")+
  ylab("Disturbance")+
  theme(legend.text=element_text(size=9),
        legend.title=element_text(size=9),
        axis.line = element_line(colour = 'black', linewidth = 0.25),
        axis.text.x = element_text(angle = 45,vjust = -0.1, hjust=-0.1,size=8),
        axis.text.y = element_text(size=8),
        panel.border = element_rect(colour = "black", fill=NA, linewidth=1))

ggpreview(taxon_bias_plot,width = 16,height = 10,dpi = 300,units = "cm")

ggsave("figures/for_paper/taxon_bias.png",taxon_bias_plot,width = 16,height = 10,dpi = 300,units = "cm")

#####################################################################
#2 - The number of taxonomic groups and size classes for each study##
#####################################################################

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


#get descriptive statistics for the number of taxonomic groups studied
fact_table%>%
  filter(outcome=="abundance"&disturbance_type!="Multiple\ndisturbances")%>%
  group_by(Site_name)%>%
  summarise(taxa_count=length(unique(Highest_taxonomic_resolution)))%>%
  ungroup()%>%
  summarise(mean_taxa_count=mean(taxa_count),
            median_taxa_count=median(taxa_count),
            sd_taxa_count=sd(taxa_count),
            min_taxa_count=min(taxa_count),
            max_taxa_count=max(taxa_count),
            n_sites=n(),
            perc_over_5=length(taxa_count[taxa_count>5])/n_sites*100,
            perc_over_10=length(taxa_count[taxa_count>10])/n_sites*100)%>%
  glimpse()

#get descriptive statistics for the number of size classes studied
fact_table%>%
  filter(outcome=="abundance"&disturbance_type!="Multiple\ndisturbances")%>%
  complete(Highest_taxonomic_resolution,disturbance_type)%>%
  left_join(taxa,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution))%>%
  filter(!is.na(Functional_group_size))%>%
  group_by(Site_name)%>%
  summarise(functional_count=length(unique(Functional_group_size)))%>%
  ungroup()%>%
  summarise(mean_functional_count=mean(functional_count),
            median_functional_count=median(functional_count),
            n_sites=n(),
            perc_over_1=length(functional_count[functional_count>1])/n_sites*100,
            perc_over_2=length(functional_count[functional_count>2])/n_sites*100)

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

