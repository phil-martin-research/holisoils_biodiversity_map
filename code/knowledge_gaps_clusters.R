#analysis of knowledge clusters and gaps

rm(list = ls())

pacman::p_load(cowplot,tidyverse,treemap,ggdendro,taxize,ggtree,grid,lemon)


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

###############################
#1- size class vs disturbance##
###############################

#to do:
#1 - tidy up this code so that it's more compact and easier to follow
#2 - fix problem of order in which disturbances plot - DONE
#3 - heatmap with taxonomic order vs disturbance type - DONE
#4 - similar heatmap with trophic information for a subset of studies
#5 - add numbers of sites to outcome heatmap - Done
#6 - rework study design figure - DONE
#7 - change labels for study length figure - DONE
#8 - change colours for disturbance intensity plot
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


size_count<-fact_table%>%
  select(disturbance_type,Highest_taxonomic_resolution,Site_name)%>%
  dplyr::left_join(taxa,by = join_by(Highest_taxonomic_resolution==highest_taxonomic_resolution))%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  mutate(countfactor=cut(heat_count,breaks=c(-1,0,5,10,25,50,max(heat_count,na.rm=TRUE)),
                         labels=c("0","1-5","6-10","11-25","26-50","50-165")))%>%
  mutate(countfactor=factor(as.character(countfactor), levels=rev(levels(countfactor))))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\nchange",
                                      "Windthrow","Pests &\npathogens","Multiple\ndisturbances"))
  

size_heatmap<-ggplot(size_count,aes(y=reorder(disturbance_type ,desc(disturbance_type)),x=Functional_group_size,
             fill=countfactor))+
  geom_tile(colour = "white",size=3)+
  geom_text(data=size_count,aes(label=heat_count),colour="black",size=4)+
  theme_cowplot()+
  scale_fill_manual("No. of sites",values=rev(c("grey90","#e9ecff","#b8bae2","#878ac5","#535da8","#00348c")), na.value = "grey90")+
  xlab("Faunal size class")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = expansion(mult=c(0.4,0)))+
  ylab("Disturbance type")+
  draw_image("data/images/carabid_vector.png",x=0.5,y=-0.8,scale=1.4)+
  draw_image("data/images/collembola_vector.png",x=1.5,y=-0.8,scale=1.3)+
  draw_image("data/images/nematode_vector.png",x=2.5,y=-0.8,scale=0.8)+
  theme(text=element_text(size=10),axis.text = element_text(size = 10),
        legend.key.height= unit(0.7, 'cm'),legend.key.width=unit(0.7,'cm'),
        legend.text=element_text(face="bold"),
        plot.background=element_blank(),
        panel.border=element_blank(),
        axis.line=element_blank(),
        axis.ticks=element_blank(),
        legend.position = "bottom",
        legend.justification = "left")+
  guides(fill = guide_legend(reverse = TRUE))
size_heatmap
ggsave(filename = "figures/for_paper/size_class_heatmap.png",height=10,width=10,dpi = 600,units = "cm")

#####################################
#2-order heatmap##############
#####################################

#automate finding taxonomic orders
order_class<-classification(taxa$highest_taxonomic_resolution, db = "gbif")

#count the number of sites where organisms were identified
#for a particular order


order_count<-taxa%>%
  right_join(fact_table, join_by(highest_taxonomic_resolution == Highest_taxonomic_resolution))%>%
  select(highest_taxonomic_resolution,Functional_group_size,taxon_to_use,Site_name,disturbance_type)%>%
group_by(highest_taxonomic_resolution,taxon_to_use, Functional_group_size, disturbance_type) %>%
  summarise(site_count = n_distinct(Site_name))%>%
  ungroup() %>%
  filter(!is.na(taxon_to_use) & taxon_to_use != "")%>%
  mutate(
    sqrt_count = sqrt(site_count),
    disturbance_type = fct_relevel(disturbance_type, "Fire", "Precipitation\nchange", "Windthrow", "Pests &\npathogens", "Multiple\ndisturbances"),
    Functional_group_size = fct_relevel(Functional_group_size, "macrofauna", "mesofauna", "microfauna", "?"),
    numeric_level = if_else(Functional_group_size == "macrofauna", 1,
                            if_else(Functional_group_size == "mesofauna", 2,
                                    if_else(Functional_group_size == "microfauna", 3, 4))),
    order = fct_reorder(taxon_to_use, numeric_level,.desc = FALSE))


#create grid with all possibilities
fact_expand<-expand.grid(Highest_taxonomic_resolution=unique(fact_table$Highest_taxonomic_resolution),
                         disturbance_type=unique(fact_table$disturbance_type))
fact_expand_join<-fact_expand%>%left_join(taxa,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution))%>%
                                full_join(order_count,join_by(Highest_taxonomic_resolution == highest_taxonomic_resolution,disturbance_type == disturbance_type))%>%
                                select(Highest_taxonomic_resolution,disturbance_type,Functional_group_size.x,taxon_to_use.x,site_count)

fact_expand_join<-dplyr::rename(fact_expand_join,Functional_group_size = Functional_group_size.x)
fact_expand_join<-dplyr::rename(fact_expand_join,taxon_to_use = taxon_to_use.x)

fact_expand_join2<-fact_expand_join%>%mutate(site_count=if_else(is.na(site_count),0,site_count))%>%
                  filter(!is.na(taxon_to_use) & taxon_to_use != "")%>%
                  group_by(taxon_to_use, Functional_group_size, disturbance_type)%>%
                  summarise(site_count = sum(site_count))%>%
                  ungroup%>%
                  mutate(
                  disturbance_type = fct_relevel(disturbance_type, "Fire", "Precipitation\nchange", "Windthrow", "Pests &\npathogens", "Multiple\ndisturbances"),
                  Functional_group_size = fct_relevel(Functional_group_size, "macrofauna", "mesofauna", "microfauna", "?"),
                  numeric_level = if_else(Functional_group_size == "macrofauna", 1,
                            if_else(Functional_group_size == "mesofauna", 2,
                                    if_else(Functional_group_size == "microfauna", 3, 4))),
    order = fct_reorder(taxon_to_use, numeric_level,.desc = FALSE))


taxon_plot<-ggplot(fact_expand_join2,aes(y=disturbance_type,x=order,fill=site_count))+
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
        axis.line = element_line(colour = 'black', linewidth = 0.25))

taxon_plot

ggsave(filename = "figures/for_paper/taxa_disturbance_heatmap.png",height=8,width=20,dpi = 600,units = "cm")
ggsave(filename = "figures/for_paper/taxa_disturbance_heatmap.pdf",height=8,width=20,dpi = 600,units = "cm")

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

