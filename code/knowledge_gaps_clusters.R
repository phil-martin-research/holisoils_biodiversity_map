#analysis of knowledge clusters and gaps

rm(list = ls())

library(cowplot)
library(tidyverse)
library(treemap)
library(ggdendro)
library(taxize)
library(ggtree)

#load in data
fact_table<-read.csv("data/extracted/fact_table_2023_05_03.csv")  
taxa<-read.csv("data/extracted/taxa_2023_05_05.csv")

#these are the colours to use in figures for the paper
#"#00348c",
#"#fdad00",
#"#808af0",
#"#ffdf00"

###############################
#1- size class vs disturbance##
###############################

#size class heatmap
size_heatmap<-fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,
                                     "multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow",
                                     "multiple\ndisturbances"="insect pests and drought",
                                     "precipitation\ndecreases"="drought",
                                     "precipication\nincreases"="precipication increases",
                                     "pests & pathogens"="insect pests",
                                     "pests & pathogens"="pathogens"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipication\nincreases",
                                      "windthrow","pests & pathogens","multiple\ndisturbances"))%>%
  left_join(taxa,by = "Highest_taxonomic_resolution")%>%
  filter(Functional_group_size!="?"&
           !is.na(Functional_group_size))%>%
  group_by(Functional_group_size,disturbance_type,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  #mutate(Functional_group_size=fct_relevel(Functional_group_size,"megafauna"))%>%
  complete(Functional_group_size, disturbance_type, fill = list(heat_count = 0))%>%
  mutate(countfactor=cut(heat_count,breaks=c(-1,0,5,10,25,50,max(heat_count,na.rm=TRUE)),
                         labels=c("0","1-5","6-10","11-25","26-50","50-164")))%>%
  mutate(countfactor=factor(as.character(countfactor), levels=rev(levels(countfactor))))%>%
  ggplot(aes(y=reorder(disturbance_type ,desc(disturbance_type)),x=Functional_group_size,
             fill=countfactor))+
  geom_tile(colour = "white",size=3)+
  theme_cowplot()+
  scale_fill_manual("No. of sites",values=rev(c("#FFFFFF","#FFE7BF","#FFD07F","#FFB83F","#FFA100")), na.value = "grey90")+
  xlab("Faunal size class")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = expansion(mult=c(0.4,0)))+
  ylab("Disturbance type")+
  draw_image("data/images/carabid_vector.png",x=0.5,y=-0.8,scale=1.4)+
  draw_image("data/images/collembola_vector.png",x=1.5,y=-0.8,scale=1.3)+
  draw_image("data/images/nematode_vector.png",x=2.5,y=-0.8,scale=0.8)+
  theme(text=element_text(size=8),axis.text = element_text(size = 8),
        legend.key.height= unit(1, 'cm'),legend.key.width=unit(1,'cm'),
        legend.text=element_text(face="bold"),
        plot.background=element_blank(),
        panel.border=element_blank(),
        axis.line=element_blank(),
        axis.ticks=element_blank())
size_heatmap
ggsave(filename = "figures/for_paper/size_class_heatmap.png",height=10,width=10,dpi = 600,units = "cm")

#####################################
#2-Phylogenetic treemap##############
#####################################

names(fact_table)

#count the number of sites where organisms were identified
#for a particular order
order_count<-fact_table%>%
  left_join(taxa,by="Highest_taxonomic_resolution")%>%
  group_by(order)%>%
  summarise(site_count=n_distinct(Site_name))%>%
  filter(!is.na(order)&order!="")%>%
  mutate(sqrt_count=sqrt(site_count))

#assign id as the order for each taxonomic group to allow for join later on
order_count$id<-order_count$order

#use taxize to find taxonomy for different orders
order_class<-classification(order_count$order, db = "itis")
order_tree<-class2tree(order_class,check=TRUE) 

#plot this data as a tree using ggtree
tree_tips<-ggtree(order_phylo, branch.length = "none", layout = "circular") +
  geom_tiplab2(hjust = -0.25,size=4)+scale_x_continuous(expand = expansion(mult=c(0.05,0.40)))
#crate dataframe to associate label tips with numbers of sites at which data was recorded
d1<-data.frame(id=order_phylo$tip.label)%>%
  left_join(order_count,by="id")
#plot tips with colour and size that varies depending on the number of sites at which
#data for each order was recorded
tree_tips2<-tree_tips%<+% d1 + geom_tippoint(aes(fill=site_count,size=site_count),shape=21)+
  scale_fill_continuous("No. of sites",guide = "legend",limits=c(1,150),breaks=c(10,25,50,75,100,125,150),low ="light grey",high="#00348c",na.value = "white",trans="sqrt")+
  scale_size_continuous("No. of sites",range = c(1, 12),limits=c(1,150),breaks=c(10,25,50,75,100,125,150))+
  theme(legend.position = "bottom",
        text=element_text(size=8),
        axis.text = element_text(size=6))+
  guides(fill=guide_legend(nrow=1))
tree_tips2
ggsave(filename = "figures/for_paper/order_phylogeny_count_v2.png",height=17,width=17,dpi = 300,units = "cm")


#combine size class and phylogeny into one figure

################################################
#3 - outcomes###################################
################################################

#outcome vs disturbance heatmap
table_check<-fact_table%>%
  mutate(disturbance_type=fct_recode(disturbance_type,"multiple\ndisturbances"="insect pests and fire",
                                     "multiple\ndisturbances"="insect pests and windthrow","precipitation\ndecreases"="drought",
                                     "precipitation\nincreases"="precipication increases","pests and\npathogens"="pathogens",
                                     "pests and\npathogens"="insect pests","multiple\ndisturbances"="insect pests and drought"))%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"fire","precipitation\ndecreases","precipitation\nincreases",
                                      "windthrow","pests and\npathogens","multiple\ndisturbances"))%>%
  group_by(disturbance_type,outcome,.drop = FALSE)%>%
  summarise(heat_count=n_distinct(Site_name))%>%
  ungroup %>%
  complete(outcome, disturbance_type, fill = list(heat_count = 0))
ggplot(data=table_check,aes(x=disturbance_type,y=reorder(outcome,desc(outcome)),
                            fill=heat_count))+
  geom_tile(colour = "black")+
  theme_cowplot()+
  scale_fill_continuous("No. of sites",low ="white",high="#0000B0",na.value = "white",trans="sqrt")+
  theme(text=element_text(size=12),axis.text = element_text(size = 12))+
  ylab("Outcome")+
  scale_x_discrete(expand = c(0,0))+
  scale_y_discrete(expand = c(0,0))+
  xlab("Disturbance type")+
  theme(axis.text=element_text(size=12),
        text=element_text(size=12))+
  theme(legend.key.height = unit(1,"cm"))
ggsave(filename = "figures/for_paper/outcome_disturbance_heatmap.png",height=17,width=24,dpi = 300,units = "cm")

