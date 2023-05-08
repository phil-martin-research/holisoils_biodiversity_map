#analysis of knowledge clusters and gaps

rm(list = ls())

library(cowplot)
library(tidyverse)
library(treemap)
library(ggdendro)
library(taxize)
library(ggtree)
library(ggplot2)


#load in data
fact_table<-read.csv("data/extracted/fact_table_2023_05_03.csv")  
taxa<-read.csv("data/extracted/taxa_2023_05_05.csv")

###############################
#1- size class vs disturbance##
###############################

#taxonomic heatmap
fact_table%>%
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
  scale_y_discrete(expand = expand_scale(mult=c(0.4,0)))+
  ylab("Disturbance type")+
  draw_image("data/images/carabid_vector.png",x=0.5,y=-0.8,scale=1.4)+
  draw_image("data/images/collembola_vector.png",x=1.5,y=-0.8,scale=1.3)+
  draw_image("data/images/nematode_vector.png",x=2.5,y=-0.8,scale=0.8)+
  theme(text=element_text(size=14),axis.text = element_text(size = 10),
        legend.key.height= unit(1, 'cm'),legend.key.width=unit(1,'cm'),
        legend.text=element_text(face="bold"),
        plot.background=element_blank(),
        panel.border=element_blank(),
        axis.line=element_blank(),
        axis.ticks=element_blank())
ggsave(filename = "figures/for_paper/size_class_heatmap.png",height=15,width=15,dpi = 600,units = "cm")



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

order_count%>%
  print(n=40)

order_count$id<-order_count$order

#use taxize to find taxonomy for different orders
order_class<-classification(order_count$order, db = "itis")
order_tree<-class2tree(order_class,check=TRUE) 

#create an object based on the phlogenetic tree produced by taxize
order_phylo<-order_tree$phylo

order_phylo$site_count<-order_count$site_count


order_tree$phylo$tip.label


#try plotting this with ggplot
tree_tips<-ggtree(order_phylo,branch.length = "none",layout = "circular")+
  geom_tiplab2(hjust=-0.5)+
  geom_tippoint(aes(color=tip.label))+
  scale_x_continuous(expand = expansion(mult=c(0.05,0.40)))


?geom_tippoint

order_phylo$count

ggtree(order_phylo,branch.length = "none")+
  geom_text(aes(label=node),hjust=-0.3)

#add points to tip
tree_tips+
  geom_tippoint(aes(color=count))

order_phylo$count

#put a point representing Dermaptera
tree_tips+
  geom_point2(aes(subset=(node==7)),shape=16,size=3.87)+#dermaptera
  geom_point2(aes(subset=(node==4)),shape=16,size=7.07)+#blattodea
  geom_point2(aes(subset=(node==17)),shape=16,size=4.24)+#orthoptera
  geom_point2(aes(subset=(node==22)),shape=16,size=1)+#Siphonaptera
  geom_point2(aes(subset=(node==5)),shape=16,size=11.5)+#Coleoptera
  geom_point2(aes(subset=(node==23)),shape=16,size=4.8)+#thysanoptera
  geom_point2(aes(subset=(node==9)),shape=16,size=4.9)+#hemiptera
  geom_point2(aes(subset=(node==3)),shape=16,size=1.41)+#archaeognatha
  geom_point2(aes(subset=(node==6)),shape=16,size=10.5)+#collembola
  geom_point2(aes(subset=(node==24)),shape=16,size=2.45)+#trombidiformes
  geom_point2(aes(subset=(node==16)),shape=16,size=6.48)+#oribatida
  geom_point2(aes(subset=(node==12)),shape=16,size=5.10)+#mesostigmata
  geom_point2(aes(subset=(node==2)),shape=16,size=7.55)+#araneae
  geom_point2(aes(subset=(node==14)),shape=16,size=4.12)+#opilones
  geom_point2(aes(subset=(node==18)),shape=16,size=1)+#palpigradi
  geom_point2(aes(subset=(node==19)),shape=16,size=5.66)+#pseudoscorpion
  geom_point2(aes(subset=(node==21)),shape=16,size=1.41)+#scorpiones
  geom_point2(aes(subset=(node==11)),shape=16,size=6.24)+#isopoda
  geom_point2(aes(subset=(node==1)),shape=16,size=3)+#amphipoda
  geom_point2(aes(subset=(node==15)),shape=16,size=4.8)+#opisthopora
  geom_point2(aes(subset=(node==8)),shape=16,size=3.74)+#enchytraeidae
  geom_point2(aes(subset=(node==13)),shape=16,size=1.41)+#neoophora
  geom_point2(aes(subset=(node==10)),shape=16,size=3.46)+#homoptera
  geom_point2(aes(subset=(node==20)),shape=16,size=3.61)#psocoptera
ggsave("figures/for_paper/order_phylogeny_count.png",width = 20,height = 20,units="cm",dpi=300)

?ggtree

#play around with ggtree examples

set.seed(2020)
x <- rtree(30)
d <- data.frame(label=x$tip.label, var1=abs(rnorm(30)), var2=abs(rnorm(30)))
tree <- full_join(x, d, by='label')
trs <- list(TREE1 = tree, TREE2 = tree)



class(trs) <- 'treedataList'
ggtree(trs) + facet_wrap(~.id) + 
  geom_tippoint(aes(subset=.id == 'TREE1', colour=var1)) + 
  scale_colour_gradient(low='blue', high='red') +  
  ggnewscale::new_scale_colour()  + 
  geom_tippoint(aes(colour=var2), data=td_filter(.id == "TREE2")) + 
  scale_colour_viridis_c()


dput(order_phylo)


#attempt to fix code

tree_tips<-ggtree(order_phylo, branch.length = "none", layout = "circular") +
  geom_tiplab2(hjust = -0.25)


d1<-data.frame(id=order_phylo$tip.label)%>%
  left_join(order_count,by="id")

tree_tips%<+% d1 + geom_tippoint(aes(fill=site_count,size=site_count),shape=21)+
  scale_color_continuous()+
  scale_fill_viridis_c("No. of sites",guide = "legend") +
  scale_size_continuous("No. of sites",range = c(1, 12))
ggsave(filename = "figures/for_paper/order_phylogeny_count_v2.png",height=17,width=17,dpi = 300,units = "cm")


