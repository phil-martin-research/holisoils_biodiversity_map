#code to produce analyses and figures related to study methodologies

#load packages

library(tidyverse)
library(cowplot)
library(ggbeeswarm)

#these are the colours to use in figures for the paper
#"#00348c", - navy blue
#"#808af0" - light blue
#"#e9ecff" - very light blue
#"#fdad00" - orange
#"#ffdf4b" - yellow
#"#fffdae" - light yellow

#blue palette - '#00348c', '#4854a3', '#7377ba', '#9a9dd1', '#c2c4e8', '#e9ecff'


#load in data on study sites
sites<-read.csv("data/extracted/sites_2023_05_03.csv")

########################################
#1 - Study design (BA, CI, BACI etc)###
########################################

#format data for analysis

#classify different studies as BA, CI, BACI, R-CI, R-BACI, blocked CI, blocked BACI, blocked R-CI, blocked R-BACI

sites$study_design<-NA
sites$study_design<-ifelse(sites$before_after==TRUE,"BA","")
sites$study_design<-ifelse(sites$controlled==TRUE,paste(sites$study_design,"CI",sep=""),sites$study_design)
sites$study_design<-ifelse(sites$randomized==TRUE,paste("R-",sites$study_design,sep=""),sites$study_design)
sites$study_design<-ifelse(sites$blocked==TRUE,paste("blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$paired==TRUE,paste("blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$study_design=="","A",sites$study_design)
sites$study_design<-ifelse(is.na(sites$study_design),"A",sites$study_design)

#create column for different disturbances
sites<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)

#reformat disturbance column
sites$disturbance<-as.factor(sites$disturbance)
sites<-sites%>%
  mutate(disturbance_label=fct_recode(disturbance,
                      "Fire"="fire",
                      "Precipitation\ndecreases"="drought",
                      "Precipitation\nincreases"="precip_inc",
                      "Windthrow"="windthrow",
                      "Pests & pathogens"="insect_pest",
                      "Pests & pathogens"="pathogen"))

# Define factor level order
design_levels <- c("A", "BA", "CI", "blocked\nCI", "R-CI", "blocked\nR-CI", "BACI", "R-BACI", "blocked\nBACI", "blocked\nR-BACI")

# Extract relevant sites and summarize data by group
site_data <- sites %>%
  group_by(study_design, exp_obs, disturbance_label) %>%
  summarise(no_studies = length(unique(Study_ID)))

# Add labels to the factors
site_data <- site_data %>%
  mutate(design_label = factor(gsub("blocked ", "blocked\n", study_design), levels = design_levels))

site_data%>%
  print(n=50)

# Reorder the factor levels
site_data$design_label <- fct_relevel(site_data$design_label, design_levels)

#plot showing whether studies are experimental or not
study_design_bar_obs_exp<-site_data%>%
  group_by(design_label,exp_obs)%>%
  summarise(no_studies=sum(no_studies))%>%
  
  ggplot(aes(x=design_label,y=no_studies,fill=exp_obs))+
  geom_bar(stat="identity",position = position_dodge())+
  theme_cowplot()+
  xlab("Study design")+
  ylab("Number of sites")+
  theme(axis.text=element_text(size=10),
        text=element_text(size=10))+
  scale_fill_manual("Study type",values = c("#808af0","#ffdf4b"))+
  scale_y_continuous(expand = c(0,0))
study_design_bar_obs_exp+
  annotate("segment",x=1,y=-42,xend=10,yend=-42,colour="black",arrow=arrow(length = unit(0.3,"cm"),type="closed"),size=2,)+
  annotate("text",x=5,y=-35,colour="black",size=4,label="Increasing methodological robustness")+
  coord_cartesian(ylim=c(0,180),clip="off")+
  theme(plot.margin = margin(0,0,2,0, "cm"))
ggsave(filename = "figures/for_paper/study_methods_counts_exp_obs.png",height=12,width=20,dpi = 300,units = "cm")

#alternative version facetted by disturbance
ggplot(site_data,aes(x=design_label,y=no_studies,fill=exp_obs))+
geom_bar(stat="identity",position = position_dodge())+
theme_cowplot()+
xlab("Study design")+
ylab("Number of sites")+
theme(axis.text=element_text(size=8),
      text=element_text(size=12),
      legend.position = "bottom")+
scale_fill_manual("Study type",values = c("#808af0","#fffdae"))+
facet_wrap(~disturbance_label,scales = "free",ncol = 2)
ggsave(filename = "figures/for_paper/study_methods_counts_exp_obs_dist.png",height=25,width=25,dpi = 300,units = "cm")

###############################################################
#2 - Study length##############################################
###############################################################

#convert  time after disturbance from days to years
sites$min_after_disturbance_years<-as.numeric(sites$Min_after_disturbance)/365
sites$max_after_disturbance_years<-as.numeric(sites$Max_after_disturbance)/365

###############################################
#histograms####################################
###############################################

#plots for both minimum and maximum time after disturbance 
#first - minimum time after disturbance
#calculate median for minimum time after disturbance
min_med<-median(sites$min_after_disturbance_years,na.rm = TRUE)

#draw plot
min_after_dist<-sites%>%
  dplyr::filter(value==TRUE&(min_after_disturbance_years)<100)%>%
  ggplot(aes(x=min_after_disturbance_years))+
  geom_histogram(fill="#0000B0",alpha=0.5)+
  theme_cowplot()+
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        text = element_text(size = 10),
        axis.text = element_text(size = 8))+
  xlab("Minimum time after disturbance (years)")+
  ylab("Number of studies")+
  scale_x_continuous(expand = c(0, 0)) +
  scale_y_continuous(expand = c(0, 0))+
  geom_vline(xintercept = min_med,lty=2,size=1)

#second - maximum time after disturbance
#calculate median for maximum time after disturbance
max_med<-median(sites$max_after_disturbance_years,na.rm = TRUE)

max_after_dist<-sites%>%
  dplyr::filter(value==TRUE&(max_after_disturbance_years)<100)%>%
  ggplot(aes(x=max_after_disturbance_years))+
  geom_histogram(fill="#0000B0",alpha=0.5)+
  theme_cowplot()+
  theme(panel.grid.major = element_blank(), 
        panel.grid.minor = element_blank(),
        text = element_text(size = 10),
        axis.text = element_text(size = 8))+
  xlab("Maximum time after disturbance (years)")+
  ylab("Number of studies")+
  scale_x_continuous(expand = c(0, 0))+
  scale_y_continuous(expand = c(0, 0))+
  geom_vline(xintercept = max_med,lty=2,size=1)

#plot both plots together
min_max_plot<-plot_grid(min_after_dist,max_after_dist,labels=c("(a)","(b)"),label_size = 10)
save_plot("figures/for_paper/min_max_histogram.png",min_max_plot,base_width=6.3,base_height=3.14)

############################################################
#violin and beeswarm plot combined#########################
###########################################################

#take data for both minimum time after disturbance and maximum time after disturbance and put them into one column

sites_years_longer<-sites%>%
  pivot_longer(cols=min_after_disturbance_years:max_after_disturbance_years,names_to="time_type",values_to = "no_years")


ggplot(sites_years_longer,aes(y=no_years,x=disturbance_label,fill=time_type))+
  geom_quasirandom(aes(colour=time_type),dodge.width=0.9,alpha=0.2)+
  geom_violin(draw_quantiles = c(0.5),alpha=0.5,dodge.width=0.9)+
  scale_y_continuous(limits = c(-1,50),expand = c(0,0))+
  scale_x_discrete(expand = c(0, 0))+
  scale_fill_manual("",values=c("#808af0","#ffdf4b"),labels=c('Maximum', 'Minimum'))+
  scale_colour_manual("",values=c("#808af0","#ffdf4b"),labels=c('Maximum', 'Minimum'))+
  ylab("Time after disturbance (years)")+
  xlab("Disturbance type")+
  theme_cowplot()+
  guides(fill = guide_legend(override.aes = list(shape = NA)))+
  theme(text=element_text(size=10),
        axis.text = element_text(size=10))
ggsave("figures/for_paper/min_max_violin.png",width = 18,height = 12,dpi = 300,units = "cm")

######################################################################################
#3 -sampling depth####################################################################
######################################################################################

#import data
fact_table<-read.csv("data/extracted/fact_table_2023_05_03.csv")

#fix the sample area so that it is a number
fact_table$sample_area<-as.numeric(fact_table$sample_area)

fact_table%>%distinct(Site_name,sampling_depth,disturbance_type)%>%#give unique values
  mutate(med_depth=median(sampling_depth,na.rm = TRUE))%>%#calculate median depth
  ggplot(aes(x=sampling_depth))+#plot this as a histogram
  geom_histogram(fill="#0000B0",alpha=0.5)+
  theme_cowplot()+
  scale_y_continuous(expand = c(0, 0))+
  scale_x_continuous(expand = c(0, 0))+
  xlab("Sampling depth (cm)")+
  ylab("Number of sites")+
  geom_vline(aes(xintercept=med_depth),size=1,lty=2)+
  theme(axis.text=element_text(size=8),
        text=element_text(size=10))
ggsave(filename = "figures/for_paper/depth_histogram.png",height=10,width=10,dpi = 300,units = "cm")


######################################################################################
#4 - sampling methods#################################################################
######################################################################################
fact_table$sampling_method<-ifelse(fact_table$sampling_method=="NA ","No details given",fact_table$sampling_method)
fact_table$sampling_method<-ifelse(fact_table$sampling_method=="","No details given",fact_table$sampling_method)
fact_table$sampling_method<-ifelse(fact_table$sampling_method=="tullgren funnel ","tullgren funnel",fact_table$sampling_method)
fact_table$sampling_method<-ifelse(fact_table$sampling_method=="tullgren funnel","Berlese-Tullgren funnel",fact_table$sampling_method)
fact_table$sampling_method<-ifelse(fact_table$sampling_method=="berlese funnel","Berlese-Tullgren funnel",fact_table$sampling_method)


sampling_method_count<-fact_table%>%distinct(Site_name,sampling_method,disturbance_type)%>%#give unique values
  group_by(sampling_method)%>%
  summarise(method_count=length(Site_name))


ggplot(sampling_method_count,aes(x=reorder(sampling_method,-method_count),y=method_count))+
  geom_bar(stat="identity")+
  theme_cowplot()+
  theme(axis.text.x = element_text(angle = 90, vjust = 0.5, hjust=1),
        axis.text=element_text(size=8),
        text=element_text(size=10))+
  xlab("Sampling/processing method")+
  ylab("Number of sites")
ggsave(filename = "figures/for_paper/sampling_processing_method.png",height=10,width=15,dpi = 300,units = "cm")
