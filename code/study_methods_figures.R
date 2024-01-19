#code to produce analyses and figures related to study methodologies

#load packages

pacman::p_load(tidyverse,cowplot,scales,ggtext,lemon,ggbeeswarm,ggpattern,nlme,lme4,emmeans)

#these are the colours to use in figures for the paper
#"#00348c", - navy blue
#"#808af0" - light blue
#"#e9ecff" - very light blue
#"#fdad00" - orange
#"#ffdf4b" - yellow
#"#fffdae" - light yellow

#blue palette - '#00348c', '#4854a3', '#7377ba', '#9a9dd1', '#c2c4e8', '#e9ecff'


#load in data on study sites
sites<-read.csv("data/extracted/sites_2024_01_16.csv")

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

unique(sites$disturbance)

sites<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  mutate(disturbance_type=fct_recode(
    disturbance,
    "Precipitation\nchange"="drought",
    "Precipitation\nchange"="precip_inc",
    "Pests & pathogens"="insect_pest",
    "Pests & pathogens"="pathogen",
    "Fire"="fire",
    "Windthrow"="windthrow"))

# Define factor level order
design_levels <- c("A", "BA", "CI", "blocked\nCI", "R-CI", "blocked\nR-CI", "BACI", "R-BACI", "blocked\nBACI", "blocked\nR-BACI")

# Extract relevant sites and summarize data by group
site_data <- sites %>%
  complete(study_design, exp_obs,disturbance_type)%>%
  group_by(disturbance_type,study_design, exp_obs)%>% 
  summarise(no_studies = sum(!is.na(Site_ID)))%>%
  mutate(no_studies=if_else(no_studies==0,0.0001,no_studies))

# Add labels to the factors
site_data <- site_data %>%
  mutate(design_label = factor(gsub("blocked ", "blocked\n", study_design), levels = design_levels))

# Reorder the factor levels
site_data$design_label <- fct_relevel(site_data$design_label, design_levels)

site_data<-site_data%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\nchange","Windthrow","Pests & pathogens"))


ggplot(site_data,aes(y=design_label,x=no_studies,fill=disturbance_type,pattern=exp_obs))+
  geom_bar_pattern(stat="identity",
                   position = position_dodge(preserve = "single"),
                   color = "black", 
                   pattern_fill = "black",
                   pattern_angle = 45,
                   pattern_density = 0.1,
                   pattern_spacing = 0.025,
                   pattern_key_scale_factor = 0.6,
                   alpha=0.8)+
theme_cowplot()+
ylab("Study design")+
xlab("Number of sites")+
theme(axis.text=element_text(size=12),
      text=element_text(size=14),
      legend.position = "bottom",
      legend.box="vertical",
      legend.margin=margin())+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  scale_pattern_manual("Observation/experimental",values = c(experimental = "stripe", observational = "none"))+
  guides(fill = guide_legend(override.aes = list(pattern = "none")),
         pattern = guide_legend(override.aes = list(fill = "white")))+
  scale_x_continuous(trans = "sqrt")+
  theme(legend.key.height= unit(0.5, 'cm'))
ggsave(filename = "figures/for_paper/study_methods_counts_exp_obs_dist.png",height=25,width=25,dpi = 300,units = "cm")

###############################################################
#2 - Study length##############################################
###############################################################

#convert  time after disturbance from days to years
sites$min_after_disturbance_years<-as.numeric(sites$Min_after_disturbance)/365
sites$max_after_disturbance_years<-as.numeric(sites$Max_after_disturbance)/365

#calculate length
sites$study_length<-sites$max_after_disturbance_years-sites$min_after_disturbance_years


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
  select(disturbance_type,min_after_disturbance_years,max_after_disturbance_years,study_length)%>%
  pivot_longer(cols=min_after_disturbance_years:study_length,names_to="time_type",values_to = "no_years")%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Precipitation\nchange","Windthrow","Pests & pathogens"),
         time_type_labels=fct_recode(time_type,"Maximum time\nafter disturbance"="max_after_disturbance_years",
                                     "Minimum time\nafter disturbance"="min_after_disturbance_years",
                                     "Study length"="study_length"),
         fct_relevel(time_type_labels,"Minimum time\nafter disturbance","Maximum time\nafter disturbance","Study length"))


ggplot(sites_years_longer,aes(y=no_years,x=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(aes(colour=disturbance_type),alpha=0.2)+
  geom_violin(draw_quantiles = c(0.5),alpha=0.5)+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  ylab(label = "Time (years)")+
  xlab(label = "Disturbance type")+
  facet_wrap(~time_type_labels,scales = "free_y")+
  scale_y_continuous(limits = c(-1,100),expand = c(0,0))+
  scale_x_discrete(expand = c(0, 0))+
  theme_bw()+
  guides(fill = guide_legend(override.aes = list(shape = NA)))+
  theme(text=element_text(size=10),
        axis.text = element_text(size=8),
        legend.position = "bottom")
ggsave("figures/for_paper/min_max__total_violin.png",width = 30,height = 12,dpi = 300,units = "cm")

#just include study length
sites_years_longer%>%
  filter(time_type_labels=="Study length")%>%
  ggplot(aes(y=no_years,x=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(aes(colour=disturbance_type),alpha=0.2)+
  geom_violin(draw_quantiles = c(0.5),alpha=0.5)+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#72aedf","#a07aff"))+
  ylab(label = "Time (years)")+
  xlab(label = "Disturbance type")+
  scale_y_continuous(limits = c(-1,50),expand = c(0,0),trans="sqrt")+
  scale_x_discrete(expand = c(0, 0))+
  theme_bw()+
  guides(fill = guide_legend(override.aes = list(shape = NA)))+
  theme(text=element_text(size=10),
        axis.text = element_text(size=10),
        legend.position = "none")
ggsave("figures/for_paper/total_violin.png",width = 20,height = 12,dpi = 300,units = "cm")
  


sites$max_year<-(as.numeric(sites$Max_after_disturbance)/365)
sites$max_year_log<-log(sites$max_year)

sites_subset<-sites%>%filter(max_year>0&!is.na(max_year))

#model differences
max_model<-lme(max_year_log~disturbance_label-1,random=~1|Study_ID,data=sites_subset,na.action = na.omit)
summary(max_model)

emmeans(max_model,list(pairwise ~ disturbance_label), adjust = "tukey")

exp(max_model$coefficients$fixed)

#now do the same for minimum values 
sites$min_year<-(as.numeric(sites$Min_after_disturbance)/365)
sites$min_year_log<-log(sites$min_year)

sites_subset_min<-sites%>%filter(min_year>0&!is.na(min_year))

#model differences
min_model<-lme(min_year_log~disturbance_label-1,random=~1|Study_ID,data=sites_subset_min,na.action = na.omit)
summary(min_model)
exp(min_model$coefficients$fixed)

emmeans(min_model,list(pairwise ~ disturbance_label), adjust = "tukey")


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
