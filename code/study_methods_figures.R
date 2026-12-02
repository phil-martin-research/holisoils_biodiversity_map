#code to produce analyses and figures related to study methodologies

#load packages

pacman::p_load(tidyverse,cowplot,scales,ggtext,lemon,ggbeeswarm,ggpattern,nlme,lme4,emmeans,grid,tibble,ggExtra,nflplotR)

#load in data on study sites
sites<-read.csv("data/extracted/sites_2024_01_16.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

########################################
#1 - Study design (BA, CI, BACI etc)###
########################################

#format data for analysis

#classify different studies as BA, CI, BACI, R-CI, R-BACI, blocked CI, blocked BACI, blocked R-CI, blocked R-BACI
sites$study_design<-NA
sites$study_design<-ifelse(sites$before_after==TRUE,"BA","")
sites$study_design<-ifelse(sites$controlled==TRUE,paste(sites$study_design,"CI",sep=""),sites$study_design)
sites$study_design<-ifelse(sites$randomized==TRUE,paste("R-",sites$study_design,sep=""),sites$study_design)
sites$study_design<-ifelse(sites$blocked==TRUE,paste("Blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$paired==TRUE,paste("Blocked",sites$study_design,sep=" "),sites$study_design)
sites$study_design<-ifelse(sites$study_design=="","A",sites$study_design)
sites$study_design<-ifelse(is.na(sites$study_design),"A",sites$study_design)

#create column for different disturbances
sites<-sites%>%gather(key="disturbance",value="value",fire,drought,precip_inc,windthrow,insect_pest,pathogen)%>%
  dplyr::filter(value==TRUE)%>%
  mutate(disturbance_type=fct_recode(
    disturbance,
    "Precipitation\nchange"="drought",
    "Precipitation\nchange"="precip_inc",
    "Pests &\npathogens"="insect_pest",
    "Pests &\npathogens"="pathogen",
    "Fire"="fire",
    "Windthrow"="windthrow"))

# Define factor level order
design_levels <- c("A", "BA", "CI", "Blocked CI", "R-CI", "Blocked R-CI", "BACI", "R-BACI", "Blocked BACI", "Blocked R-BACI")

#get number of sites for each disturbance
sites %>%
  group_by(disturbance_type)%>%
  summarise(no_studies = sum(!is.na(Site_ID)))

# Extract relevant sites and get the number and percentage of studies that use different study designs
site_data <- sites %>%
  complete(study_design, exp_obs,disturbance_type)%>%
  group_by(disturbance_type,study_design, exp_obs)%>% 
  summarise(no_studies = sum(!is.na(Site_ID)))%>%
  mutate(no_studies=if_else(no_studies==0,0.0001,no_studies),
         perc_studies=if_else(disturbance_type=="Precipitation\nchange",(no_studies/55)*100,
                              if_else(disturbance_type=="Fire",(no_studies/286)*100,
                              if_else(disturbance_type=="Pests &\npathogens",(no_studies/22)*100,(no_studies/40)*100))))

#find out how many studies use experimental/observational methods
sites %>%
  group_by(exp_obs)%>% 
  summarise(no_studies = sum(!is.na(Site_ID)))%>%
  mutate(perc_studies=(no_studies/(126+277))*100)

#find out how many studies use control-impact designs
site_data%>%filter(study_design=="CI")

#find out how many studies use a BACI design
site_data%>%
  filter(grepl("BACI",study_design))%>%
  group_by(disturbance_type)%>%
  summarise(no_studies = sum(round(no_studies)),
            perc_studies=sum(perc_studies))

#find out which designs are most used for each disturbance
site_data%>%
  arrange(desc(perc_studies))%>%
  print(n=90)

# Reorder the factor levels
site_data$design_label <- fct_relevel(site_data$study_design, design_levels)

#plot the number of studies with each design for the different disturbances
study_design_plot<-ggplot(site_data,aes(y=design_label,x=no_studies,fill=disturbance_type,pattern=exp_obs))+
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
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"),guide="none")+
  scale_pattern_manual("Observation/experimental",values = c(experimental = "stripe", observational = "none"))+
  scale_x_continuous(expand = c(0,0))+
  guides(pattern = guide_legend(override.aes = list(fill = "white")))+
  theme(legend.key.height= unit(0.5, 'cm'),
        legend.justification=c("bottom"),
        axis.text = element_text(size=8),
        axis.title = element_text(size=10),
        axis.title.y = element_text(margin = margin(t = 0, r = 30, b = 0, l = 0)),
        legend.text = element_text(size=10),
        legend.title = element_text(size=12),
        strip.text = element_text(size=10),
        panel.spacing.x = unit(2, "lines"))+
  facet_rep_wrap(~disturbance_type,repeat.tick.labels = TRUE,scales = "free_x")
study_design_plot
  
ggsave(filename = "figures/for_paper/study_methods_counts_exp_obs_dist.png",height=20,width=20,dpi = 300,units = "cm")
ggsave(filename = "figures/for_paper/study_methods_counts_exp_obs_dist.pdf",height=20,width=20,dpi = 300,units = "cm")


#percentage of sites for each design for each disturbance
ggplot(site_data,aes(y=design_label,x=perc_studies,fill=disturbance_type,pattern=exp_obs))+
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
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"),guide="none")+
  scale_x_continuous(expand = c(0,0))+
  guides(pattern = guide_legend(override.aes = list(fill = "white")))+
  theme(legend.key.height= unit(0.5, 'cm'),
        legend.justification=c("bottom"),
        axis.text = element_text(size=8),
        axis.title = element_text(size=10),
        axis.title.y = element_text(margin = margin(t = 0, r = 30, b = 0, l = 0)),
        legend.text = element_text(size=10),
        legend.title = element_text(size=12),
        strip.text = element_text(size=10),
        panel.spacing.x = unit(2, "lines"))+
  facet_rep_wrap(~disturbance_type,repeat.tick.labels = TRUE,scales = "free_x")


#chi square of this
site_data_chi <- sites %>%
  complete(study_design, exp_obs,disturbance_type)%>%
  group_by(disturbance_type,study_design, exp_obs)%>%
  summarise(no_studies = sum(!is.na(Site_ID)))%>%
  ungroup()%>%
  pivot_wider(names_from = disturbance_type,values_from = no_studies)%>%
  select(-c(exp_obs,study_design))%>%
  as.matrix()%>%
  chisq.test()

###############################################################
#2 - Study length##############################################
###############################################################

#convert  time after disturbance from days to years
sites$min_after_disturbance_years<-as.numeric(sites$Min_after_disturbance)/365
sites$max_after_disturbance_years<-as.numeric(sites$Max_after_disturbance)/365

#calculate length
sites$study_length<-sites$max_after_disturbance_years-sites$min_after_disturbance_years

############################################################
#violin and beeswarm plot combined#########################
###########################################################

#take data for both minimum time after disturbance and maximum time after disturbance and put them into one column

sites_years_longer<-sites%>%
  select(disturbance_type,min_after_disturbance_years,max_after_disturbance_years,study_length)%>%
  pivot_longer(cols=min_after_disturbance_years:study_length,names_to="time_type",values_to = "no_years")%>%
  mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Pests &\npathogens","Precipitation\nchange","Windthrow"),
         time_type_labels=fct_recode(time_type,"Maximum time\nafter disturbance"="max_after_disturbance_years",
                                     "Minimum time\nafter disturbance"="min_after_disturbance_years",
                                     "Study length"="study_length"),
         fct_relevel(time_type_labels,"Minimum time\nafter disturbance","Maximum time\nafter disturbance","Study length"))

#just include study length
study_length_plot<-sites_years_longer%>%
  filter(time_type_labels=="Study length")%>%
  ggplot(aes(y=no_years,x=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(aes(colour=disturbance_type),alpha=0.5)+
  geom_violin(draw_quantiles = c(0.5),alpha=0.5)+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  ylab(label = "Time (years)")+
  xlab(label = "Disturbance type")+
  scale_y_continuous(limits = c(-1,25),expand = c(0,0))+
  scale_x_discrete(expand = c(0, 0))+
  theme_bw()+
  guides(fill = guide_legend(override.aes = list(shape = NA)))+
  theme_cowplot()+
  theme(text=element_text(size=10),
        axis.text = element_text(size=8),
        legend.position = "none")+
  coord_cartesian(ylim = c(0,11))
study_length_plot
ggsave("figures/for_paper/total_violin.png",width = 20,height = 12,dpi = 300,units = "cm")


#calculate median length of studies
sites_years_longer%>%
  filter(time_type_labels=="Study length")%>%
  summarise(median_length=median(no_years,na.rm=TRUE))

#divide by disturbance type
sites_years_longer%>%
  filter(time_type_labels=="Study length")%>%
  group_by(disturbance_type)%>%
  summarise(median_length=median(no_years,na.rm=TRUE),
            max_length=max(no_years,na.rm=TRUE))%>%
  mutate(median_length_months=median_length*12,
         max_length_months=max_length*12)


######################################################################################
#3 -sampling depth####################################################################
######################################################################################

#import data
fact_table<-read.csv("data/extracted/fact_table_2023_05_03.csv")

#fix the sample area so that it is a number
fact_table$sample_area<-as.numeric(fact_table$sample_area)


depth_figure<-fact_table%>%distinct(Site_name,sampling_depth,disturbance_type)%>%#give unique values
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


############################################################################
#4 -  study area ###########################################################
############################################################################
area_plot<-sites%>%
mutate(disturbance_type=fct_relevel(disturbance_type,"Fire","Pests &\npathogens","Precipitation\nchange","Windthrow"))%>%
ggplot(aes(disturbance_type,as.numeric(plot_area),colour=disturbance_type,fill=disturbance_type))+
  geom_quasirandom(aes(colour=disturbance_type),alpha=0.5)+
  geom_violin(draw_quantiles = c(0.5),alpha=0.5,colour="black")+
  scale_y_continuous(limits = c(-0.1,1000000))+
  scale_colour_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  theme(legend.position = "none",
        panel.border = element_rect(colour = "black", fill=NA, linewidth=0.5))+
  labs(x="Disturbance type",y=bquote("Plot area"(m^2)))+
  coord_cartesian(ylim = c(0,10000))+
  theme_cowplot()+
  theme(text=element_text(size=10),
        axis.text = element_text(size=8),
        legend.position = "none")




#calculate median area for studies divided by disturbance type
sites%>%
  group_by(disturbance_type)%>%
  summarise(median_area=median(as.numeric(plot_area),na.rm=TRUE))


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


disturbance_reporting_plot<-ggplot(dist_intensity_presence,aes(x=disturbance_label,y=perc_present,fill=disturbance_label,colour=disturbance_label))+
  geom_bar(stat = "identity",alpha=0.7,colour="black")+
  theme_cowplot()+
  scale_y_continuous(expand = expansion(0,0))+
  scale_x_discrete(expand = expansion(0,0.5))+
  labs(x="Disturbance type",y="Percentage of sites for which\ndisturbance intensity is reported")+
  theme(text=element_text(size=10),
        axis.text = element_text(size=8))+
  scale_fill_manual("Disturbance\ntype",values = c("#ff615d","#f1e137","#3f76f2","#9a6cff"))+
  #scale_colour_manual("Disturbance\ntype",values = c("#c62b33","#bbaf00","#004bbe","#653fcb"))+
  theme(legend.position = "none")
disturbance_reporting_plot
ggsave("figures/for_paper/disturbance_intensity.png",width = 14,height = 10,dpi = 300,units = "cm")

###########################################################################
#5 - combine study length and disturbance figures##########################
###########################################################################

methods_figures<-plot_grid(study_length_plot,area_plot,depth_figure,disturbance_reporting_plot,
          labels = c("(a)","(b)","(c)","(d)"),align = "vh",axis = "b")
ggpreview(methods_figures,width = 20,height = 15,units = "cm",dpi = 300)

ggsave("figures/for_paper/combined_methods.png",methods_figures,width = 20,height = 15,units = "cm",dpi = 300)



#alternative version with scatterplot of study length and area

scatter_dist_rep_plot<-plot_grid(area_length_plot_marginal,disturbance_reporting_plot,labels = c("(a)","(b)"),align = "vh",axis = "b")

ggpreview(scatter_dist_rep_plot,width = 20,height = 10,units = "cm",dpi = 300)

ggsave("figures/for_paper/combined_length_area_disturbance.png",scatter_dist_rep_plot,width = 20,height = 10,units = "cm",dpi = 300)
