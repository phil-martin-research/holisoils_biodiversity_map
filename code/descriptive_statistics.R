#script to produce some descriptive statistics
rm(list = ls())

#load packages
pacman::p_load(tidyverse,cowplot)

devtools::install_github('guillembagaria/ggbiome', build_vignettes = TRUE)

#load data
studies<-read.csv("data/extracted/studies_2024_01_16.csv")
sites<-read.csv("data/extracted/sites_2024_03_27.csv")
fact_table<-read.csv("data/extracted/fact_table_2024_01_16.csv")

##############################################################
#1 - statistics on countries##################################
##############################################################

sites%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Site_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on precipitation change
sites%>%
  filter(drought==TRUE|precip_inc==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on windthrow
sites%>%
  filter(windthrow==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on pests and pathogens
sites%>%
  filter(insect_pest==TRUE|pathogen==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

#filter to only include studies on fire
sites%>%
  filter(fire==TRUE)%>%
  group_by(Regions)%>%
  summarise(no_sites=length(Study_ID))%>%
  arrange(desc(no_sites))

