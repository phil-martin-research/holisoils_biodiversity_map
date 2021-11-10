#script to deduplicate results of searches
#to test the screening of studies
#for holisoils systematic map

#first import references from seaches in WoS and Scopus
library(revtools)
library(tidyverse)
library(synthesisr)

#import all studies
searches_compiled<- read_bibliography("data/scoping_searches/scoping_search_2/merged-ris_zotero.ris")
#find duplicates
matches <- find_duplicates(searches_compiled)
#get rid of duplicates
data_unique <- extract_unique_references(searches_compiled, matches)
#get rid of duplicates based on titles
matches_2 <- find_duplicates(data_unique,match_variable = "title")
data_unique2 <- extract_unique_references(data_unique, matches_2)

#randomly select 500 publications
rand_pubs<-data_unique2[sample(nrow(data_unique2), 500), ]
#save randomly selected papers
write_bibliography(rand_pubs,
                   filename = "data/scoping_searches/scoping_search_2/random_selection.ris",
                   format = "ris")

#load in random publications
library("revtools")
rand_papers<-read_bibliography(c("data/scoping_searches/scoping_search_2/random_selection.ris"))

screen_titles(rand_papers)

#load in papers after title screening
post_title<-read.csv("post_title_screening.csv")
included_titles<-post_title%>%filter(screened_titles!="excluded")
#screen abstracts
screen_abstracts(included_titles)
