#script to deduplicate results of searches
#to test the screening of studies
#for holisoils systematic map

#first import references from seaches in WoS and Scopus
library(revtools)

#import all studies
searches_compiled<- read_bibliography("data/scoping_searches/merged-ris_zotero.ris")
#find duplicates
matches <- find_duplicates(searches_compiled)
#get rid of duplicates
data_unique <- extract_unique_references(searches_compiled, matches)
#save randomly selected papers
write_bibliography(rand_pubs,
                   filename = "data/Scoping_search_2/random_selection.ris",
                   format = "ris")






#randomly select 500 publications
rand_pubs<-data_unique[sample(nrow(data_unique), 500), ]
#save randomly selected papers
write_bibliography(rand_pubs,
                   filename = "data/Scoping_search_2/random_selection.ris",
                   format = "ris")
