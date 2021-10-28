#script to check produce search string
#for holisoils systematic map

#first import references from seaches in WoS and Scopus
library(revtools)
library(ggraph)
library(igraph)
library(tidyverse)

#import all studies
searches_compiled<- read_bibliography("data/scoping_searches/merged-ris_zotero.ris")
#find duplicates
matches <- find_duplicates(searches_compiled)
#get rid of duplicates
data_unique <- extract_unique_references(searches_compiled, matches)
#get rid of duplicates
#save data
write_bibliography(data_unique,
                   filename = "data/scoping_searches/no_duplicates.ris",
                   format = "ris")

#use package litsearchr to generate potentially useful search terms
library(litsearchr)

#import search results
naiveimport <-
  litsearchr::import_results(file = "data/scoping_searches/no_duplicates_zotero.ris", verbose = TRUE)

#randomly sample 1000 publications
ran_pubs<-naiveimport[sample(nrow(naiveimport), 1000), ]

#rapid keyword extraction (RAKE)
rakedkeywords <-
  litsearchr::extract_terms(
    text = paste(ran_pubs$title, ran_pubs$abstract),
    method = "fakerake",
    min_freq = 2,
    ngrams = TRUE,
    min_n = 2,
    language = "English"
  )

#tagged keywords
taggedkeywords <-
  litsearchr::extract_terms(
    keywords = ran_pubs$keywords,
    method = "tagged",
    min_freq = 2,
    ngrams = TRUE,
    min_n = 2,
    language = "English"
  )


#build keyword co-occurence network
all_keywords <- unique(append(taggedkeywords, rakedkeywords))

naivedfm <-
  litsearchr::create_dfm(
    elements = paste(ran_pubs$title, ran_pubs$abstract),
    features = all_keywords
  )

naivegraph <-create_network(
    search_dfm = naivedfm,
    min_studies = 5,
    min_occ=1
  )

#prune away less important terms
strengths<-strength(naivegraph)

data.frame(term=names(strengths), strength=strengths, row.names=NULL) %>%
  mutate(rank=rank(strength, ties.method="min")) %>%
  arrange(strength) ->
  term_strengths

#plot the strength of the terms
cutoff_fig <- ggplot(term_strengths, aes(x=rank, y=strength, label=term)) +
  geom_line() +
  geom_point() +
  geom_text(data=filter(term_strengths, rank>5), hjust="right", nudge_y=20, check_overlap=TRUE)

cutoff_fig

#identify change in keyword importance using cumulative percentages
cutoff_perc <-find_cutoff(
    naivegraph,
    method = "cumulative",
    percent=0.5
  )
#plot cutoff on figure
cutoff_fig+geom_hline(yintercept=cutoff_perc, linetype="dashed")

#identify change in keyword importance using changepoints
cutoff_changepoint <-find_cutoff(
  naivegraph,
  method = "changepoint",
  knot_num =3 
)
#plot cutoff on figure
cutoff_fig+geom_hline(yintercept=cutoff_changepoint, linetype="dashed")

#reduce graph using changepoint method
reducedgraph <-reduce_graph(naivegraph, cutoff_strength = cutoff_changepoint[2])

searchterms <- get_keywords(reducedgraph)

write.csv(searchterms, "data/Scoping_searches/search_terms_litsearchr.csv")
