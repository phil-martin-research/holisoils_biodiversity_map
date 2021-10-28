#test of revtools

library("revtools")
scoping_search<-read_bibliography(c("data/scoping_searches/wos_search_3_edit.ris","data/scoping_searches/scopus_search3.ris"))

matches<-find_duplicates(scoping_search,)


data_unique <- extract_unique_references(scoping_search, matches)

#save references
write_bibliography(data_unique,"data/scoping_searches/deduplicated_scoping_references.ris")

#test screening
screen_topics(data_unique)
