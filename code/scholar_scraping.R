#script to scrape papers from google scholar
library(GSscraper,attach.required = TRUE)
#use terms based on our keywords
#Google Scholar does not allow full boolean functionality so the search string is simplified
#relative to our full strings used on other search platforms
gs_test_results<-save_and_scrapeGS(and_terms = c('forest', 'soil', 'fauna'),
                 or_terms=c('drought', 'fire','wind','storm','precipitation','bark beetle','pathogen'),
                 pages = 100,backoff=TRUE,incl_cit=FALSE,incl_pat=FALSE)
write.csv(gs_test_results,file = "data/full_search//scholar_scraped.csv")

