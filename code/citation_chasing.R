#script to add references from backward citation chasing

rm(list = ls())

library(tidyverse)
library(synthesisr)

citation("synthesisr")

#load citations
refs<-read.csv("data/extracted/studies_2022_05_12.csv")
dois<-refs %>%
  filter(!is.na(doi)) %>%
  select(doi)

paste(as.character(dois), collapse=", ")
#use the output of this the citationchaser shiny app

#load input from full search and results from citationchaser
bibfiles <- list.files("data/citation_chasing/",
                       full.names = TRUE,recursive = FALSE,
                       pattern="*ris"
)

imported_files <- read_refs(
  filename =bibfiles,
  return_df = TRUE)

# first, we will remove articles that have identical titles
# this is a fairly conservative approach, so we will remove them without review
df <- deduplicate(
  imported_files,
  match_by = "title",
  method = "exact"
)


# in this example, we will use string distance to identify likely duplicates
duplicates_string <- find_duplicates(
  df$title,
  method = "string_osa",
  to_lower = TRUE,
  rm_punctuation = TRUE,
  threshold = 7
)

#remove true duplicates
results <- extract_unique_references(df, duplicates_string)


#load in results from citation chasing
cc <- read_refs(
  filename = "data/citation_chasing/references-2022-05-12.ris",
  return_df = TRUE)



review_refs_merged <- left_join(cc, results, by = c("title"),keep=FALSE)
review_refs_citation_chaser<-review_refs_merged%>%
  filter(filename=="data/citation_chasing/references-2022-05-12.ris")%>%
  select(1:24)

names(review_refs_citation_chaser)<-gsub("\\..*","",names(review_refs_citation_chaser))

write_refs(review_refs_citation_chaser, format="ris",file = "data/citation_chasing/deduplicated_citation_chasing.ris")
