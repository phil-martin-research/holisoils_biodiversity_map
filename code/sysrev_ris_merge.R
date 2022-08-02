#merge sysrev and ris files

library(litsearchr)
library(dplyr)
library(metagear)
library(synthesisr)

#locate bibliographic files
bibfiles <- list.files("data/final_search_files/for_sysrev/",
                       full.names = TRUE,recursive = FALSE,
                       pattern="*ris"
)

#read in refs
imported_files <- read_refs(
  filename = bibfiles,
  return_df = TRUE)

# first, we will remove articles that have identical titles
# this is a fairly conservative approach, so we will remove them without review
df <- deduplicate(
  imported_files,
  match_by = "title",
  method = "exact"
)

# now we will use string distance to identify likely duplicates based on a threshold of similarity
duplicates_string <- find_duplicates(
  df$title,
  method = "string_osa",
  to_lower = TRUE,
  rm_punctuation = TRUE,
  threshold = 7
)

#remove true duplicates
results <- extract_unique_references(df, duplicates_string)

#import sysrev references
sysrev_output<-read.csv("data/screening/Screened_full_text.csv")

#merge references together
review_refs_merged <- left_join(sysrev_output, results, by = c("title"))

#svae csv
write.csv(review_refs_merged,"data/screening/merged_sysrev_refs.csv")
