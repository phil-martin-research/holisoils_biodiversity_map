#deduplicate and clear references for systematic map
library(synthesisr)
library(stringr)
library(tidyverse)

#tidy Google scholar references and export as RIS file
gs_scraped<-read.csv("data/full_search/scholar_scraping/scholar_scraped.csv")

gs_cleaned<-data.frame(
            label=NA,
            date_generated=as.Date("05/11/21"),
            source_type=NA,
            author=gsub(".*>","",gs_scraped$AU)[1],
            year=gs_scraped$PY,
            title=gsub(".*>","",gs_scraped$TI),
            journal=NA,
            volume=NA,
            issue=NA,
            start_page=NA,
            doi=gs_scraped$DO,
            issn=NA,
            url=gs_scraped$UR,
            id=paste(gsub(".*? ", "", str_match(gs_scraped$AU, ">\\s*(.*?)\\s*;")[,2]),gs_scraped$PY,sep = ""))

ris_out <- write_refs(gs_cleaned, format = "ris", file = "data/full_search/gs_scraped.ris")


#locate bibliographic files
bibfiles <- list.files("data/full_search/",
  full.names = TRUE,recursive = FALSE,
  pattern="*ris"
)

print(bibfiles)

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


# in this example, we will use string distance to identify likely duplicates
duplicates_string <- find_duplicates(
  df$title,
  method = "string_osa",
  to_lower = TRUE,
  rm_punctuation = TRUE,
  threshold = 7
)


manual_checks <- review_duplicates(df$title, duplicates_string)

write.csv(manual_checks,"data/full_search/manual_deduplication_check.csv")

#plot string length against likelihood to be a duplicate

edited_duplicates<-read.csv("data/full_search/manual_deduplication_check.csv")

head(edited_duplicates)

ggplot(edited_duplicates,aes(length.of.string,score))+geom_point()+geom_smooth(se=F,method = "glm", method.args = list(family = "binomial"))
# it seems pretty obvious that shorter titles result in more erroneous duplicates
#being identified - I will use a string length of 50 as a threshold to check titles

#override incorrectly identified duplicates
unique_matches<-edited_duplicates%>%filter(duplicate=="no")%>% select(matches)%>%summarise(match_unique=unique(matches))


new_duplicates<-override_duplicates(duplicates_string,c(16,260,313,727,1024,1238,3036,3585,3796,3968,4119,4696,
                                        4853,4871,5017,7170,9132,9541))

#remove true duplicates
results <- extract_unique_references(df, new_duplicates)

#export results with duplicates removed
results_ris<-write_refs(results, format="ris",file = "data/full_search/deduplicated_synthesisr.ris")
results_bib<-write_refs(results, format="bib",file = "data/full_search/deduplicated_synthesisr.bib")

