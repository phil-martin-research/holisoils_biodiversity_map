#deduplicate and clear references for systematic map
library(synthesisr)
library(stringr)
library(tidyverse)

#import csv file

sys_duplicates<-read.csv("data/duplicate_checking_sysrev.csv")

# first, we will remove articles that have identical titles
# this is a fairly conservative approach, so we will remove them without review
df <- deduplicate(
  sys_duplicates,
  match_by = "Title",
  method = "exact"
)

#Use string distance to identify likely duplicates
duplicates_string <- find_duplicates(
  df$Title,
  method = "string_osa",
  to_lower = TRUE,
  rm_punctuation = TRUE,
  threshold = 7
)


manual_checks <- review_duplicates(df$Title, duplicates_string)
names(manual_checks)<-c("Title","Matches")
join_check<-left_join(manual_checks,df,by="Title")
write.csv(join_check,"data/manual_deduplication_check_sysrev.csv")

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


results_bib<-write_refs(results, format="bib",file = "data/full_search/deduplicated_synthesisr.bib")

