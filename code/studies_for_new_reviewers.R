#script to select studies to test new reviewers

library(synthesisr)
library(tidyverse)


set.seed(548)

#import references
for_reviewers<-read_refs(filename = "data/for_new_reviewers/all_studies_new_reviewers.ris")

#randomly select 100 references
random_for_reviewers<-sample_n(for_reviewers, 100)

write_refs(random_for_reviewers,format = "ris",file = "data/for_new_reviewers/random_studies_for_reviewers.ris")
