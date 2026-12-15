### Remove data

rm(list=ls())


# Match Returns to Commercial Catches

# Purpose:
# 1. Compare DFO spawning-ground assignments to catch areas.
# 2. Identify fishing-ground mismatches.
# 3. Automatically assign GPS locations where only one
#    possible catch exists for a tag return.
# 4. Generate a list of candidate IDs for further processing.

library(lubridate)
library(ggplot2)
library(reshape)
library(pastecs)
library(raster)
library(psych)
library(Hmisc)
library(plyr)
library(PBSmapping)
library(mapdata)
#library(adehabitat)
library(PBSmodelling)
#library(maptools)
library(RColorBrewer)
library(classInt)
library(rgeos)
#library(SDMTools)
library(mapproj)
library(ggmap)
library(ggthemes)
library(maps)
library(stringr)
library(reshape2)
library(pander)
#library(xlsx)
library(measurements)
library(sp)
library(ggrepel)
library(gtools)
library(dplyr)
#library(rgdal)
library(sf)
library(data.table)


### Acoustic Herring function is out of date.
#source("C:/Users/herri/Desktop/HerringScience.github.io/Source Data/Tagging/Tag Returns/Old Files/acousticHerring.R")

# Load Data

repo <- file.path(
  "C:",
  "Users",
  "herri",
  "Desktop",
  "HerringScience.github.io"
)


loaded <- load(file.path(
  repo,
  "Source Data",
  "Tagging",
  "Tag Returns",
  "mobileF.RData"
))


x <- mobileF


# Acceptable Catch Area Names

acceptable_names <- list(
  
  ### Scots Bay was not in this list? Not sure why this is the case. Because there isn't any different variable for it maybe?

  "NB Coastal" =
    c("NB Coastal",
      "Wolfs Bank"),
  
  "Grand Manan" =
    c("Grand Manan",
      "Prong",
      "White Head",
      "White Head Grand Manan"),
  
  "Grand Manan Banks" =
    c("Grand Manan Banks",
      "Prong",
      "Southwest Bank",
      "Northeast Bank"),
  
  "Long Island" =
    c("Long Island",
      "Sandy Cove NS",
      "North West Ledge",
      "McDormant Patch"),
  
  "Trinity" =
    c("Trinity",
      "McDormant Patch"),
  
  
  ### As of 2025, Seal Island was added into the German Bank index, so I have added it into the renaming section.
  
  "German Bank" =
    c("German Bank",
      "Tear Drop",
      "SpawnTow",
      "Seal Island",
      "Gully 4Xq",
      "Undetermined",
      "German Bank (Area 7)",
      "NW of German Bank",
      "Seal Island"),
  
  # "Seal Island" =
  #   c("Seal Island",
  #     "German Bank"),
  
  "Gannet Dry Ledge" =
    c("Gannet Dry Ledge",
      "NW of German Bank",
      "German Bank",
      "Tear Drop"),
  
  "Offshore Banks" =
    c("Offshore Banks",
      "the Patch",
      "The Patch",
      "Patch")
)


# Fishing Ground QC


grounds_to_check <- names(acceptable_names)

mismatch_list <- lapply(
  grounds_to_check,
  function(g){
    
    tmp <- x %>%
      filter(Ground == g)
    
    tmp %>%
      filter(
        !(returnedArea %in% acceptable_names[[g]])
      )
    
  }
)

mismatch <- bind_rows(mismatch_list)

############################################################
# Export mismatch records
############################################################

if(nrow(mismatch) > 0){
  
  write.csv(
    mismatch, file.path(repo,
                        "Source Data",
                        "Tagging",
                        "Tag Returns",
                        "mismatchedFishingGrounds2026.csv"),
    row.names = FALSE
  )
  
}

# Automatic GPS Assignment

catchesAroundReturns <- x

catchesAroundReturns$no <- 1

solo <- catchesAroundReturns %>%
  group_by(Tag_Num) %>%
  summarise(
    no = n(),
    .groups = "drop"
  )

oneChoice <- solo %>%
  filter(no < 2)

tags <- oneChoice$Tag_Num


# GPS locations with only one possible match

jennaGPS <- catchesAroundReturns %>%
  filter(Tag_Num %in% tags)

# Remove unneeded columns

jennaGPS <- jennaGPS %>%
  select(
    -any_of(
      c(
        "extraDate",
        "minusDate",
        "id1",
        "id2",
        "no",
        "BOAT",
        "DATE"
      )
    )
  )

# Summary

cat("\nGPS assignments generated:", nrow(jennaGPS), "\n")
cat("Unique tag numbers:", length(unique(jennaGPS$Tag_Num)), "\n")

catches = read.csv(file.path(repo,
                             "Source Data",
                             "Tagging",
                             "Tag Returns",
                             "catches.csv"
            ))

## Create unique IDs for each individual catch to more easily link.

df_ <- catches %>%
  dplyr::rename(id1 = X)
  

##### I believe this commented out section is used in acousticherring. I've edited so that this is not necessary.

# # Generate ID Lookup Table
# 
# df1 <- data.frame(
#   id = unlist(id1),
#   returnNo = rep(
#     seq_along(id1),
#     lengths(id1)
#   )
# )
# 
# df2 <- data.frame(
#   id = unlist(id2),
#   returnNo = rep(
#     seq_along(id2),
#     lengths(id2)
#   )
# )
# 
# df3 <- data.frame(
#   id = psReturns$id,
#   returnNo = seq_along(psReturns$id)
# )
# 
# # Combine Candidate IDs
# 
# df_ <- bind_rows(
#   df1,
#   df2,
#   df3
# )

# Create Unique List of Candidate IDs

listofIDS <- unique(df_$id)

cat(
  "\nTotal unique candidate IDs:",
  length(listofIDS),
  "\n"
)

# Save Outputs

save(
  mismatch,
  jennaGPS,
  listofIDS,
  file = file.path(repo,
                   "Source Data",
                   "Tagging",
                   "Tag Returns",
                   "GPS_QC_Outputs2026.RData"
    ))

write.csv(
  jennaGPS,
  file.path(repo,
               "Source Data",
               "Tagging",
               "Tag Returns",
               "jennaGPS2026.csv"),
  row.names = FALSE
)

write.csv(
  data.frame(id = listofIDS),
  file.path(repo,
            "Source Data",
            "Tagging",
            "Tag Returns",
            "candidateIDs2026.csv"),
  row.names = FALSE
)
