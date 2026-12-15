
# remove everything in the workspace
rm(list = ls())

# Match Returns to Commercial Catch for GPS Location


library(dplyr)
library(lubridate)
library(data.table)

repo <- file.path(
  "C:",
  "Users",
  "herri",
  "Desktop",
  "HerringScience.github.io"
)

# Load Data

catches <- read.csv(
  file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "catches.csv"
  )
)

grounds <- read.csv(
  file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "commercialcatchGrounds.csv"
  )
)
## Brittni's returns. This is replaced with Full Returns.

# rawReturn <- read.csv(
#   file.path(
#     repo,
#     "Source Data",
#     "Tagging",
#     "Tag Returns",
#     "rawReturn.csv"
#   ))


rawReturn <- read.csv(
  file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "Full Returns.csv"))

# Format Commercial Catch Data
catches$LAND_DATE <- as.Date(catches$LAND_DATE)

# Attach Ground Names

ccatches <- merge(
  catches,
  grounds,
  by.x = "Ground",
  by.y = "Name",
  all.x = TRUE
)

# Format Returns

rawReturn$Date <- as.Date(
  rawReturn$Date,
  format = "%Y-%m-%d"
)

rawReturn$returnedDate <- as.Date(
  rawReturn$returnedDate,
  format = "%Y-%m-%d"
)


# Purse Seine Returns Only

psReturns <- rawReturn %>%
  filter(GearType == "Purse Seine")

psReturns$id <- paste(
  psReturns$returnedDate,
  psReturns$ReturnedBoat
)

# Create Catch IDs

ccatches$id <- paste(
  ccatches$LAND_DATE,
  ccatches$Vessel.name
)

# Candidate Catches

listofIDS <- unique(psReturns$id)

potentialCatchLocations <- ccatches %>%
  filter(id %in% listofIDS)

# Link Catches to Returns

returnsAndCCatch <- merge(
  potentialCatchLocations,
  psReturns,
  by = "id"
)

# Formatting

returnsAndCCatch$Tag_Num <- as.numeric(
  returnsAndCCatch$Tag_Num
)

returnsAndCCatch <- returnsAndCCatch[
  order(
    returnsAndCCatch$returnedDate,
    returnsAndCCatch$Tag_Num
  ),
]

returnsAndCCatch$catchAREA <- as.character(
  returnsAndCCatch$returnedArea
)

# Add Return GPS Information

returnGPS <- read.csv(
  file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "returnGPS.csv"
  )
)

keepCols <- c(
  "Tag_Num",
  "X",
  "Y"
)

returnGPS <- returnGPS[, keepCols]

returnsAndCCatch <- returnsAndCCatch %>%
  left_join(
    returnGPS,
    by = "Tag_Num"
  )

# Save

save(
  returnsAndCCatch,
  file = file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "returnsAndCCatch2026.RData"
  )
)

write.csv(
  returnsAndCCatch,
  file = file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "returnsAndCCatch2026.csv"
  ),
  row.names = FALSE
)