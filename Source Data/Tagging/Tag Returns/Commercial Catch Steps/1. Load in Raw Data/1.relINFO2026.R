### Remove data

rm(list=ls())

#Libraries used

library(PBSmapping)
library(plyr)

### Load Data

repo <- file.path(
  "C:",
  "Users",
  "herri",
  "Desktop",
  "HerringScience.github.io"
)


rel <- read.csv(
  file.path(repo,
                "Main Data",
                "TaggingEvents.csv"))

polysT <- read.csv(
  file.path(repo,
            "Box Coordinates",
            "timGrounds.csv"))

polysNAFO <- read.csv(
  file.path(repo,
            "Main Data",
            "NAFO_subunits.csv"))


# Summarize tagging events


relINFO <- rel %>%
  mutate(
    RELEASE_DATE = as.Date(Date),
    X = Lon,
    Y = Lat
  ) %>%
  group_by(
    RELEASE_DATE,
    X,
    Y,
    Vessel,
    Tagger
  ) %>%
  summarise(
    no_tags = n(),
    .groups = "drop"
  ) %>%
  arrange(RELEASE_DATE) %>%
  mutate(
    set = row_number(),
    RELEASE_VESSEL = Vessel,
    Year = year(RELEASE_DATE),
    month = month(RELEASE_DATE),
    Julian = yday(RELEASE_DATE),
    week = isoweek(RELEASE_DATE)
  ) %>%
  select(
    set,
    X,
    Y,
    RELEASE_DATE,
    RELEASE_VESSEL,
    Tagger,
    no_tags,
    Year,
    month,
    Julian,
    week
  )



### Fishing Ground Polygons

grounds.list <- list(
  "NB Coastal"        = polysT[polysT$Box == "NB Coastal", ],
  "Grand Manan"       = polysT[polysT$Box == "Grand Manan", ],
  "Grand Manan Banks" = polysT[polysT$Box == "Grand Manan Banks", ],
  "Long Island"       = polysT[polysT$Box == "Long Island", ],
  "German Bank"       = polysT[polysT$Box == "German Bank", ],
  "Seal Island"       = polysT[polysT$Box == "Seal Island", ],
  "Scots Bay"         = polysT[polysT$Box == "Scots Bay", ],
  "Yankee Bank"       = polysT[polysT$Box == "Yankee Bank", ],
  "Trinity"           = polysT[polysT$Box == "Trinity", ],
  "Browns Bank"       = polysT[polysT$Box == "Browns Bank", ],
  "SW Grounds"        = polysT[polysT$Box == "SW Grounds", ],
  "Gannet Dry Ledge"  = polysT[polysT$Box == "Gannet Dry Ledge", ],
  "Lurcher"           = polysT[polysT$Box == "Lurcher", ]
)


### NAFO Polygons

nafo.list <- list(
  "5Yb" = polysNAFO[polysNAFO$Area == "5Yb", ],
  "4Xr" = polysNAFO[polysNAFO$Area == "4Xr", ],
  "4Xq" = polysNAFO[polysNAFO$Area == "4Xq", ],
  "4Xs" = polysNAFO[polysNAFO$Area == "4Xs", ]
)


### Calculate Fishing Ground

grounds <- data.frame(
  set = relINFO$set,
  FishingGround = NA_character_
)

for(i in seq_len(nrow(relINFO))) {
  
  x <- relINFO$X[i]
  y <- relINFO$Y[i]
  
  for(g in names(grounds.list)) {
    
    poly <- grounds.list[[g]]
    
    inside <- point.in.polygon(
      point.x = x,
      point.y = y,
      pol.x = poly$X,
      pol.y = poly$Y,
      mode.checked = FALSE
    )
    
    if(any(inside > 0)) {
      grounds$FishingGround[i] <- g
      break
    }
  }
}


### Calculate NAFO Subunit

nafo.assign <- data.frame(
  set = relINFO$set,
  NAFOSub = NA_character_
)

for(i in seq_len(nrow(relINFO))) {
  
  x <- relINFO$X[i]
  y <- relINFO$Y[i]
  
  for(n in names(nafo.list)) {
    
    poly <- nafo.list[[n]]
    
    inside <- point.in.polygon(
      point.x = x,
      point.y = y,
      pol.x = poly$X,
      pol.y = poly$Y,
      mode.checked = FALSE
    )
    
    if(any(inside > 0)) {
      nafo.assign$NAFOSub[i] <- n
      break
    }
  }
}

### Merge NAFO Grounds

diesel <- merge(
  grounds,
  nafo.assign,
  by = "set",
  all = TRUE
)

relINFO <- merge(
  relINFO,
  diesel,
  by = "set",
  all.x = TRUE
)


### QC

table(relINFO$FishingGround, useNA = "ifany")
table(relINFO$NAFOSub, useNA = "ifany")


save(relINFO, file = "relINFO2026.RData")

write.csv(
  relINFO,
  file = file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "relINFO2026.csv"))
