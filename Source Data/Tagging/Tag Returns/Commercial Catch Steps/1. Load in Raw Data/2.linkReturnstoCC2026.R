### Remove data

rm(list=ls())


## Links Return Data to Commercial Catch to be able to determine return location and catch amount

library(classInt) 
library(rgeos)
library(mapproj) 
library(ggmap)
library(ggthemes)
library(maps)
library(stringr)
library(reshape2)
library(pander)
library(measurements)
library(sp)
library(ggrepel)
library(gtools)
library(dplyr)
library(sf)
library(data.table)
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
library(PBSmodelling)
library(RColorBrewer)

repo <- file.path(
  "C:",
  "Users",
  "herri",
  "Desktop",
  "HerringScience.github.io"
)

# Load commercial catch data:
# Load commercial data - this data frame is created from an output of the herring database ### This is from Brittni, changing this to catch.csv as this appears to be the most up-to-date.
    # catches = read.csv(file.path(repo,
    #                              "Source Data",
    #                              "Tagging",
    #                              "Tag Returns",
    #                              "commercialcatches.csv"))
    

    catches = read.csv(file.path(repo,
                                 "Source Data",
                                 "Tagging",
                                 "Tag Returns",
                                 "catches.csv"
                                 ))
    
    passive = read.csv(file.path(repo,
                                 "Source Data",
                                 "Tagging",
                                 "Tag Returns",
                                 "weirShutCatches.csv"))

# Load Grounds legend -  dataframe converts numbers to text so we can actually understand the ground
    grounds = read.csv(file.path(repo,
                                 "Source Data",
                                 "Tagging",
                                 "Tag Returns",
                                 "commercialcatchGrounds.csv"))
                       
    portCodes = read.csv(file.path(repo,
                                    "Source Data",
                                    "Tagging",
                                    "Tag Returns",
                                    "portCodes.csv"))


# Format commercial catch data

# catches
    catches$LAND_DATE = as.Date(catches$LAND_DATE, "%Y-%m-%d", origin = "1960-10-01")
    passive$DATE = as.Date(passive$DATE, "%Y-%m-%d", origin = "1960-10-01")


# Combine grounds with catches
    ccatches = merge(catches, grounds, by.x = "Ground", by.y = "Name")
    passiveG = merge(passive, portCodes)


# Load Tag Return Data  
    rawReturn = read.csv(file.path(repo,
                                   "Source Data",
                                   "Tagging",
                                   "Tag Returns",
                                   "rawReturn.csv")) ## This is Brittni's .csv. 
    
# Full Tag Return Data
    fullTagReturn <- read.csv(file.path(repo,
                                        "Source Data",
                                        "Tagging",
                                        "Tag Returns",
                                        "Full Returns.csv")) ## This is Tracey's .csv
    
    dim(rawReturn)
    dim(fullTagReturn)

head(rawReturn)
unique(rawReturn$catchAREA)

# there are 344 tag returns in raw returns
#There are 1842 tag returns in full returns

# Remove those tag returns that are mid water trawl or weir_shutoff as these catches have not been identified. 

              x=rawReturn[which(rawReturn$GearType != "Mid Water Trawl"), ]
              y=x[which(x$GearType != "Weir_ShutOff"), ]
              
              dim(y)
              
              
# We have 329 tag returns that should be able to be linked to a catch.
              
## Doing the same as above but for Full Returns, as this should be more up to date. Leaving raw Returns in the script so that it will be easy to revert back.
              
              # Remove those tag returns that are mid water trawl or weir_shutoff as these catches have not been identified. 
              
              x=fullTagReturn[which(fullTagReturn$GearType != "Mid Water Trawl"), ]
              y <- x %>%
                filter(
                  !GearType %in% c(
                    "Weir_ShutOff",
                    "Weir",
                    "Weir/Star",
                    "Weir/Shut-Off",
                    "Weir/Black Water",
                    "ShutOff",
                    "Shut-Off"
                  )
                )
              
              dim(y)

              
# There should be 1802 tags returns that should be able to be linked to a catch.
              
 
# Need to categorize all tag returns according the locations listed in the commercial catch.
# match tag returns to catches using return vessel and date

# Purse Seine First:              

# Only select purse seine catches to match to ccatches
              
              #As per Jenna instructions, assume that the tags were caught in the set that had the largest tonnage.
              
              ccatches<- ccatches %>%
                group_by(id) %>%
                slice_max(Catch.t, n = 1, with_ties = FALSE) %>%
                ungroup()
              
psReturns <- y
      
psReturns <- psReturns %>%
        filter(id %in% ccatches$id)
      
      nrow(psReturns)
      
      length(intersect(psReturns$id, ccatches$id))
      
      psReturns <- psReturns %>%
        select(-Catch.t) %>%
        left_join(
          ccatches %>%
            select(id, Catch.t),
          by = "id"
        )
      
# Remove purse seine returns that don't have landed date. Currently waiting for up to 2026 catch data.
          #894 tags have been linked to catch tonnage. This should increase a lot when commercial catch data is updated to 2026



listofIDS = unique(psReturns$id)            
  # 341 unique events where tags were captured by purse seine, some events resulted in more than one return
                              
    potentialCatchLocations = ccatches[which((ccatches$id %in% listofIDS)), ]
    dim(potentialCatchLocations)

 #IDs are the date landed and the vessel that caught it. Expect there to be duplicate IDs.

l = duplicated(psReturns$TAG_NUMBER)
                    length(l)
                    ## This should check for duplicated Tag Numbers in the returns. This should come back as 0 if there are no duplicates.
                    
 duplicateid = duplicated(psReturns$id)
  length(duplicateid)                                          
                  ## This should check for duplicated ids in the returns. We ARE expecting duplicate ids, as this indicates that more than one tag was caught in the same set.


# Mobile      
                      ## Already removed duplicate IDs and kept the set with the larger amount. That negates the need for some of the original code that was below, which has now been removed.
                  
  mobile = psReturns        
            mobile = as.data.table(mobile)
            mobileF = mobile
            dim(mobileF)
                                              
   # Check there are no duplicates
                                              
    dim(mobileF)
    duplicated(mobileF$TAG_NUMBER)
                                              
    head(mobileF)                            
    str(mobileF)
                                   
    ### Formatting may be needed
       
    
    
  #### Purse Seiner commercial catch finished.  

    
### Do the same but for passive catches. Weirs, shutoffs and others.

### Same steps for Weir catches and shutoffs.
    ## Using Full Returns.
    
weirs=fullTagReturn[which(fullTagReturn$GearType == "Weir"), ]
dim(weirs)

# There are 14 weir tag returns. Check for duplicates:

    duplicated(weirs$TAG_NUMBER)
#0 duplicates.

weirs$returnNo = 1:14
m = unique(weirs$id)
duplicated(weirs$id)

head(passive)
    passive$id = paste(passive$DATE, passive$Vessel)
        
        # there is 14 tags but only 13 events for weir returns
        # There were 2 tag returns from 2019-09-09 Senator Neil 
              listofIDS = unique(weirs$id)     
              length(listofIDS)
                # 13 IDS          
        
               
              
              
        passiveW=passive[which(passive$GearType == "W"), ]
              head(passiveW)
                dim(passiveW)  
                      passive$id        
                
                  weirCatch = passiveW[which((passiveW$id %in% listofIDS)), ]
                  duplicated(weirCatch$id)
                      # We have two ids where there are duplicated catches
            
                 
                  # This step removes duplicates and selects the larger catch. 
                  weirCatch = as.data.table(weirCatch)
                  weirCatch = weirCatch[weirCatch[, .I[which.max(CATCH_T)], by=id]$V1]
                  
                     head(weirCatch)
                  
                  dim(weirs)
                  dim(weirCatch)
                  
                  
                  weirY = merge(weirs, weirCatch, by = "id")
                  
                  dim(weirY)
                  head(weirY)
                  # weirY is ready
                  
# QC - Capelco August 30, 2019 is not in the commercial catch DB. Why not?


### Next gear type - ShutOff
          
          shut=fullTagReturn[which(fullTagReturn$GearType == "ShutOff"), ]
          dim(shut)
          
          dim(shut)
          shut$returnNo = 1:2
          
          # 2 tag returns from 1 events
            # Two returns from 2018-08-23 Michael Eilenn    
                
                  listofIDS = unique(shut$id)     
                  
                        passiveS=passive[which(passive$GearType == "S"), ]
                              head(passiveS)
                              
                                  shutCatch = passiveS[which((passiveS$id %in% listofIDS)), ]
                                      dim(shutCatch)
                                          head(shutCatch)
                              
                                          
                                          setdiff(listofIDS, shutCatch$id)
                                          
                                          
                              shutOff = merge(shut, shutCatch, by = "id")
                              
                              #shutOff is ready
                              

# Can combine passive gears:                          
      passiveReturns = rbind(weirY, shutOff)
      head(passiveReturns)

          # prep formatting
      passiveReturns <- passiveReturns %>%
        select(-returnedLat, -returnedLon, -Catch.t) %>%
        dplyr::rename(
          returnedLat = Lat.y,
          returnedLon = Lon.y,
          GearType = GearType.x,
          Catch.t = CATCH_T
        )
      

                head(passiveReturns)

                passiveReturns$DATE = as.Date(passiveReturns$DATE, "%Y-%m-%d", origin = "1960-10-01")
                str(passiveReturns$DATE)

                head(mobileF)
                str(mobileF)

                mobileF$DATE = as.Date(mobileF$DATE, "%Y-%m-%d", origin = "1960-10-01")

                
                
                
                
                
# Now combine passive and mobile gears:                

      colnames(passiveReturns)          
      colnames(mobileF)          
                
      returnData <- bind_rows(
        passiveReturns,
        mobileF
      )
      
      dim(returnData)
      
write.table(returnData, file= "returnData2026.csv", sep = ",", quote=FALSE, row.names=FALSE, col.names=TRUE) 

# save this df 
returnData <- returnData %>%
  select(
    id,
    Tag_Num,
    Date,
    Julian,
    Ground,
    Lat = Lat.x,
    Lon = Lon.x,
    returnedDate,
    returnedJulian,
    returnedArea,
    GearType,
    daysAtLarge,
    ReturnedBoat,
    weirNo = WEIRNO,
    portCode,
    returnedLat,
    returnedLon,
    Catch.t)


file="returnData2026.RData"
save(returnData, file=file.path(repo, 
                                     "Source Data",
                                     "Tagging",
                                     "Tag Returns",
                                     "returnData2026.RData"), compress=T)

file="mobileF.RData.RData"
save(mobileF, file=file.path(repo, 
                             "Source Data",
                             "Tagging",
                             "Tag Returns", 
                             "mobileF.RData"), compress=T)

### Save file with linked commercial catch data.

write.csv(
  returnData,
  file = file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "returnData2026.csv"))
