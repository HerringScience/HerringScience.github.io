### Remove data

rm(list=ls())


#### This is tough because we don't always have the return coordinates, just the return grounds.

# QC Coordinates: The GPS positions given by DFO with the commercial catch to make sure they make sense and every return can be linked to a commercial catch.
    # From here we can also see what catches have samples.

repo <- file.path(
  "C:",
  "Users",
  "herri",
  "Desktop",
  "HerringScience.github.io"
)
"C:\Users\herri\Desktop\HerringScience.github.io\Source Data\Tagging\Tag Returns\Commercial Catch Steps\2. Quality Control\returnsAndCCatch.R"
returnsAndCCatch <- read.csv(
  file.path(
    repo,
    "Source Data",
    "Tagging",
    "Tag Returns",
    "returnData2026.csv"))

head(returnsAndCCatch)



# ANother approach to QC'ing the commercial catches with the DFO given positions:
      GPSpos = paste(returnsAndCCatch$Tag_Num, returnsAndCCatch$Y, returnsAndCCatch$X)
      CCpos = paste(returnsAndCCatch$Tag_Num, returnsAndCCatch$Lat, returnsAndCCatch$Lon)

          returnsAndCCatch$GPSpos = GPSpos
          returnsAndCCatch$CCpos = CCpos

              head(returnsAndCCatch)

                    tip = unique(GPSpos)
                    head(tip)
                          tagnumbers = unique(returnsAndCCatch$Tag_Num)
                                u = length(tagnumbers)
                                
                                
        # tag numbers needs to be the same length as y

                  showme = returnsAndCCatch[which((returnsAndCCatch$CCpos %in% tip)), ]
                        dim(showme)
                          tag = showme$Tag_Num
              
                                y = unique(showme$Tag_Num)
                                  too =   length(y)
            
                                    # If there are no errors, this will be TRUE, if there is still QC'ing to do we will get a false 
                                    identical(u, too)
                            
                                        # This is how we see which tag number has a discrepancy between the GPS position given by DFO and               
                                          results1 = setdiff(tagnumbers, y) 
                                                    results1

                                                    

                                                    
                                                                                                        
head(returnsAndCCatch)
# need to recreate this dataframe which eliminates all the catches that don't correspond to a tag reutrn position as these are no longer needed:







# there are 253 tags for purse seine catches

returnGPS = read.csv("returnGPSMaster.csv", header=TRUE, sep=",", row.names = NULL, stringsAsFactors=FALSE)


# check how many purse seine tag returns there are:  
returnGPS
dim(returnGPS)
length(unique(returnGPS$Tag_Num)) 


head(returnGPS)
seine=returnGPS[which(returnGPS$RETURN_GEAR_TYPE == "purse seine"), ]

length(unique(seine$Tag_Num)) 
dim(seine)

returnGPS[duplicated(returnGPS$Tag_Num),]



# there are 253 tags for purse seine catches
# need t
                                                    
################################################################################################################                                        
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    
                                                    # Previous method, didn't really work as I got a FALSE even for tags that matched as there were multiple commericial catches and the loop only evaluated the first position
                                                    
                                                    
                                                    # Need to see if returnsAndCCatch$Y = returnsAndCCatch$Lat, and returnAndCCatch$X = returnsAndCCatch$Y
                                                    # create a for loop that goes through each row:
                                                    ids = returnsAndCCatch$Tag_Num
                                                    CA = returnsAndCCatch$catchAREA
                                                    Name = returnsAndCCatch$Name
                                                    Date = returnsAndCCatch$LAND_DATE
                                                    
                                                    r = data.frame( Tag_Num=ids, catch_area = CA,fishingG = Name, X=NA, Y=NA) 
                                                    
                                                    test = which(returnsAndCCatch$Tag_Num==r[i, "Tag_Num"])
                                                    test1 = returnsAndCCatch[test, ]
                                                    
                                                    head(returnsAndCCatch)


                                                            for (i in 1:nrow(r)){
                                                              test = which(returnsAndCCatch$Tag_Num==r[i, "Tag_Num"])
                                                              test1 = returnsAndCCatch[test, ]
                                                              
                                                              r$Y[i] = (test1$Y == test1$Lat)
                                                              r$X[i] = (test1$X == test1$Lon)
                                                              
                                                              
                                                              #r$Y[i] = identical(test1$Y, test1$Lat)
                                                              #r$X[i] = identical(test1$X, test1$Lon)
                                                              
                                                            }
                                                            
                                                            head(r)
                                                            dim(r)
                                                            
                                                            
                                                            write.table(r, file= "r.csv", sep = ",", quote=FALSE, row.names=FALSE, col.names=TRUE) 
                                                            
                                                            
                                                            
                                                            check=r[which(r$X == "FALSE"), ]
                                                            checky =r[which(r$Y == "FALSE"), ]
                                                            
                                                            x = check$Tag_Num
                                                            y = checky$Tag_Num
                                                            
                                                            z = c(x,y)
                                                            t = unique(z)

            # try another approach... acceptable names: this also wasn't super helpful
                                          
                                          head(returnsAndCCatch)
                                          returnsAndCCatch$DFO_pos = paste(returnsAndCCatch$Y, returnsAndCCatch$X)
                                          returnsAndCCatch$CC_pos = paste(returnsAndCCatch$Lat, returnsAndCCatch$Lon)
                                          
                                          test=returnsAndCCatch[which(returnsAndCCatch$Tag_Num == 417007), ]
                                          AcceptableNames = test$CC_pos
                                          Area = test$DFO_pos      
                                          names(AcceptableNames) = AcceptableNames 
                                          AcceptableNames[Area]
                                          l = Area[which(is.na(AcceptableNames[Area]))]
                                          
                                          
                                          FishingGround = test$DFO_pos  
                                          AcceptableNames =  test$CC_pos
                                          names(AcceptableNames) = AcceptableNames 
                                          AcceptableNames[FishingGround]
                              \            
                                          
                                          
                                          # Adapt this loop for my needs:
                                          
                                          head(returnsAndCCatch)
                                          ids = returnsAndCCatch$Tag_Num
                                              length(ids)
                                          ids = unique(ids)
                                          length(ids)
                                          
                                          r = data.frame( Tag_Num=ids, Match = NA) 
                                          
                                          for (i in 1:nrow(r)){
                                            test = which(returnsAndCCatch$Tag_Num==r[i, "Tag_Num"])
                                            test1 = returnsAndCCatch[test, ]
                                            
                                            FishingGround[i] = test1$DFO_pos
                                            AcceptableNames[i] = test1$CC_pos
                                            names(AcceptableNames)[i] = AcceptableNames [i]
                                            r$Match[i]= (AcceptableNames[FishingGround])[i]
                              
                                          }
                                          
                                          r
                                          write.table(r, file= "r.csv", sep = ",", quote=FALSE, row.names=FALSE, col.names=TRUE) 
                                          
                                          
                              
                                          
                                          
                                          # Select those tag numbers where there are inconsistencies
                              differences = returnsAndCCatch[which((returnsAndCCatch$Tag_Num %in% t)), ]
                              dim(differences)

                                  # Write this table:
                                  
                                  write.table(differences, file= "differences.csv", sep = ",", quote=FALSE, row.names=FALSE, col.names=TRUE) 
                                  
                                  




# Map positions



        # look at GPS coordinates given by DFO:
        can<-getData('GADM', country="CAN", level=1) # provinces
        NBNS <- can[can@data$NAME_1%in%c("New Brunswick","Nova Scotia","Prince Edward Island","Newfoundland and Labrador","Qu?bec"),]
        
        # Proper coordinates for Tagging 
        CP <- as(extent(-69, -62, 42, 46), "SpatialPolygons")
        
        proj4string(CP) <- CRS(proj4string(NBNS))
        out <- gIntersection(NBNS, CP, byid=TRUE)
        
        polysT = read.csv("catchBoxxes.csv")
        
        
        	
        	
        
        
        X = -66.08333333
        Y = 43.42083333
        test = data.frame(X, Y)
        ggplot(test, aes(x=X, y=Y)) + geom_polygon(data=polysT,aes(x=X, y=Y, group=Box, fill = Box), colour = "black") + geom_polygon(data=out,aes(x=long, y=lat, group=group),fill='burlywood4',col='black')  + geom_point(pch=21, size = 2, fill = "White")+ labs(x=NULL, y=NULL) + coord_map() + theme(panel.background = element_rect(fill = "grey68"))

