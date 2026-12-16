################################################################################
# Herring Survey in OPANO division 4R and 4Sw onboard the Novus (Leeway Marine)
# An EK80 operating at 38, 120 and 200 kHz was used.
################################################################################

# S3_Add_true_bottom_line

# This script does the following:
# - Export the acoustic bottom line 
# - Calculate Hdz from Ona and Mitson (1996)
# - Import the true bottom line (as an editable line)
# - Delete the exported acoustic bottom line

# *** Backstep is assumed to be 0.3 m ***
# *** It's important that the acoustic bottom editable line be finalized before
# running this script, since the true bottom line is calculated from it and will
# not be updated if changes are made to the acoustic bottom editable line.
# We cannot turn it into a virtual line, since it is not a constant offset.

# Required software:
# R
# Echoview 13

# Shani Rousseau
# Fisheries and Oceans Canada
# March 2023
################################################################################

rm(list=ls()) # Clear workspace
###############################################
### -------------- EDIT ------------------- ###
###############################################

# ENTER SOURCE PATH FOR EV FILES
source.path <- "C:/Users/RousseauS/Documents/project2023_herring_summer_survey/2024/EV"

dest.path <- "C:/Users/RousseauS/Documents/project2023_herring_summer_survey/2024/Inputs"

################################################
### ------------- DO NOT EDIT -------------- ### 
################################################

library(RDCOMClient)
library(stringr)
library(data.table)
library(readr)

# Calculate dead zone following Ona and Mitson (1996)
deadzone <- function(d,beamAngle,c,tho){
  
  DZ <- (2404 * ( d * (tan(beamAngle * pi/180))^4 / beamAngle^2)) + (c*tho/4)
  
  return(DZ)
  
}

acoustic.linename <- file.path(dest.path,"acoustic_bottom.evl")
true.linename <- file.path(dest.path,"true_bottom.evl")

# Move into working directory
setwd(source.path)

ev.list <- list.files(source.path,pattern="ed01_add_lines_regions.EV")

for(i in 1:length(ev.list)){
  
  ev.filename <- ev.list[i]
  ev.path <- file.path(source.path,ev.filename)
  
  # Establish communication with Echoview
  EVApp <- COMCreate("EchoviewCom.EvApplication")
  
  # Open EV file
  EVfile <- EVApp$OpenFile(ev.path)
  
  # Define Acoustic bottom editable line object
  lineObj <- EVfile[["Lines"]]$FindByName("Acoustic bottom editable")
  # Export acoustic bottom editable line
  lineObj$Export(acoustic.linename)
  
  # Load .evl file into R
  acoustic.line <- read.table(acoustic.linename,header=FALSE,skip=2,col.names=c("Date","Time","Depth","Flag"))
  
  # Calculate H_dz (Ona and Mitson, 1996)
  # Create variable object
  varObj <- EVfile[["Variables"]]$FindByName("Fileset 1: Sv pings T1")
  d <- acoustic.line$Depth
  # Extract variables from calibration
  beamAngle <- varObj[["Properties"]][["Calibration"]]$Get("MajorAxis3dbBeamAngle",10)
  beamAngle <- as.numeric(beamAngle)/2
  c <- varObj[["Properties"]][["Calibration"]]$Get("SoundSpeed",10)
  c <- as.numeric(c)
  tho <- varObj[["Properties"]][["Calibration"]]$Get("TransmittedPulseLength",10)
  tho <- as.numeric(tho) * 10^(-3)

  DZ <- deadzone(d,beamAngle,c,tho)
  d <- d + DZ + 0.3
  true.line <- acoustic.line
  true.line$Depth <- d
  
  hd <- read_lines(acoustic.linename,n_max=2)
  write_lines(hd,true.linename,sep="\n",append=FALSE)
  write.table(true.line,file=true.linename,append=TRUE,col.names=FALSE,row.names=FALSE)
  
  # Import true bottom line
  EVfile$Import(true.linename)
  
  nlineObj <- EVfile[["Lines"]]$FindByName("true_bottom")
  # Rename line
  nlineObj[["Name"]] <- "True bottom" 
  
  file.remove(acoustic.linename)
  file.remove(true.linename)
  
  # Define output filename
  nEVfilename <- gsub("ed01_add_lines_regions","ed02_add_true_bottom",ev.path)
  # Save new .EV file
  EVfile$SaveAs(nEVfilename)
  
  # Close EV file
  EVApp$CloseFile(EVfile)
  
  # Close Echoview
  EVApp$Quit()
  
}
