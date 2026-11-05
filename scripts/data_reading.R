#Raw acoustic data reading
#created: 10/9/2025
#last update: 12/3/2025
rm( list = ls()) #clear env
library(tidyverse)
library(readxl)
library(lubridate)

#We want to be able to run a loop through all the annual folders
#and pull all the detection and env data

#note we had to standardize the file naming for all years

raw_data <- list()
years<-2016:2025

#load detections
for(year in years) {
  print(paste("loading detections year", year))
  file_path <- file.path("data/raw_data", year, "Detections", 
                         paste0("VUE_Export_RAW.", year, ".csv"))
  
  if(file.exists(file_path)) {
    d<-read.csv(file_path)
    #save to list and drop extra field "RM_Reciever" if present
    #we can pull it out later from station names
    raw_data[[paste0("detections_",as.character(year))]] <- d%>%
      select(-any_of("RM_Receiver"))
  } else {
    warning(paste("File not found for year", year))
  }
}

#load flow
for(year in years){
  print(paste("loading flow year", year))
  file_path<-file.path("DATA SUBMITTED_20260109",year,"Environmental Data",
                       paste0("Flow.",year,".csv"))
  if(file.exists(file_path)) {
    d<-read.csv(file_path)
    if("Site"%in%names(d)){
      d<-d%>%
        rename(Site_flow=Site,
               RM_flow=RM)
    }
    #parse number because flow is saved as a character
    d<-d%>%mutate(Flow.CFS=as.numeric(gsub(",", "", d$Flow.CFS)))
    raw_data[[paste0("flow_",as.character(year))]] <- d
  } else {
    warning(paste("File not found for year", year))
  }
}

#load temp
for(year in years){
  print(paste("loading temp year", year))
  file_path<-file.path("DATA SUBMITTED_20260109",year,"Environmental Data",
                       paste0("Temp.",year,".csv"))
  if(file.exists(file_path)) {
    d<-read.csv(file_path)
    #some dates are in GMT so fix here
    if("Date.Time_GMT.07.00" %in% names(d)){
      d<-d%>%
        mutate(Date.Time_GMT.07.00=mdy_hm(Date.Time_GMT.07.00,tz="America/Denver"),
               Date.Time.PST=with_tz(Date.Time_GMT.07.00,
                                     tzone="America/Los_Angeles"))
    }else if("Date.Time.GMT.07.00" %in% names(d)){
      d<-d%>%
        mutate(Date.Time.GMT.07.00=mdy_hm(Date.Time.GMT.07.00,tz="America/Denver"),
               Date.Time.PST=with_tz(Date.Time.GMT.07.00,
                                     tzone="America/Los_Angeles"))
    } else if("Date.Time_GMT.08.00" %in% names(d)){
      d<-d%>%
        mutate(Date.Time.PST=mdy_hm(Date.Time_GMT.08.00,tz="America/Los_Angeles"))
    } else{
      d<-d%>%
        mutate(Date.Time.PST=as.POSIXct(mdy_hm(Date.Time.PST)))
    }
    raw_data[[paste0("temp_",as.character(year))]] <- d%>%
      select(Date.Time.PST,Temp.C,RM_temp,Site_temp)
  } else {
    warning(paste("File not found for year", year))
  }
}

write_rds(raw_data,"data/raw_data.rds")
