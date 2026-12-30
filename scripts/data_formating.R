#Raw acoustic data formatting
#created: 10/9/2025
#last update: 12/3/2025
rm( list = ls()) #clear env
library(tidyverse)
library(readxl)
library(lubridate)

raw_data<-readRDS("data/raw_data.rds")

#join raw_data into individual tables for all years

detections <- bind_rows(raw_data[grepl("detections", names(raw_data))])
temp<-bind_rows(raw_data[grepl("temp", names(raw_data))])
flow<-bind_rows(raw_data[grepl("flow",names(raw_data))])


#format date and time-------------------
detections<-detections%>%
  rename(date_time=Date.and.Time..UTC.)%>%
  mutate(date_time = parse_date_time(date_time,
                                     orders=c("ymd HM", 
                                              "ymd HMS",
                                              "mdy HM", 
                                              "mdy HMS")),
         date=format(date_time,"%m/%d/%Y"),
         time = format(date_time, "%H:%M"))

flow<-flow%>%
  rename(date_time=Date.Time.PST)%>%
  mutate(date_time = parse_date_time(date_time, orders = c("ymd HM", "mdy HM")),
         date = format(date_time, "%m/%d/%Y"),
         time = format(date_time, "%H:%M"))  # just hours and minutes)

temp<-temp%>%
  rename(date_time=Date.Time.PST)%>%
  mutate(date_time= as.POSIXct(date_time),
         date=format(date_time,"%m/%d/%Y"),
         time = format(date_time, "%H:%M"))  # just hours and minutes)


##------------------------------------------------------------------------------------------------------------------
#format detection data frame ------------------
##------------------------------------------------------------------------------------------------------------------

## seperate the receiver ID into model (VR2W) and Serial Number
detections<-detections%>%
  separate(Receiver, 
           into = c("Prefix", "Receiver.Serial"), 
           sep = "-", remove = FALSE)

## separate the transmitter into code space and ID
## this "-(?=[^-]+$)" skips the first hyphen and separates the transmitter at the second hyphen 
detections<-detections%>%
  separate(Transmitter,
           into = c("Code_space", "TagID"),
           sep = "-(?=[^-]+$)", remove = FALSE)

detections<-detections%>%
  mutate(Receiver.Serial=as.numeric(Receiver.Serial))

detections <- detections %>%
  mutate(year = format(date_time, "%Y"))

detections<-detections%>%
  mutate(year=as.numeric(year))

## edit the detection df to only include specific columns 
detections<-unique(select(detections,date_time,date,time,
                    year,Transmitter,TagID,Receiver.Serial,Sensor.Value, 
                    Station.Name,Latitude,Longitude))

#read in station meta data to join to detection df to help 
#detection df -> Receiver.serial varaible has different Station.names per study year
#use .csv file to help with date and time format during read *** NEED TO ADD TO RAW DATA FOLDER ***
station_meta<-read_csv("data/raw_data/Receiver.Deployment.csv")

sites_rm<-station_meta%>%
  select(Site_Name, INS_SERIAL_NO,River_Mile,Study_Year)%>%
  rename(Receiver.Serial=INS_SERIAL_NO,
         year=Study_Year)

## might consider adding deploye date and time and recovered date and time to the station meta data df
##,`DEPLOY_DATE_TIME   (yyyy-mm-ddThh:mm:ss)`, `RECOVER_DATE_TIME (yyyy-mm-ddThh:mm:ss)`)%>%
  ##rename(Receiver.Serial=INS_SERIAL_NO,
         #year=Study_Year,
         #DEP_Date.Time.PST = `DEPLOY_DATE_TIME   (yyyy-mm-ddThh:mm:ss)`,
         #REC_Date.Time.PST = `RECOVER_DATE_TIME (yyyy-mm-ddThh:mm:ss)`)

## Format date and time of deployment
#sites_rm <- sites_rm %>%
  #mutate(DEP_Date.Time.PST = as.POSIXct(DEP_Date.Time.PST),
         #date = format (DEP_Date.Time.PST, "%m/%d/%Y"),
         #time = format (DEP_Date.Time.PST, "%H:%M"))

## Format date and time of recovery 
#sites_rm <- sites_rm %>%
  #mutate(REC_Date.Time.PST = as.POSIXct(DEP_Date.Time.PST),
         #date = format (DEP_Date.Time.PST, "%m/%d/%Y"),
         #time = format (DEP_Date.Time.PST, "%H:%M"))

sites_rm<-unique(sites_rm)

# need to fix River_mile associated with each site_name some site_names have multiple river-mile associated with them
table(sites_rm$River_Mile, sites_rm$Site_Name) 

## plot to check RM and Sites ##
ggplot(sites_rm,aes(x = Site_Name, y = River_Mile, color = River_Mile))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold")) 
 
## Correct each site name in station meta data df
sites_rm<-sites_rm %>% 
  mutate(Site_corrected = case_when(
    Site_Name == "Ball Ranch" ~ "Ball Ranch",
    Site_Name == "Ball Ranch Bridge" ~ "Ball Ranch",
    Site_Name == "Brown" ~ "Brown",
    Site_Name == "Friant Channel" ~ "Friant Channel",
    Site_Name == "Friant Channel DS" ~ "Friant Channel DS",
    Site_Name == "Friant Dam" ~ "Friant Dam",
    Site_Name == "Hwy 41" ~ "Hwy 41 US",
    Site_Name == "Hwy 41 DS" ~ "Hwy 41 DS",
    Site_Name == "Hwy 41 US" ~ "Hwy 41 US",
    Site_Name == "Hwy 99" ~ "Hwy 99 US",
    Site_Name == "Hwy 99 DS" ~ "Hwy 99 DS",
    Site_Name == "Hwy 99 US" ~ "Hwy 99 US",
    Site_Name == "Interim Facility" ~ "Interim Facility",
    Site_Name == "Ledger Island" ~ "Ledger Island",
    Site_Name == "Lost Lake" ~ "Lost Lake",
    Site_Name == "Lost Lake DS" ~ "Lost Lake DS",
    Site_Name == "Lower Willow" ~ "Willow DS",
    Site_Name == "Milburn" ~ "Milburn",
    Site_Name == "Mosios" ~ "Mosios",
    Site_Name == "Owl Hollow" ~ "Owl Hollow",
    Site_Name == "Scout Island" ~ "Scout Island",
    Site_Name == "Skaggs Bridge DS" ~ "Skaggs DS",
    Site_Name == "Skaggs Bridge US" ~ "Skaggs US",
    Site_Name == "Stilling Basin" ~ "Stilling Basin",
    Site_Name == "Sycamore Island" ~ "Sycamore Island",
    Site_Name == "Upper Willow" ~ "Willow US",
    Site_Name == "Vulcan" ~ "Vulcan"
  ))

# order sites upstream to downstream#
sites_rm$Site_corrected <- factor(sites_rm$Site_corrected, levels = c ("Friant Dam","Stilling Basin", "Friant Channel", "Friant Channel DS", 
                                                                       "Interim Facility", "Lost Lake","Lost Lake DS", "Ledger Island", "Ball Ranch", 
                                                                       "Willow US", "Willow DS", "Vulcan","Owl Hollow", "Brown", "Hwy 41 US","Hwy 41 DS", 
                                                                       "Sycamore Island","Scout Island", "Milburn", "Mosios", "Hwy 99 US", "Hwy 99 DS",
                                                                       "Skaggs US", "Skaggs DS"))

## quick check of the Site corrected column
ggplot(sites_rm,aes(x = Site_corrected, y = River_Mile, color = River_Mile))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

## Correct river mile for each site
sites_rm<-sites_rm %>% 
  mutate(RM_corrected = case_when(
    Site_corrected == "Friant Dam" ~ "267.5",
    Site_corrected == "Stilling Basin" ~ "267.5",
    Site_corrected == "Friant Channel" ~ "267.2",
    Site_corrected == "Friant Channel DS" ~ "267.1",
    Site_corrected == "Interim Facility" ~ "266.4",
    Site_corrected == "Lost Lake" ~ "265.5",
    Site_corrected == "Lost Lake DS" ~ "264.8",
    Site_corrected == "Ledger Island" ~ "263.5",
    Site_corrected == "Ball Ranch" ~ "262.3",
    Site_corrected == "Willow US" ~ "261.6",
    Site_corrected == "Willow DS" ~ "260.9",
    Site_corrected == "Vulcan" ~ "259.6",
    Site_corrected == "Owl Hollow" ~ "258.7",
    Site_corrected == "Brown" ~ "257.5",
    Site_corrected == "Hwy 41 US" ~ "255.9",
    Site_corrected == "Hwy 41 DS" ~ "255.7",
    Site_corrected == "Sycamore Island" ~ "254.1",
    Site_corrected == "Scout Island" ~ "250.8",
    Site_corrected == "Milburn" ~ "247.3",
    Site_corrected == "Mosios" ~ "246.1",
    Site_corrected == "Hwy 99 US" ~ "243.7",
    Site_corrected == "Hwy 99 DS" ~ "243.5",
    Site_corrected == "Skaggs US" ~ "232.8",
    Site_corrected == "Skaggs DS" ~ "232.6"
  )) 

## double check the Site corrected column and river mile
ggplot(sites_rm,aes(x = Site_corrected, y = RM_corrected, color = River_Mile))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

## save station meta data
write_rds(sites_rm,"data/receivers_meta.rds")

##join detection data and station meta data
detections<-detections%>%
  left_join(sites_rm)

## I'm not sure we need the script from lines 197 to 299 since we fix these issues in the sites_rm df before joining ##

#receiver serial num is not reliable due to the same receiver being used at multiple locations
ggplot(detections, aes(x = Receiver.Serial)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

#station names varry and need to be corrected 
ggplot(detections, aes(x = Station.Name)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

# add new variable/column (Site_receiver) using Site_Name variable/column this corrects some of the different names over the study years
detections<-detections %>% 
  mutate(Site_receiver = case_when(
    Site_Name == "Ball Ranch" ~ "Ball Ranch",
    Site_Name == "Ball Ranch Bridge" ~ "Ball Ranch",
    Site_Name == "Brown" ~ "Brown",
    Site_Name == "Friant Channel" ~ "Friant Channel",
    Site_Name == "Friant Channel DS" ~ "Friant Channel DS",
    Site_Name == "Friant Dam" ~ "Friant Dam",
    Site_Name == "Hwy 41" ~ "Hwy 41 US",
    Site_Name == "Hwy 41 DS" ~ "Hwy 41 DS",
    Site_Name == "Hwy 41 US" ~ "Hwy 41 US",
    Site_Name == "Hwy 99" ~ "Hwy 99 DS",
    Site_Name == "Hwy 99 DS" ~ "Hwy 99 DS",
    Site_Name == "Hwy 99 US" ~ "Hwy 99 US",
    Site_Name == "Interim Facility" ~ "Interim Facility",
    Site_Name == "Ledger Island" ~ "Ledger Island",
    Site_Name == "Lost Lake" ~ "Lost Lake",
    Site_Name == "Lost Lake DS" ~ "Lost Lake DS",
    Site_Name == "Lower Willow" ~ "Willow DS",
    Site_Name == "Milburn" ~ "Milburn",
    Site_Name == "Mosios" ~ "Mosios",
    Site_Name == "Owl Hollow" ~ "Owl Hollow",
    Site_Name == "Scout Island" ~ "Scout Island",
    Site_Name == "Skaggs Bridge DS" ~ "Skaggs DS",
    Site_Name == "Skaggs Bridge US" ~ "Skaggs US",
    Site_Name == "Stilling Basin" ~ "Stilling Basin",
    Site_Name == "Sycamore Island" ~ "Sycamore Island",
    Site_Name == "Upper Willow" ~ "Willow US",
    Site_Name == "Vulcan" ~ "Vulcan"
  ))

# order sites upstream to downstream 
detections$Site_receiver <- factor(detections$Site_receiver, levels = c ("Friant Dam","Stilling Basin", "Friant Channel", "Friant Channel DS", 
                                                                         "Interim Facility", "Lost Lake", "Lost Lake DS","Ledger Island", "Ball Ranch", 
                                                                         "Willow US", "Willow DS","Vulcan","Owl Hollow", "Brown", "Hwy 41 US","Hwy 41 DS",
                                                                         "Sycamore Island","Scout Island", "Milburn", "Mosios", "Hwy 99 US", "Hwy 99 DS",
                                                                         "Skaggs US", "Skaggs DS"))

# plot with corrected site names in the detection df
ggplot(detections, aes(x = Site_receiver)) +
  geom_bar(fill = "lightgreen") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

# order river miles upstream to downstream and set as factor
detctions$River_Mile <- factor(detections$River_Mile, levels = c ("267.5","267.2", "267.09", "266.4", "266.3", "266.16", "266.1","265.5", "265.4", 
                                                                   "265.13", "265.1","264.8","263.5", "262.3", "262.25","261.6", "260.9","260.88", 
                                                                   "260.8", "259.6", "259.5", "258.7", "257.5", "255.9","255.71", "254.1", "250.8", 
                                                                   "247.3", "246.1", "243.65", "243.53", "243.39", "243.37", "243.27", "232.75", "232.57",
                                                                   "232.24", "232.09"))

table(detections$River_Mile, detections$Site_receiver) # need to fix River_mile and Site receiver columns 

#fix river mile using Site_receiver column
detections<-detections %>% 
  mutate(RM_corrected = case_when(
    Site_receiver == "Friant Dam" ~ "267.5",
    Site_receiver == "Stilling Basin" ~ "267.5",
    Site_receiver == "Friant Channel" ~ "267.2",
    Site_receiver == "Friant Channel DS" ~ "267.09",
    Site_receiver == "Interim Facility" ~ "266.4",
    Site_receiver == "Lost Lake" ~ "265.5",
    Site_receiver == "Lost Lake DS" ~ "264.8",
    Site_receiver == "Ledger Island" ~ "263.5",
    Site_receiver == "Ball Ranch" ~ "262.3",
    Site_receiver == "Willow US" ~ "261.6",
    Site_receiver == "Willow DS" ~ "260.9",
    Site_receiver == "Vulcan" ~ "259.6",
    Site_receiver == "Owl Hollow" ~ "258.7",
    Site_receiver == "Brown" ~ "257.5",
    Site_receiver == "Hwy 41 US" ~ "255.9",
    Site_receiver == "Hwy 41 DS" ~ "255.71",
    Site_receiver == "Sycamore Island" ~ "254.1",
    Site_receiver == "Scout Island" ~ "250.8",
    Site_receiver == "Milburn" ~ "247.3",
    Site_receiver == "Mosios" ~ "246.1",
    Site_receiver == "Hwy 99 US" ~ "243.65",
    Site_receiver == "Hwy 99 DS" ~ "243.53",
    Site_receiver == "Skaggs US" ~ "232.75",
    Site_receiver == "Skaggs DS" ~ "232.57"
  )) 

##plots to check corrections
ggplot(detections,aes(x = Site_receiver, y = RM_corrected, color = RM_corrected))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

ggplot(detections,aes(x = Site_receiver, y = Site_corrected, color = RM_corrected))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))  


#save output-------------------
write_rds(detections,"data/detections.rds")


##----------------------------------------------------------------------------------------------------------
#format flow data frame ------------------
##----------------------------------------------------------------------------------------------------------

#flow
unique(select(flow,Site_flow,RM_flow))

#order sites upstream to downstream and make RM_flow a factor
flow$RM_flow <- factor(flow$RM_flow, levels = c ("265.94","255.14", "232.07"))

# edit CDEC abbreviations to full names
flow<-flow %>% 
  mutate(Site_full.name = case_when(
    Site_flow == "SJF" ~ "Lost Lake US",
    Site_flow == "H41" ~ "Hwy 41",
    Site_flow == "SKB" ~ "Skaggs Bridge")) 

# order sites upstream to downstream 
flow$Site_full.name <- factor(flow$Site_full.name, levels = c ("Lost Lake US","Hwy 41", "Skaggs Bridge"))

#check site names
ggplot(flow, aes(x = Site_full.name)) +
  geom_bar(fill = "lightblue") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE, big.mark = ","))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

#check river miles
ggplot(flow, aes(x = RM_flow)) +
  geom_bar(fill = "lightblue") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "River Mile",
       y = "Count") +
  scale_y_continuous(labels = function(x) format(x, scientific = FALSE, big.mark = ","))+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

                    

#not sure if we need this code 
flow<-flow%>%
  mutate(RM_flow=ifelse(is.na(RM_flow)&Site_flow=="SKB",232.07,RM_flow))

write_rds(flow,"data/flow.rds")

##----------------------------------------------------------------------------------------------------------
#format temp data frame ------------------
##----------------------------------------------------------------------------------------------------------

#temp
# inspect temp df for site names and RM
## plot of site names in temp df
ggplot(temp, aes(x = Site_temp)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

## plot of river miles temp-df
ggplot(temp, aes(x = RM_temp)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site river mile frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

unique(temp$RM_temp) # list all RM in the temp df
unique(temp$Site_temp) # list all RM in the temp df
unique(select(temp,Site_temp, RM_temp)) # list Sites and river miles 

#Fix Site names in temp df ----------------------------------------------------------
# adds new variable/column (Site_corrected) using Site_temp variable/column
temp<-temp %>% 
  mutate(Site_corrected = case_when(
    Site_temp == "FWQ" ~ "Friant Dam",
    Site_temp == "SJRLL" ~ "Lost Lake",
    Site_temp == "SJRV2" ~ "Vulcan",
    Site_temp == "Lost Lake" ~ "Lost Lake",
    Site_temp == "Vulcan" ~ "Vulcan",
    Site_temp == "Camp Pashayan" ~ "Hwy 99 DS",
    Site_temp == "SJRCP" ~ "Hwy 99 DS",
    Site_temp == "Milburn" ~ "Milburn",
    Site_temp == "Willow US" ~ "Willow US",
    Site_temp == "Hwy 41 DS"~ "Hwy 41 DS",
    Site_temp == "SJRBRB" ~ "Ball Ranch",
    Site_temp == "SJRGPAB"~ "Sycamore Island",
    Site_temp == "SJRWU" ~ "Willow",
    Site_temp == "Ledger Island" ~ "Ledger Island",
    Site_temp == "Owl Hollow" ~ "Owl Hollow",
    Site_temp == "Mosios"  ~ "Mosios",
    Site_temp == "Hwy 99 US (1)" ~ "Hwy 99 US",
    Site_temp == "Sportsmans Club DS " ~ "Hwy 41 DS",
    Site_temp == "Hwy 99 DS" ~ "Hwy 99 DS",
    Site_temp == "Stilling Basin " ~ "Stilling Basin",
    Site_temp == "SJRFB" ~ "Friant Bridge",
    Site_temp == "SJRRI" ~ "Rank Island",
    Site_temp == "Friant Channel" ~ "Friant Channel",
    Site_temp == "Ball Ranch Bridge" ~ "Ball Ranch",
    Site_temp == "Brown" ~ "Brown",
    Site_temp == "Stilling Basin" ~ "Stilling Basin",
    Site_temp == "Friant Channel DS" ~ "Friant Channel DS",
    Site_temp == "Sportsmans Club US" ~ "Hwy 41 US",
    Site_temp == "Hwy 99 US" ~ "Hwy 99 US",
    Site_temp == "Hwy 41 US" ~ "Hwy 41 US",
    Site_temp == "SJRFP" ~ "Friant Channel",
    Site_temp == "SJRSC" ~ "Hwy 41 US",
    Site_temp == "Friant Dam" ~ "Friant Dam",
    Site_temp == "Upper Willow" ~ "Willow US",
    Site_temp == "Fort Washington" ~ "Hwy 41 US",
    Site_temp == "Sycamore Island" ~ "Sycamore Island",
    Site_temp == "Hwy 99 US (2)" ~ "Hwy 99 DS",
    Site_temp == "Skaggs Bridge US" ~ "Skaggs US",
    Site_temp == "Willow DS" ~ "Willow DS",
    Site_temp == "SJRLI" ~ "Ledger Island",
    Site_temp == "SJRSCI" ~ "Scout Island",
    Site_temp == "Interim Facility" ~ "Interim Facility",
    Site_temp == "Lower Willow" ~ "Willow DS",
    Site_temp == "Scout Island" ~ "Scout Island",
    Site_temp == "SJRMU"  ~ "Milburn",
    Site_temp == "Interim Facility " ~ "Interim Facility",
    Site_temp == "Skaggs Bridge DS" ~ "Skaggs DS",
    Site_temp == "H41 DS" ~ "Hwy 41 DS"
    ))


# order sites upstream to downstream# NOTE SOME LOGGERS ARE US or DS with the same name
temp$Site_corrected <- factor(temp$Site_corrected, levels = c ("Friant Dam","Stilling Basin", "Friant Channel", "Friant Channel DS", 
                                                               "Friant Bridge", "Interim Facility", "Lost Lake", "Ledger Island", "Ball Ranch", 
                                                               "Willow US","Willow DS", "Willow", "Rank Island","Owl Hollow", "Vulcan", "Brown", 
                                                               "Hwy 41 US","Hwy 41 DS", "Sycamore Island","Scout Island", "Milburn", "Mosios", 
                                                               "Hwy 99 US", "Hwy 99 DS", "Skaggs US", "Skaggs DS"))

  ## plot of corrected site names in temp df
ggplot(temp, aes(x = Site_corrected)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site name frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

#set RM_temp as a factor
temp$RM_temp <- factor(temp$RM_temp)

 ## plot of river miles temp-df
ggplot(temp, aes(x = RM_temp)) +
  geom_bar(fill = "orange") +
  theme_minimal()+
  labs(title = "Site river mile frequency",
       x = "Site",
       y = "Count") +
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))
                    
 ## double check the river mile connected to each site 
ggplot(temp,aes(x = Site_corrected, y = RM_temp, color = RM_temp))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))

 ## Correct river mile associated to each site name 
temp<-temp %>% 
  mutate(RM_corrected = case_when(
    Site_corrected == "Friant Dam" ~ "267.5",
    Site_corrected == "Stilling Basin" ~ "267.5",
    Site_corrected == "Friant Channel" ~ "267.2",
    Site_corrected == "Friant Channel DS" ~ "267.1",
    Site_corrected == "Friant Bridge" ~ "266.7",
    Site_corrected == "Interim Facility" ~ "266.3",
    Site_corrected == "Lost Lake" ~ "265.1",
    Site_corrected == "Ledger Island" ~ "263.5",
    Site_corrected == "Ball Ranch" ~ "262.2",
    Site_corrected == "Willow US" ~ "261.6",
    Site_corrected == "Willow" ~ "260.7",
    Site_corrected == "Willow DS" ~ "260.9",
    Site_corrected == "Rank Island" ~ "259.7",
    Site_corrected == "Vulcan" ~ "258.3",
    Site_corrected == "Owl Hollow" ~ "258.7",
    Site_corrected == "Brown" ~ "257.5",
    Site_corrected == "Hwy 41 US" ~ "256.0",
    Site_corrected == "Hwy 41 DS" ~ "255.7",
    Site_corrected == "Sycamore Island" ~ "254.1",
    Site_corrected == "Scout Island" ~ "250.8",
    Site_corrected == "Milburn" ~ "247.4",
    Site_corrected == "Mosios" ~ "246.1",
    Site_corrected == "Hwy 99 US" ~ "243.6",
    Site_corrected == "Hwy 99 DS" ~ "243.5",
    Site_corrected == "Skaggs US" ~ "232.7",
    Site_corrected == "Skaggs DS" ~ "232.1"
  ))
                       
## double check the river mile connected to each site 
ggplot(temp,aes(x = Site_corrected, y = RM_corrected, color = RM_temp))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))


# double check the river mile connected to each site 
ggplot(temp,aes(x = RM_temp, y = RM_corrected, color = RM_temp))+
  geom_point()+
  theme(axis.text.x = element_text(angle = 45, hjust = 1, size = rel(1.5), colour = "black", face = "bold"))


#save output-------------------
write_rds(temp,"data/temp.rds")
                     
## not sure we still need this code below this line                    
temp<-temp%>%
  mutate(Site_temp = str_trim(Site_temp, side = "right"),
         Site_temp = str_squish(Site_temp))%>%
  unique()

#temp data has some issues, like records with the same
#site name but slightly different RM
#fixing by rounding, talk to Mike about this data issue
temp<-temp%>%
  mutate(RM_temp=floor(RM_temp))
temp_sites<-unique(select(temp,Site_temp,RM_temp))%>%
  filter(!is.na(RM_temp))

temp_sites<-temp_sites%>%
  mutate(Site_temp=ifelse(Site_temp=="SJRV2" & RM_temp==258,"SJRV1",Site_temp),
         RM_temp=ifelse(Site_temp=="Sportsmans Club DS",
                        256,RM_temp),
         RM_temp=ifelse(Site_temp=="Sportsmans Club US",
                        256,RM_temp))

temp<-temp%>%
  select(-RM_temp)%>%
  left_join(temp_sites)

test<-unique(select(temp,Site_temp,RM_temp))

temp<-temp%>%
  filter(!is.na(RM_temp))


                     
#save outputs-------------------
write_rds(detections,"data/detections.rds")
write_rds(flow,"data/flow.rds")
write_rds(temp,"data/temp.rds")
