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


#format River Miles------------------
#let's not use stations and instead use each years receiver deployment location

detections<-detections%>%
  separate(Receiver, 
           into = c("Prefix", "Receiver.Serial"), 
           sep = "-", remove = FALSE)
detections<-detections%>%
  mutate(Receiver.Serial=as.numeric(Receiver.Serial))

detections <- detections %>%
  mutate(year = format(date_time, "%Y"))

detections<-detections%>%
  mutate(year=as.numeric(year))

station_meta<-read_xlsx("data/raw_data/instrument_deployment_All Years_20250714.xlsx",
                        sheet="Deployment")
sites_rm<-station_meta%>%
  select(INS_SERIAL_NO,River_Mile,Study_Year)%>%
  rename(Receiver.Serial=INS_SERIAL_NO,
         year=Study_Year)
sites_rm<-unique(sites_rm)

write_rds(sites_rm,"data/receivers_meta.rds")
detections<-unique(select(detections,date_time,date,time,
                          year,Transmitter,Receiver.Serial))

detections<-detections%>%
  left_join(sites_rm)

#flow
unique(select(flow,Site_flow,RM_flow))
flow<-flow%>%
  mutate(RM_flow=ifelse(is.na(RM_flow)&Site_flow=="SKB",232.07,RM_flow))

#temp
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
