#Raw acoustic data merging
#created: 10/22/2025
#last update: 12/30/2026
#Notes -> the data does not join correctly. The environmental data is all NA's when joined to detection data.
rm( list = ls()) #clear env
library(tidyverse)
library(readxl)
library(lubridate)
library(data.table)

#read data
detections<-readRDS("data/detections.rds")
flow<-readRDS("data/flow.rds")
temp<-readRDS("data/temp.rds")

#join detections to env data
thresh<-1 # set max distance to nearest sensor 
time_window <- 3600  # 1 hour in seconds

#our temp data has a bunch of sites right next to eachother,
temp<-temp%>%
  group_by(date_time,RM_temp,date,time)%>%
  summarise(Temp.C=mean(Temp.C))

#make some renames
detections<-detections%>%
  rename(RM_detection=River_Mile)

#using data.table for joining
detections_dt<-select(setDT(detections),-date,-time)
temp_dt<-setDT(temp)
flow_dt<-setDT(flow)

#filter out records missing data
temp_dt<-temp_dt%>%filter(!is.na(Temp.C))%>%
  filter(!is.na(date_time))
flow_dt<-flow_dt%>%filter(!is.na(Flow.CFS))
detections_dt <- detections_dt[!is.na(date_time)]
temp_dt <- temp_dt[!is.na(date_time)]

#okay let's break this up by year_mon to make it all more manageable
temp_dt<-temp_dt%>%
  mutate(year_mon=format(as.Date(date_time),"%Y-%m"))
detections_dt<-detections_dt%>%
  mutate(year_mon=format(as.Date(date_time),"%Y-%m"))
flow_dt<-flow_dt%>%
  mutate(year_mon=format(as.Date(date_time),"%Y-%m"))

year_months<-unique((detections_dt$year_mon))

month=year_months[1] # this code appears broken? Should year_months be year_mon? See lines 41 - 46.
start<-Sys.time()
print(start)
d_results<-data.table()
d_summary<-data.table()

for(month in year_months){
  print(paste("beginning ",month))
  d=detections_dt%>%filter(year_mon==month)
  d_in<-nrow(d)
  t=temp_dt%>%filter(year_mon==month)
  f=flow_dt%>%filter(year_mon==month)
  
  setkey(t, date_time)
  setkey(d, date_time)
  setkey(f, date_time)
  
  d <- d %>%
    mutate(
      time_lower = date_time - time_window,
      time_upper = date_time + time_window
    )%>%
    rename(detection_datetime=date_time)
  
  dt <- t[
    d,
    on = .(date_time >= time_lower, date_time <= time_upper),
    allow.cartesian = TRUE,
    .(movement_idx = .GRP, detection_datetime, 
      Receiver.Serial,
      Transmitter, RM_detection,
      temp_date_time = x.date_time, RM_temp = x.RM_temp, Temp.C)
  ]
  
  #calculate distances
  dt<-dt%>%
    mutate(temp_time_diff=abs(as.numeric(difftime(detection_datetime, temp_date_time, units = "secs"))),
           temp_rm_diff=abs(RM_detection - RM_temp))
  
  #find nearest temp logger
  min_idx  <- dt[, .I[which.min(temp_rm_diff)], by = .(detection_datetime, Receiver.Serial, Transmitter)]$V1
  dt <- dt[min_idx]
  
  #redo time window for more flow logs
  d <- d %>%
    mutate(
      time_lower = detection_datetime - time_window,
      time_upper = detection_datetime + time_window
    )
  #join flows
  df <- f[
    d,
    on = .(date_time >= time_lower, date_time <= time_upper),
    allow.cartesian = TRUE,
    .(movement_idx = .GRP, detection_datetime, Receiver.Serial,
      Transmitter, RM_detection,
      flow_date_time = x.date_time, RM_flow = x.RM_flow, Flow.CFS)
  ]
  
  #calculate distances
  df<-df%>%
    mutate(flow_time_diff=abs(as.numeric(difftime(detection_datetime, flow_date_time, units = "secs"))),
           flow_rm_diff=abs(RM_detection - RM_flow))
  
  #find nearest temp logger
  min_idx  <- df[, .I[which.min(flow_rm_diff)], by = .(detection_datetime, Receiver.Serial, Transmitter)]$V1
  df <- df[min_idx]
  
  d_joined<-d%>%left_join(df)%>%left_join(dt)
  d_results<-d_results%>%rbind(d_joined)
  
  d_out<-nrow(d_joined)
  d_sum<-data.table(d_in,d_out,month)
  d_sum$diff=d_sum$d_out-d_sum$d_in
  d_summary<-d_summary%>%rbind(d_sum)
}

saveRDS(d_results,"outputs/detections_joined.rds")
end<-Sys.time()
end-start #time dif ~6min

### this join does not work now. environmental data is NA's in d_results df 
