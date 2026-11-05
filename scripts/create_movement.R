rm( list = ls()) #clear env
library(tidyverse)
library(data.table)

#---------------
#create movement data
#---------------
detections_clean<-readRDS("outputs/detections_clean.rds")
start<-Sys.time()
movement<-detections_clean%>%
  arrange(Transmitter,detection_datetime)%>%
  #drop duplicate reciever detections (sometimes the same transmitter
  #is detected at two nearby recievers at the same time)
  distinct(Transmitter,detection_datetime,.keep_all=TRUE)%>%
  group_by(Transmitter)%>%
  mutate(next_RM=lead(RM_detection),
         next_date_time=lead(detection_datetime),
         prior_RM = lag(RM_detection),
         prior_date_time = lag(detection_datetime),
         past_movement=RM_detection-prior_RM,
         future_movement=next_RM-RM_detection,
         time_diff=as.numeric(difftime(detection_datetime,prior_date_time,units='secs'))
  )
end<-Sys.time()
end-start #run time ~40 seconds

movement<-movement%>%
  mutate(delta=abs(past_movement)/time_diff)

#delta testing
high_deltas<-movement%>%
  filter(delta>0.1)%>%
  mutate(year=format(as.Date(detection_datetime,
                             format="%d/%m/%Y"),
                     "%Y"))
#convert back to tibble if needed
movement <- as_tibble(movement)
movement<-select(movement,-movement_idx,-time_lower,-time_upper,
                 -TAG_SERIAL_NUMBER,-RELEASE_LOCATION)

#create a fish UID
movement<-movement%>%
  arrange(tag_id_code, Study_Year) %>%
  group_by(tag_id_code, Study_Year) %>%
  mutate(
    duplicate_count = row_number(),
    fish_id = ifelse(
      n() == 1,  #
      as.character(paste(Study_Year,tag_id_code,sep="_")),
      paste(Study_Year,paste(tag_id_code, ".", duplicate_count - 1,sep=''),sep="_")
    )
  ) %>%
  ungroup() %>%
  select(-duplicate_count)  #remove helper column

#lets seperate everything out for easier handling
movement_dt<-setDT(movement)

fish_cols <- c("fish_id", "Transmitter", "Study_Year", "tag_id_code", 
               "release_date", "release_time", "release_datetime", "RM_release", 
               "WILD_OR_HATCHERY", "STOCK", "LENGTH_m", "WEIGHT_kg", "AGE", "SEX")

fish_data <- unique(movement_dt[, ..fish_cols])

env_cols <- c("fish_id", "Transmitter", "Study_Year", "tag_id_code", 
              "detection_datetime", "Receiver.Serial", "RM_detection", "year_mon", 
              "flow_date_time", "RM_flow", "Flow.CFS", "temp_date_time", "RM_temp", "Temp.C")

env_data <- unique(movement_dt[, ..env_cols])

movement<-movement%>%
  select(fish_id,
         Transmitter,Study_Year,tag_id_code,
         detection_datetime,Receiver.Serial,RM_detection,
         year_mon,next_RM,next_date_time,
         prior_RM,prior_date_time,past_movement,future_movement,time_diff,delta)

saveRDS(movement,"outputs/movement.rds")
saveRDS(fish_data,"outputs/fish_data.rds")
saveRDS(env_data,"outputs/env_data.rds")
