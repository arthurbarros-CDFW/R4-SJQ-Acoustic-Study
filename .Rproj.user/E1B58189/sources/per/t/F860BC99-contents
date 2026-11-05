#movement data cleaning and formatting
#created: 12/4/2025
#last update: 12/4/2025
rm( list = ls()) #clear env
library(tidyverse)
library(readxl)
library(lubridate)
library(data.table)

detections<-readRDS("outputs/detections_joined.rds")
detections_dt<-setDT(detections)

detections_dt<-detections_dt%>%
  mutate(year = format(detection_datetime, "%Y"),
         date = format(as.Date(detection_datetime,
                               format = "%d/%m/%Y"),
                       "%d/%m/%Y"))

receivers<-readRDS("data/receivers_meta.rds")
years<-2016:2024
receiver_rms <- unique(receivers$River_Mile)

detections <- detections %>%
  mutate(tag_id_code = as.integer(str_remove(Transmitter,".*-")))

#look at fish release date
release_data<-read.csv("data/raw_data/tagging_metadata_All Years.csv")
release_data <- release_data %>%
  mutate(
    datetime_parsed = ymd_hms(UTC_RELEASE_DATE_TIME_PST),
    release_date = as.Date(datetime_parsed),
    release_time = format(datetime_parsed, "%H:%M:%S")
  )
#note I had to change some of the column names in the .csv for ease of use
release_data<-dplyr::select(release_data,TAG_SERIAL_NUMBER,TAG_ID_CODE,
                     Study_Year,
                     RELEASE_LOCATION,
                     datetime_parsed,release_date,release_time,
                     WILD_OR_HATCHERY, STOCK,
                     LENGTH_m, WEIGHT_kg, AGE, SEX)%>%
  filter(!is.na(TAG_ID_CODE))

#add release river miles
release_sites<-read.csv("data/raw_data/release_sites.csv")
release_data<-release_data%>%left_join(release_sites)
release_data<-release_data%>%
  mutate(tag_id_code=TAG_ID_CODE,release_datetime=datetime_parsed)

#------------
#deal with tags being recovered and used again
#------------

#use data.table
detections_dt <- as.data.table(detections)
release_dt <- as.data.table(release_data)

#identify tags with multiple releases
multi_release_tags <- release_dt[
  , .(n_releases = .N), 
  by = tag_id_code
][n_releases > 1, tag_id_code]

#split detections data
detections_single <- detections %>%
  filter(!tag_id_code %in% multi_release_tags)

detections_multi <- detections %>%
  filter(tag_id_code %in% multi_release_tags)

#single release join
result_single <- detections_single %>%
  left_join(release_data)

#multi tag join
result_multi <- detections_multi %>%
  #first all possible matches
  left_join(
    release_data,
    relationship = "many-to-many"
  ) %>%
  #filter for releases before detection
  filter(detection_datetime > release_datetime) %>%
  #for each detection, keep most recent
  group_by(Transmitter, detection_datetime) %>%
  slice_max(order_by = release_datetime, n = 1) %>%
  ungroup()

final_result <- bind_rows(result_single, result_multi)

detections_dt<-final_result

#------------
#deal with simultaneous detections at different receivers
#------------
setorder(detections_dt, tag_id_code, detection_datetime)

detections_dt[, time_diff := difftime(detection_datetime, 
                                   shift(detection_datetime, type = "lag"), 
                                   units = "mins"), by = tag_id_code]

detections_dt[, rm_diff := abs(RM_detection - shift(RM_detection, type = "lag")), by = tag_id_code]

#flag potential errors (detections more than 1 RM away in under 2 minutes)
detections_dt[, erroneous := ifelse(time_diff < 2 & rm_diff > 1, TRUE, FALSE)]
#set first detection to false
detections_dt[, erroneous := ifelse(is.na(erroneous), FALSE, erroneous), by = tag_id_code]

error_detections<-detections_dt%>%
  filter(erroneous==T)

detections_dt<-detections_dt%>%filter(erroneous==F)

#set detection window
detections_dt[, time_window := floor_date(detection_datetime, "2 minutes")]

#group by tag_id_code and time_window to find simultaneous detections

setorder(detections_dt, tag_id_code, detection_datetime)

detections_dt[, detections_in_window := .N, by = .(tag_id_code, time_window)]

multi_detect <- detections_dt[detections_in_window > 1]

#check if detections are at different receivers
multi_detect[, unique_receivers := uniqueN(Receiver.Serial), by = .(tag_id_code, time_window)]

multi_detect[, simultaneous := ifelse(unique_receivers > 1, TRUE, FALSE)]

simultaneous_detections <- multi_detect[simultaneous == TRUE]

setorder(simultaneous_detections, tag_id_code, time_window, -RM_detection)

#only keep detections from furthest upstream receiver
simultaneous_keep <- simultaneous_detections[
  , .SD[1],  #keep first row (highest RM due to ordering)
  by = .(tag_id_code, time_window)
]

simultaneous_remove <- simultaneous_detections[
  , .SD[-1],  # Remove all but the first (upstream) detection
  by = .(tag_id_code, time_window)
]

detections_clean <- detections_dt[!simultaneous_remove, 
                                  on = .(tag_id_code, detection_datetime)]

detections_clean[, was_simultaneous_resolved := FALSE]
detections_clean[simultaneous_keep, 
                 was_simultaneous_resolved := TRUE,
                 on = .(tag_id_code, detection_datetime)]

detections_clean<-detections_clean%>%
  select(-erroneous,-time_window,-detections_in_window,-time_diff,-rm_diff,-datetime_parsed)

saveRDS(detections_clean,"outputs/detections_clean.rds")
