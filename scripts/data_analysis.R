#data analysis
#created: 10/27/2025
#last update: 12/4/2025
rm( list = ls()) #clear env
library(tidyverse)
library(readxl)
library(lubridate)
library(data.table)

movement_final<-readRDS("outputs/movement.rds")
receivers<-readRDS("data/receivers_meta.rds")
fish_data<-readRDS("outputs/fish_data.rds")

#-------------------
#set up study year time spread
#-------------------
study_year_min<-fish_data%>%
  group_by(Study_Year)%>%
  summarise(first_release=min(release_date))
study_year_max<-movement_final%>%
  group_by(Study_Year)%>%
  summarise(final_detection=max(as.Date(detection_datetime)))
study_year_range<-study_year_min%>%
  left_join(study_year_max)

#-------------------
#find "spawners"
#-------------------

#pull out all detections after Sept 1st
potential_spawners<-movement_final%>%
  group_by(fish_id,Transmitter, Study_Year)%>%
  filter(
    month(detection_datetime) > 9 |  #after 
      (month(detection_datetime) == 9 & day(detection_datetime) >= 1)  #Sept 1
    )

#success/survival to spawning season is defined as any "upstream movement" after Sept 1st
alive_spawners_summary <- potential_spawners %>%
  group_by(fish_id,Transmitter, Study_Year) %>%
  summarize(
    had_upstream_movement_afterSept1 = any(past_movement > 0, na.rm = TRUE),
    total_upstream_movements_afterSept1 = sum(past_movement > 0, na.rm = TRUE),
    last_detection = max(detection_datetime),
    .groups = 'drop'
  ) %>%
  filter(had_upstream_movement_afterSept1 == TRUE)

fish_data<-fish_data%>%
  mutate(success=ifelse(fish_id%in%unique(alive_spawners_summary$fish_id),T,F))

#-------------------
#test success
#-------------------

#proportional success tests by sex

#check distribution
table(fish_data$SEX, useNA = "always")
table(fish_data$success, useNA = "always")
table(fish_data$WILD_OR_HATCHERY,useNA = "always")

#pull only records with known sex
fish_data_sex <- fish_data %>%
  filter(SEX %in% c("Male", "Female")) %>%
  mutate(
    SEX = factor(SEX, levels = c("Male", "Female"))
  )

table(fish_data_sex$SEX, fish_data_sex$success)

#we couldn't get enough sexed wild fish
table(fish_data$WILD_OR_HATCHERY, fish_data$success)

#chi-square
sex_cont_table <- table(fish_data_sex$SEX, fish_data_sex$success)
sex_chi_test <- chisq.test(sex_cont_table)
print(sex_chi_test)
sex_prop_test<-prop.test(sex_cont_table)

#log-regression
sex_logit_model<-glm(success~SEX,data=fish_data_sex,family=binomial(link="logit"))
summary(sex_logit_model)

sex_summary <- fish_data_sex %>%
  group_by(SEX) %>%
  summarise(
    n = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE)
  ) %>%
  ungroup()


ggplot(sex_summary, aes(x = SEX, y = success_rate)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
    geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n, ")")), 
            vjust = -1, size = 4) +
  labs(
    title = "'Success' Rate by Sex",
    x = "Sex",
    y = "Success Rate",
    caption = paste("Chi-squared test p-value:", round(sex_chi_test$p.value, 4))
  ) +
  ylim(0, 1) +
  theme_minimal()
ggsave(filename = "outputs/tests/success_sex.png", scale =1.5)

#source 
fish_data_source<-fish_data%>%
  filter(Study_Year==2022)
source_cont_table <- table(fish_data_source$WILD_OR_HATCHERY, fish_data_source$success)
source_fisher_test <- fisher.test(source_cont_table)
print(source_fisher_test)
source_logit_model<-glm(success~WILD_OR_HATCHERY,data=fish_data,family=binomial(link="logit"))
summary(source_logit_model)

source_summary <- fish_data %>%
  group_by(WILD_OR_HATCHERY,Study_Year) %>%
  #filter(Study_Year==2022)%>%
  summarise(
    n = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE),
    se = sqrt(success_rate * (1 - success_rate) / n),
    ci_lower = success_rate - 1.96 * se,
    ci_upper = success_rate + 1.96 * se
  ) %>%
  
  ungroup()

ggplot(source_summary, aes(x = WILD_OR_HATCHERY, y = success_rate,fill=WILD_OR_HATCHERY)) +
  geom_bar(stat = "identity", alpha = 0.7) +
  
  geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n, ")")), 
            vjust = -1, size = 4) +
  labs(
    title = "'Success' Rate by Source",
    x = "Source",
    y = "Success Rate",
    caption = paste("Fisher's exact test p-value:", round(source_fisher_test$p.value, 4))
  ) +
  ylim(0, 1) +
  facet_grid(.~Study_Year)+
  theme_minimal()
ggsave(filename = "outputs/tests/success_source.png", scale =1.5)

#Study_Year
table(fish_data$Study_Year, useNA = "always")
year_success <- fish_data %>%
  group_by(Study_Year) %>%
  filter(Study_Year!=2020)%>%
  summarise(
    n_fish = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE),
    success_se = sqrt(success_rate * (1 - success_rate) / n_fish)
  )

ggplot(year_success, aes(x = factor(Study_Year), y = success_rate)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
  geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n_fish, ")")), 
            vjust = 0.5, size = 3.5) +
  labs(x = "Study Year", y = "Success Rate", 
       title = "'Success Rate' by Study Year") +
  theme_minimal()
ggsave(filename = "outputs/tests/success_year.png", scale =1.5)

#release timing
fish_data<-fish_data%>%
  mutate(release_month_day=format(release_date,"%m-%d"),
         release_month=as.numeric(format(release_date,"%m")))
ggplot(fish_data, aes(x = release_month)) +
  geom_bar() +
  labs(title = "Fish Releases by Month",
       x = "Month",
       y = "Count") +
  facet_wrap(Study_Year~.)+
  theme_minimal()

ggsave(filename = "outputs/tests/release_month.png", scale =1.5)

fish_data<-fish_data%>%
  mutate(release_timing=ifelse(release_month<7,
                               "early release","late_release"))
#first try just 2017
fish_data_release<-fish_data%>%
  filter(Study_Year==2017)
#chi-square
release_cont_table <- table(fish_data_release$release_timing, fish_data_release$success)
release_chi_test <- chisq.test(release_cont_table)
print(release_chi_test)
release_prop_test<-prop.test(release_cont_table)

release_summary <- fish_data_release %>%
  group_by(release_timing) %>%
  summarise(
    n = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE),
    se = sqrt(success_rate * (1 - success_rate) / n),
    ci_lower = success_rate - 1.96 * se,
    ci_upper = success_rate + 1.96 * se
  ) %>%
  ungroup()

ggplot(release_summary, aes(x = release_timing, y = success_rate)) +
  geom_bar(stat = "identity", fill = "lightgreen", alpha = 0.7) +
  
  geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n, ")")), 
            vjust =1, size = 4) +
  labs(
    title = "'Success' Rate by release timing (2017)",
    x = "Release timing",
    y = "Success Rate",
    caption = paste("Chi-squared test p-value:", round(release_chi_test$p.value, 4))
  ) +
  ylim(0, 1) +
  theme_minimal()
ggsave(filename = "outputs/tests/success_release2017.png", scale =1.5)

#first try just 2018
fish_data_release<-fish_data%>%
  filter(Study_Year==2018)
#chi-square
release_cont_table <- table(fish_data_release$release_timing, fish_data_release$success)
release_chi_test <- chisq.test(release_cont_table)
print(release_chi_test)
release_prop_test<-prop.test(release_cont_table)

release_summary <- fish_data_release %>%
  group_by(release_timing) %>%
  summarise(
    n = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE),
    se = sqrt(success_rate * (1 - success_rate) / n),
    ci_lower = success_rate - 1.96 * se,
    ci_upper = success_rate + 1.96 * se
  ) %>%
  ungroup()

ggplot(release_summary, aes(x = release_timing, y = success_rate)) +
  geom_bar(stat = "identity", fill = "lightgreen", alpha = 0.7) +
  
  geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n, ")")), 
            vjust =1, size = 4) +
  labs(
    title = "'Success' Rate by release timing (2018)",
    x = "Release timing",
    y = "Success Rate",
    caption = paste("Chi-squared test p-value:", round(release_chi_test$p.value, 4))
  ) +
  ylim(0, 1) +
  theme_minimal()
ggsave(filename = "outputs/tests/success_release2018.png", scale =1.5)

#all years?
fish_data_release<-fish_data
#chi-square
release_cont_table <- table(fish_data_release$release_timing, fish_data_release$success)
release_chi_test <- chisq.test(release_cont_table)
print(release_chi_test)
release_prop_test<-prop.test(release_cont_table)

release_summary <- fish_data_release %>%
  group_by(release_timing) %>%
  summarise(
    n = n(),
    n_success = sum(success, na.rm = TRUE),
    success_rate = mean(success, na.rm = TRUE),
    se = sqrt(success_rate * (1 - success_rate) / n),
    ci_lower = success_rate - 1.96 * se,
    ci_upper = success_rate + 1.96 * se
  ) %>%
  ungroup()

ggplot(release_summary, aes(x = release_timing, y = success_rate)) +
  geom_bar(stat = "identity", fill = "lightgreen", alpha = 0.7) +
  
  geom_text(aes(label = paste0(round(success_rate * 100, 1), "%\n(n=", n, ")")), 
            vjust = -1, size = 4) +
  labs(
    title = "'Success' Rate by release timing",
    x = "Release timing",
    y = "Success Rate",
    caption = "Chi-squared test p-value <0.01" )+
  ylim(0, 1) +
  theme_minimal()
ggsave(filename = "outputs/tests/success_release.png", scale =1.5)


#-------------------
#holding vs roaming periods
#-------------------
#define thresholds
holding_threshold_rm<-1
holding_threshold_days<-10
movement_threshold_rm<-1

movement_final<-movement_final%>%
  mutate(
    detection_date=as.Date(detection_datetime),
    detection_hour = hour(detection_datetime)
  )

successful_movement<-movement_final%>%
  filter(fish_id %in% unique(alive_spawners_summary$fish_id))%>%
  filter(!is.na(RM_detection))

#daily fish movement data
daily_movement <- successful_movement %>%
  group_by(fish_id, Transmitter, Study_Year, detection_date) %>%
  summarise(
    n_detections = n(),
    avg_RM = mean(RM_detection, na.rm = TRUE),
    min_RM = min(RM_detection, na.rm = TRUE),
    max_RM = max(RM_detection, na.rm = TRUE),
    rm_range = max_RM - min_RM,
    .groups = 'drop'
  ) %>%
  arrange(fish_id, detection_date) %>%
  group_by(fish_id) %>%
  mutate(
    #movement from previous day
    daily_movement = avg_RM - lag(avg_RM),
    abs_daily_movement = abs(daily_movement),
    
    #classify day type
    day_type = case_when(
      #1)if movement exceeds threshold, not a holding day
      abs_daily_movement > movement_threshold_rm ~ "active_movement_day",
      #2)if range is small, it's a holding day
      rm_range <= holding_threshold_rm ~ "holding_day",
      #default: uncertain
      TRUE ~ "uncertain_day"
    )
  ) %>%
  ungroup()


identify_holding_periods_rle <- function(data) {
  #process each fish separately
  result <- data.frame()
  
  for(fish in unique(data$fish_id)) {
    rep_data <- data %>% 
      filter(fish_id == fish) %>%
      arrange(detection_date)
    
    #use rle (run-length-encoding) to find consecutive holding days
    is_holding <- rep_data$day_type == "holding_day"
    rle_result <- rle(is_holding)
    
    #make run IDs
    run_ids <- rep(seq_along(rle_result$lengths), rle_result$lengths)
    
    rep_data$run_id <- run_ids
    rep_data$is_holding_run <- is_holding
    
    #fill in detection gaps over long gaps
    rep_data_filled<-rep_data%>%
      mutate(
        holding_group = ifelse(day_type == "holding_day", 1, 0),
        # Create groups of consecutive holding days with same avg_RM
        holding_run = cumsum(
          !(day_type == "holding_day" & lag(day_type, default = "") == "holding_day" & 
              avg_RM == lag(avg_RM, default = first(avg_RM)))
          )
      )%>%
      #filter(day_type=="holding_day")%>%
      group_by(fish_id,avg_RM,holding_run)%>%
      mutate(
        date_diff=as.numeric(detection_date-lag(detection_date)),
        has_gap=any(date_diff>1,na.rm=T)
      )%>%
      ungroup()%>%
      group_by(avg_RM,holding_run)%>%
      complete(
        detection_date = seq(min(detection_date), max(detection_date), by = "1 day")
      )%>%
      fill(
        Transmitter, Study_Year,fish_id, n_detections, min_RM, max_RM, 
        rm_range, day_type, run_id, is_holding_run, .direction = "downup"
      )
    
    #get run lengths
    rep_data_filled <- rep_data_filled %>%
      group_by(run_id) %>%
      mutate(
        run_length = n(),
        holding_period_id = ifelse(is_holding_run[1] & run_length >= holding_threshold_days,
                                   paste(fish_id, run_id, sep = "_"), NA)
      ) %>%
      ungroup()
    
    #make prior recording beginning of holding if no other detections
    rep_data_filled<- rep_data_filled %>%
      arrange(fish_id, detection_date) %>%
      group_by(fish_id) %>%
      mutate(
        #identify next day type
        next_day_type = lead(day_type),
        next_holding_period_id = lead(holding_period_id),
        next_abs_daily_movement = lead(abs_daily_movement),
        
        #flag days that are active movement followed by holding with zero movement
        is_transition_point = day_type == "active_movement_day" &
          next_day_type == "holding_day" &
          next_abs_daily_movement == 0 &
          !is.na(next_holding_period_id),
        
        #update holding_period_id for transition days
        holding_period_id = ifelse(
          is_transition_point,
          next_holding_period_id,
          holding_period_id
        )
      )
    
    result <- bind_rows(result, rep_data_filled)
  }
  return(result)
}

daily_movement_output <- identify_holding_periods_rle(daily_movement)

#summarize holding periods
holding_periods <- daily_movement_output %>%
  filter(!is.na(holding_period_id)) %>%
  group_by(fish_id, holding_period_id,Study_Year) %>%
  summarise(
    start_date = min(detection_date),
    end_date = max(detection_date),
    duration_days = as.numeric(difftime(end_date, start_date, units = "days")) + 1,
    avg_RM = mean(avg_RM, na.rm = TRUE),
    min_RM = min(min_RM, na.rm = TRUE),
    max_RM = max(max_RM, na.rm = TRUE),
    total_detections = sum(n_detections),
    .groups = 'drop'
  )

write.csv(holding_periods,"outputs/holding_periods.csv",row.names = F)

for(i in 1:nrow(alive_spawners_summary)){
  print(paste("fish ",i))
  t <- alive_spawners_summary$fish_id[i]
  d <- successful_movement %>%
    filter(fish_id == t) %>%
    dplyr::select(Transmitter,detection_datetime, RM_detection,Study_Year)%>%
    filter(!is.na(RM_detection))
  d<-d%>%left_join(fish_data)
  y<-unique(d$Study_Year)
  r<-receivers%>%filter(year%in%y)
  sex<-d$SEX[1]
  source<-d$WILD_OR_HATCHERY[1]
  h<-holding_periods%>%
    filter(fish_id==t)
  
  date_range <- study_year_range %>%
    filter(Study_Year == y)
  
  start_date <- date_range$first_release
  end_date <- date_range$final_detection
  
  plot <- ggplot() +
    #holding period rectangles
    {
      if(nrow(h) > 0) {
        geom_rect(data = h,
                  aes(xmin = as.Date(start_date),
                      xmax = as.Date(end_date) + 1,
                      ymin = min(r$River_Mile, na.rm = TRUE),  # Give some buffer
                      ymax = max(r$River_Mile, na.rm = TRUE),
                      fill = "Holding Period"),
                  alpha = 0.3,
                  show.legend = TRUE)
      }
    } +
    #movement data
    geom_point(data = d, 
               aes(x = as.Date(detection_datetime), 
                   y = RM_detection,
                   color = "Detections")) +
    geom_line(data = d,
              aes(x = as.Date(detection_datetime), 
                  y = RM_detection,
                  color = "Detections"),
              alpha = 0.5) +
    scale_x_date(
      date_breaks = "1 month", 
      date_labels = "%Y %b",
      limits = c(start_date-1, end_date+1)
    ) +
    #receiver lines
    geom_hline(data = r,
               aes(yintercept = River_Mile, 
                   linetype = "Receiver"),
               color = "red", 
               alpha = 0.5) +
    #release info
    geom_vline(xintercept = d$release_date[1],
               color = "blue", 
               linetype = "dashed",
               alpha = 0.7,
               linewidth = 0.8) +
    geom_hline(yintercept = d$RM_release[1],
               color = "blue", 
               linetype = "dashed",
               alpha = 0.7,
               linewidth = 0.8) +
    geom_point(aes(x = d$release_date[1],
                   y = d$RM_release[1],
                   shape = "Release"),
               color = "blue",
               size = 4) +
    #customize
    scale_fill_manual(name = "", 
                      values = c("Holding Period" = "green")) +
    scale_color_manual(name = "", 
                       values = c("Detections" = "black")) +
    scale_linetype_manual(name = "", 
                          values = c("Receiver" = "dashed")) +
    scale_shape_manual(name = "", 
                       values = c("Release" = 16)) +
    labs(
      x = "Detection Date",
      y = "Detection River Mile (RM)",
      title = paste(d$Transmitter[1], "Study Year:", y, 
                    "Source:", source, "Sex:", sex, sep = " ")
    ) +
    theme(
      axis.title.x = element_text(size = 12, face = "bold"),
      axis.title.y = element_text(size = 12, face = "bold"),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50"),
      legend.position = "bottom",
      legend.box = "horizontal"
    ) +
    guides(fill = guide_legend(order = 1),
           color = guide_legend(order = 2),
           linetype = guide_legend(order = 3),
           shape = guide_legend(order = 4))
  
  ggsave(plot, filename = paste("outputs/fish_move/survivors/", t, ".png", sep = ""), scale =2)

}

#------------------------------
#plot unsuccessful fish
#------------------------------

unsuccessful_movement<-movement_final%>%
  filter(!fish_id %in% unique(alive_spawners_summary$fish_id))%>%
  filter(!is.na(RM_detection))

#daily fish movement data unsuccesful fish
unsuccessful_daily_movement <- unsuccessful_movement %>%
  group_by(fish_id, Transmitter, Study_Year, detection_date) %>%
  summarise(
    n_detections = n(),
    avg_RM = mean(RM_detection, na.rm = TRUE),
    min_RM = min(RM_detection, na.rm = TRUE),
    max_RM = max(RM_detection, na.rm = TRUE),
    rm_range = max_RM - min_RM,
    .groups = 'drop'
  ) %>%
  arrange(fish_id, detection_date) %>%
  group_by(fish_id) %>%
  mutate(
    #movement from previous day
    daily_movement = avg_RM - lag(avg_RM),
    abs_daily_movement = abs(daily_movement),
    
    #classify day type
    day_type = case_when(
      #1)if movement exceeds threshold, not a holding day
      abs_daily_movement > movement_threshold_rm ~ "active_movement_day",
      #2)if range is small, it's a holding day
      rm_range <= holding_threshold_rm ~ "holding_day",
      #default: uncertain
      TRUE ~ "uncertain_day"
    )
  ) %>%
  ungroup()



unsuccessful_fish<-fish_data%>%
  filter(success==F)

unsuccessful_daily_movement_output <- identify_holding_periods_rle(unsuccessful_daily_movement)

#summarize holding periods
unsuccessful_holding_periods <- unsuccessful_daily_movement_output %>%
  filter(!is.na(holding_period_id)) %>%
  group_by(fish_id, holding_period_id,Study_Year) %>%
  summarise(
    start_date = min(detection_date),
    end_date = max(detection_date),
    duration_days = as.numeric(difftime(end_date, start_date, units = "days")) + 1,
    avg_RM = mean(avg_RM, na.rm = TRUE),
    min_RM = min(min_RM, na.rm = TRUE),
    max_RM = max(max_RM, na.rm = TRUE),
    total_detections = sum(n_detections),
    .groups = 'drop'
  )

write.csv(unsuccessful_holding_periods,"outputs/unsuccessful_holding_periods.csv",row.names = F)

for(i in 1:nrow(unsuccessful_fish)){
  print(paste("fish ",i))
  t <- unsuccessful_fish$fish_id[i]
  d <- movement_final %>%
    filter(fish_id == t) %>%
    dplyr::select(Transmitter,detection_datetime, RM_detection,Study_Year)%>%
    filter(!is.na(RM_detection))
  d<-d%>%left_join(fish_data)
  y<-unique(d$Study_Year)
  r<-receivers%>%filter(year%in%y)
  sex<-d$SEX[1]
  source<-d$WILD_OR_HATCHERY[1]
  
  date_range <- study_year_range %>%
    filter(Study_Year == y)
  
  start_date <- date_range$first_release
  end_date <- date_range$final_detection
  
  plot <- ggplot() +
    #movement data
    geom_point(data = d, 
               aes(x = as.Date(detection_datetime), 
                   y = RM_detection,
                   color = "Detections")) +
    geom_line(data = d,
              aes(x = as.Date(detection_datetime), 
                  y = RM_detection,
                  color = "Detections"),
              alpha = 0.5) +
    scale_x_date(
      date_breaks = "1 month", 
      date_labels = "%Y %b",
      limits = c(start_date-1, end_date+1)
    ) +
    #receiver lines
    geom_hline(data = r,
               aes(yintercept = River_Mile, 
                   linetype = "Receiver"),
               color = "red", 
               alpha = 0.5) +
    #release info
    geom_vline(xintercept = d$release_date[1],
               color = "blue", 
               linetype = "dashed",
               alpha = 0.7,
               linewidth = 0.8) +
    geom_hline(yintercept = d$RM_release[1],
               color = "blue", 
               linetype = "dashed",
               alpha = 0.7,
               linewidth = 0.8) +
    geom_point(aes(x = d$release_date[1],
                   y = d$RM_release[1],
                   shape = "Release"),
               color = "blue",
               size = 4) +
    #customize
    scale_color_manual(name = "", 
                       values = c("Detections" = "black")) +
    scale_linetype_manual(name = "", 
                          values = c("Receiver" = "dashed")) +
    scale_shape_manual(name = "", 
                       values = c("Release" = 16)) +
    labs(
      x = "Detection Date",
      y = "Detection River Mile (RM)",
      title = paste(d$Transmitter[1], "Study Year:", y, 
                    "Source:", source, "Sex:", sex, sep = " ")
    ) +
    theme(
      axis.title.x = element_text(size = 12, face = "bold"),
      axis.title.y = element_text(size = 12, face = "bold"),
      plot.title = element_text(size = 14, face = "bold"),
      plot.subtitle = element_text(size = 10, color = "gray50"),
      legend.position = "bottom",
      legend.box = "horizontal"
    ) +
    guides(fill = guide_legend(order = 1),
           color = guide_legend(order = 2),
           linetype = guide_legend(order = 3),
           shape = guide_legend(order = 4))
  
  ggsave(plot, filename = paste("outputs/fish_move/unsuccessful/", t, ".png", sep = ""), scale =2)
  
}

#-------------------
#holding areas
#-------------------

#plot receivers by year
ggplot(data=receivers,aes(x=factor(year),y=River_Mile))+
  geom_point()+
  labs(
    title = "Receiver Deployments",
    x = "Study Year",
    y = "River Mile"
  ) +
  theme_minimal()
ggsave(filename = "outputs/tests/receiver_deployment.png", scale =1.5)


#summary statistics by river position
holding_periods_filtered<-holding_periods%>%
  filter(avg_RM>240)

summary_by_RM <- holding_periods_filtered %>%
  group_by(avg_RM) %>%
  summarise(
    n_holding_periods = n(),
    mean_duration = mean(duration_days),
    sd_duration = sd(duration_days),
    median_duration = median(duration_days),
    total_duration = sum(duration_days),
    total_detections = sum(total_detections),
    .groups = 'drop'
  ) %>%
  arrange(avg_RM)

print(summary_by_RM)

#viz distribution
ggplot(holding_periods_filtered, aes(x = avg_RM, y = duration_days)) +
  geom_point(alpha = 0.5) +
  geom_smooth(method = "loess", se = TRUE) +
  labs(
    title = "Holding Duration by River Position",
    x = "River Mile (RM)",
    y = "Duration (days)"
  ) +
  theme_minimal()

#boxplot by RM groups
holding_periods_filtered %>%
  mutate(RM_group = cut(avg_RM, breaks = seq(240, 275, by = 2))) %>%
  ggplot(aes(x = RM_group, y = duration_days)) +
  geom_boxplot() +
  labs(
    title = "Holding Duration by River Mile Groups",
    x = "River Mile Group",
    y = "Duration (days)"
  ) +
  theme_minimal() +
  facet_wrap(.~Study_Year)+
  theme(axis.text.x = element_text(angle = 45, hjust = 1))

ggsave(filename = "outputs/holding_time/holding_duration.png", scale =1.5)

#anova test for differences
holding_periods_filtered <-holding_periods_filtered%>%
  mutate(RM_group = cut(avg_RM, breaks = seq(240, 275, by = 2)))

anova_result <- aov(duration_days ~ RM_group, data = holding_periods_filtered)
summary(anova_result)

#post-hoc anova test
library(multcomp)
if (summary(anova_result)[[1]]$"Pr(>F)"[1] < 0.05) {
  posthoc <- glht(anova_result, linfct = mcp(RM_group = "Tukey"))
  summary(posthoc)
}

# Option B: Linear regression (RM as continuous)
lm_result <- lm(duration_days ~ avg_RM, data = holding_periods_filtered)
summary(lm_result)

#another option: kruskal wallis test
kruskal_result <- kruskal.test(duration_days ~ RM_group, data = holding_periods_filtered)
print(kruskal_result)
pairwise.wilcox.test(holding_periods_filtered$duration_days,
                     holding_periods_filtered$RM_group)


#fish presence
fish_by_RM <- holding_periods_filtered %>%
  # Group by river mile (rounded for binning)
  mutate(RM_group = cut(avg_RM, breaks = seq(240, 275, by = 2))) %>%
  group_by(RM_group) %>%
  summarise(
    n_unique_fish = n_distinct(fish_id),
    n_holding_periods = n(),
    total_duration = sum(duration_days),
    mean_duration_per_fish = mean(duration_days),
    .groups = 'drop'
  ) %>%
  arrange(desc(n_unique_fish))

print(fish_by_RM)

#viz number of fish by RM group
ggplot(fish_by_RM, aes(x = RM_group, y = n_unique_fish)) +
  geom_bar(stat = "identity", fill = "steelblue", alpha = 0.7) +
  geom_text(aes(label = n_unique_fish), vjust = -0.5, size = 3) +
  labs(
    title = "Number of Unique Fish Holding by River Mile",
    x = "River Mile (rounded)",
    y = "Number of Unique Fish"
  ) +
  theme_minimal()

ggsave(filename = "outputs/holding_time/holding_counts.png", scale =1.5)

#density plot of fish by avgRM
ggplot(holding_periods_filtered, aes(x = avg_RM)) +
  geom_density(fill = "steelblue", alpha = 0.5, bw = 1) +  # bandwidth = 1 mile
  geom_rug(aes(color = fish_id), alpha = 0.3) +
  labs(
    title = "Density of Fish Holding Locations",
    x = "River Mile",
    y = "Density"
  ) +
  theme_minimal() +
  theme(legend.position = "none")

holding_periods_filtered <- holding_periods_filtered %>%
  mutate(
    RM_section = cut(avg_RM, 
                     breaks = seq(floor(min(avg_RM)), 
                                  ceiling(max(avg_RM)), 
                                  by = 2),
                     labels = FALSE)  # or use actual mile ranges
  )

#use chi-square goodness-of-fit test to test for even distribution
section_counts <- holding_periods_filtered %>%
  group_by(RM_group) %>%
  summarise(
    observed = n_distinct(fish_id),
    .groups = 'drop'
  )

#create uniform distribution to test against
expected_uniform <- n_distinct(holding_periods_filtered$fish_id) / nrow(section_counts)
section_counts$expected <- expected_uniform

chi_test <- chisq.test(section_counts$observed)
print(chi_test)

#if significant, which sections differ?
section_counts$residuals <- chi_test$residuals
section_counts$std_residuals <- (section_counts$observed - section_counts$expected) / 
  sqrt(section_counts$expected)

#sections with std resid > 2 are noteworthy
section_counts$significant <- abs(section_counts$std_residuals) > 2
print(section_counts)

#see if patterns change by year
fish_by_RM_year <- holding_periods_filtered %>%
  mutate(RM_group = cut(avg_RM, breaks = seq(240, 275, by = 2))) %>%
  group_by(Study_Year, RM_group) %>%
  summarise(
    n_fish = n_distinct(fish_id),
    .groups = 'drop'
  )

#create heatmap of year/RM group
ggplot(fish_by_RM_year, aes(x = RM_group, y = factor(Study_Year), fill = n_fish)) +
  geom_tile() +
  scale_fill_gradient(low = "white", high = "steelblue", name = "Number of Fish") +
  labs(
    title = "Fish Holding Patterns by Year and River Mile",
    x = "River Section",
    y = "Year"
  ) +
  theme_minimal()

ggsave(filename = "outputs/holding_time/holding_counts_year.png", scale =1.5)

#test for yearly consistency 
year_consistency <- fish_by_RM_year %>%
  group_by(RM_group) %>%
  summarise(
    mean_fish = mean(n_fish),
    sd_fish = sd(n_fish),
    cv_fish = sd_fish / mean_fish * 100,  #CV
    consistent = cv_fish < 50,  #less tan 50% CV = consistent
    .groups = 'drop'
  ) %>%
  arrange(desc(mean_fish))

print(year_consistency)

#id consistent hotspots, this isn't right yet.
hotspots <- year_consistency %>%
  filter(mean_fish > quantile(mean_fish, 0.75))

cat("\nConsistent hotspots across years (high mean, low variation):\n")
print(hotspots)
