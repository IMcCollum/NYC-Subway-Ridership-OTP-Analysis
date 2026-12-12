#LOAD LIBRARIES 
library(tidyverse)
library(lubridate)
library(testthat)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)

#LOAD FUNCTIONS 
source("On-Time Performance (OTP).R")

#LOAD SUBWAY DATA 10/19/26 - 10/23/26

#use colClasses to ensure all columns are character class 
sch_trps <- read.csv ("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/trips.txt", colClasses = "character")
sch_stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stop_times.txt", colClasses = "character")
stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stops.txt",colClasses = "character")

#October trips 
act_stps_list <- list (
  "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"),
  "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_stop_times.csv", colClasses = "character"),
  "2026-10-21" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:21/subwaydatanyc_2026-10-21_stop_times.csv", colClasses = "character"),
  "2026-10-22" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:22/subwaydatanyc_2026-10-22_stop_times.csv", colClasses = "character"),
  "2026-10-23" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:23/subwaydatanyc_2026-10-23_stop_times.csv", colClasses = "character")
)


act_trps_list <- list (
  "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"),
  "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_trips.csv", colClasses = "character"),
  "2026-10-21" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:21/subwaydatanyc_2026-10-21_trips.csv", colClasses = "character"),
  "2026-10-22" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:22/subwaydatanyc_2026-10-22_trips.csv", colClasses = "character"),
  "2026-10-23" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:23/subwaydatanyc_2026-10-23_trips.csv", colClasses = "character")
)

#LOAD RIDERSHIP DATA 

ridrp <- read.csv('/Users/ianzmccollum/Desktop/STAT1560 Final Project/ridership_data/MTA_Subway_Customer_Journey-Focused_Metrics__Beginning_2015_20261209.csv', colClasses = "character")

#RIDERSHIP AND OTP RELATIONSHIP FUNCTION

#'Ridership and On-Time Performance Relationship Function 
#' @description Displays the relationship between daily ridership and on-time
#' performance and compares the relationship across groupings of subway lines 
#' @param comparison method of subway lines grouping: "express_local", 
#' "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train."
#' @param ridrp data frame with monthly subway ridership by line 
#' (MTA_Subway_Customer_Journey_Focused_Metrics_Beginning_2015[...])
#' @param sch_trps data frame with scheduled subway trips (trips.txt)
#' @param sch_stps data frame with scheduled subway stop times (stop_times.txt)
#' @param stps data frame with subway stops (stops.txt)
#' @param act_trps_list list of data frames, each labeled "YYYY-MM-DD", 
#' with actual subway trips (subwaydatanyc_YYYY-MM-DD_trips.csv)
#' @param act_stps_list list of data frames, each labeled "YYYY-MM-DD", 
#' with actual subway stop times (subwaydatanyc_YYYY-MM-DD_stop_times.csv)
#' @return a plot displaying relationship for specified grouping 


ridership_otp_relationship <- function(comparison, ridrp, sch_trps, sch_stps, 
                                       stps, act_trps_list,act_stps_list) {
  
  #STOPS FOR DATA FOR MATCH_TRPS FUNCTION 
  
  #ensure real data is a list of two or more
  #data frame is a list so need second test to ensure not single data frame
  if (!is.list(act_stps_list) || is.data.frame(act_stps_list) ||
      !is.list(act_trps_list) || is.data.frame(act_trps_list) ||
      
      #length must also be also be two or more
      length(act_trps_list) < 2 || length(act_stps_list) < 2) {
    stop("act_stps_list and act_trps_list must be a list of data frames each 
          having at least two distinct days")
  }
  
  #confirm labels exist 
  labels_act_stps <- names(act_stps_list)
  labels_act_trps <- names(act_trps_list)
  
  if(is.null(labels_act_stps) || is.null(labels_act_trps)) {
    stop("act_stps_list and act_trps_list data frames must be labeled in
          exact YYYY-MM-DD format in quotes. Each date within each list
          must be distinct and match the dates in the exact order of the other
          list")
  }
  
  #confirm no duplicate titles 
  if(anyDuplicated(labels_act_stps) || anyDuplicated(labels_act_trps)) {
    stop("act_stps_list and act_trps_list data frames must be labeled in
          exact YYYY-MM-DD format in quotes. Each date within each list
          must be distinct and match the dates in the exact order of the other
          list")
  }
  
  #confirm dates match in exact order
  if(!identical(labels_act_stps, labels_act_trps)) {
    stop("act_stps_list and act_trps_list data frames must be labeled in
          exact YYYY-MM-DD format in quotes. Each date within each list
          must be distinct and match the dates in the exact order of the other
          list")
  }
  
  #confirm they are in YYYY-MM-DD format (only need to check 1 since identical)
  converted_format_act_stps <- as.Date(labels_act_stps, format = "%Y-%m-%d")
  
  proper_date_act_stps <- !is.na(converted_format_act_stps) & 
    format(converted_format_act_stps, format = "%Y-%m-%d") == labels_act_stps
  
  #create stop that checks through all labels 
  if(!all(proper_date_act_stps)) {
    stop("act_stps_list and act_trps_list data frames must be labeled in
          exact YYYY-MM-DD format in quotes")
  }
  
  
  #ensure correct columns for real data 
  required_col_act_trps <- c("trip_uid", "trip_id", "route_id", "direction_id",
                             "start_time","vehicle_id", "last_observed", 
                             "marked_past","num_updates", "num_schedule_changes", 
                             "num_schedule_rewrites")
  
  for (data_frame in act_trps_list) {
    if (!is.data.frame(data_frame) || !all(required_col_act_trps %in% 
                                           names(data_frame))
    ) {
      stop("act_trps_list elements are either not data frames or are missing 
            columns")
    }
  }
  
  #ensure act_stps is a list of data frames with the correct columns
  required_col_act_stps <- c("trip_uid", "stop_id", "track", "arrival_time",
                             "departure_time","last_observed", 
                             "marked_past")
  
  for (data_frame in act_stps_list) {
    if (!is.data.frame(data_frame) || !all(required_col_act_stps  
                                           %in% names(data_frame))) {
      stop("act_stps_list elements are either not data frames or are missing 
            columns")
    }
  }
  
  #ensure static gtfs has correct columns and are data frames
  required_col_sch_stps <- c("trip_id", "stop_id", "arrival_time",
                             "departure_time", "stop_sequence")
  
  if(!is.data.frame(sch_stps)) {
    stop("sch_stps must be a data frame")
  }
  
  if(!all(required_col_sch_stps %in% colnames(sch_stps))) {
    stop("scheduled stops data frame is missing required columns")
  }
  
  required_col_sch_trps <- c("trip_id", "route_id", "service_id",
                             "direction_id","shape_id","trip_headsign")
  if(!is.data.frame(sch_trps)) {
    stop("sch_trps must be a data frame")
  }
  
  if(!all(required_col_sch_trps %in% colnames(sch_trps))) {
    stop("scheduled trips data frame is missing required columns")
  }
  
  required_col_stps <- c("stop_id", "stop_name", "stop_lat",
                         "stop_lon","location_type","parent_station")
  if(!is.data.frame(stps)) {
    stop("stps must be a data frame")
  }
  
  if(!all(required_col_stps %in% colnames(stps))) {
    stop("stops data frame is missing required columns")
  }
  
  #STOPS FOR FUNCTION INPUT
  
  #if nothing inputted 
  if(missing(comparison)) {
    stop("Please provide a comparison option from one of the following:
          express_local, new_old_signals, a_b_division, share_isolated_track, 
          new_old_train. Ensure your text matches exactly and is in quotes.")
  }
  
  #if length is greater than one 
  if(length(comparison) > 1) {
    stop("Please provide a comparison option from one of the following:
          express_local, new_old_signals, a_b_division, share_isolated_track, 
          new_old_train. Ensure you only input ONE item in quotes.")
  }
  
  #if quoted text is incorrect
  #must adhere to specified options
  if(!comparison %in% c("express_local", "new_old_signals", "a_b_division",
                        "share_isolated_track", "new_old_train")) {
    stop("Please input one of the following:
          express_local, new_old_signals, a_b_division, share_isolated_track, 
          new_old_train. Ensure your text matches exactly and is in quotes.")
  }
  
  
  #STOPS FOR RIDRP DATA
  
  required_ridrp_cols <- c("month", "division", "line", "period",
                           "num_passengers", "additional.platform.time", 
                           "additional.train.time", "total_apt", "total_att", 
                           "over_five_mins", "over_five_mins_perc",
                           "customer.journey.time.performance")
  
  
  if(!is.data.frame(ridrp) || !all(required_ridrp_cols %in% colnames(ridrp))) {
    stop("ridrp must be a data frame with all required columns")
  }
  
  
  #RUN MATCH_TRPS AND ESTIMATE_OTP FUNCTIONS 
  
  #calculate estimated_otp 
  matched_list <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                             act_stps_list)
  
  estimated_otp <- estimate_otp(matched_list)
  
  
  #FILTER RIDERSHIP AND COMBINE WITH ESTIMATED OTP 
  
  ridrp <- ridrp |>
    filter(month == "2026-10-01", period == "peak") |>
    select(c(division,line,num_passengers)) |>
    #get rough daily count by dividing by 31 (number of days Oct 2026)
    #use parse_number to strip commas from character string and convert to numeric
    mutate(num_passengers = as.numeric(parse_number(num_passengers))/31)
  
  #join otp and ridership 
  otp_ridrp <- full_join(estimated_otp,ridrp, by=c("route_id" = "line"))
  
  #GROUPING #1: EXPRESS Vs. LOCAL (excluding shuttles)
  
  if(comparison == "express_local") {
    
    #assign express and local routes 
    exp_lcl <- otp_ridrp |>
      filter(!route_id %in% c("S 42nd", "S Fkln", "S Rock")) |>
      mutate(service = ifelse(
        route_id %in% c("2", "3", "4", "5", "A", "B", "D", "E", "F", "N", "Q"), 
        "express", "local"))
    
    
    #CREATE PLOT FOR LOCAL 
    
    p1 <- exp_lcl |>
      filter(service == "local") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "steelblue", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 30000, label.y = 0.964) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 0.98),
                      xlim= c(30000,190000))+
      labs(x = "Daily Ridership", 
           y = "Term. On-Time Perform.", 
           title = 
             "Local")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    #CREATE PLOT FOR EXPRESS 
    
    p2 <- exp_lcl |>
      filter(service == "express") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "seagreen", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 30000, label.y = 0.964) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set bounds both axis to align with p1
      coord_cartesian(ylim = c(0.50, 0.98),
                      xlim= c(30000,190000))+
      labs(x = "Daily Ridership", 
           y = NULL, 
           title = 
             "Express")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    
    #create combined result
    result_exp_lcl <- p1+p2 +
      plot_annotation(
        title = "NYC Subway Ridership v. On-Time Performance (October, 2026)",
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    
    return(result_exp_lcl)
    
  } 
  
  
  #GROUPING #2: NEW Vs. OLD SIGNALS (Including lines with partially new signals) 
  
  if(comparison == "new_old_signals") {
    
    old_new_sig <- otp_ridrp |>
      mutate(signal = ifelse(
        route_id %in% c("7", "L", "E", "F", "M", "R"), 
        "new", "old"))
    
    #CREATE PLOT FOR NEW SIGNAL
    
    p1 <- old_new_sig |>
      filter(signal == "new") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "goldenrod1", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 30000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(30000,190000))+
      labs(x = "Daily Ridership", 
           y = "Term. On-Time Perform.", 
           title = 
             "New Signals")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    
    #CREATE PLOT FOR OLD SIGNAL 
    p2 <- old_new_sig |>
      filter(signal == "old") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "darkorange2", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 5000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(500,190000))+
      labs(x = "Daily Ridership", 
           y = NULL, 
           title = 
             "Old Signals")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    #create combined result
    result_signal <- p1+p2 + 
      plot_annotation(
        title = "NYC Subway Ridership v. On-Time Performance (October, 2026)",
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    return(result_signal)
  }
  
  #GROUPING #3: A Division Vs. B Division
  
  if(comparison == "a_b_division") {
    
    a_b_div <- otp_ridrp |>
      mutate(division = ifelse(
        route_id %in% c("1", "2", "3", "4", "5", "6", "7", "S 42nd"), 
        "A", "B"))
    
    #CREATE PLOT FOR A DIVISION
    
    p1 <- a_b_div |>
      filter(division == "A") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "darkorchid4", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 27000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(22000,190000))+
      labs(x = "Daily Ridership", 
           y = "Term. On-Time Perform.", 
           title = 
             "A Division (IRT)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    
    #CREATE PLOT FOR B DIVISION
    p2 <- a_b_div |>
      filter(division == "B") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "firebrick3", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 3000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(2000,180000))+
      labs(x = "Daily Ridership", 
           y = NULL, 
           title = 
             "B Division (BMT & IND)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    #create combined result
    result_a_b <- p1+p2 + 
      plot_annotation(
        title = "NYC Subway Ridership v. On-Time Performance (October, 2026)",
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    
    return(result_a_b)
    
  }
  
  
  #GROUPING #4: New Vs. Old Trains
  #NOTE: New train is defined as New Technology Train 
  
  if(comparison == "new_old_train") {
    
    new_old_trn <- otp_ridrp |>
      mutate(train = ifelse(
        route_id %in% c("1", "3", "6", "S 42nd", "S Fkln",
                        "D", "N", "Q", "W"), "old", "new"))
    
    #CREATE PLOT FOR NEW TRAINS
    
    p1 <- new_old_trn |>
      filter(train == "new") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "sandybrown", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 1200, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(500,180000))+
      labs(x = "Daily Ridership", 
           y = "Term. On-Time Perform.", 
           title = 
             "New Trains (NTT)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    
    #CREATE PLOT FOR OLD TRAINS
    p2 <- new_old_trn |>
      filter(train == "old") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "lightseagreen", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 3000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(2000,195000))+
      labs(x = "Daily Ridership", 
           y = NULL, 
           title = 
             "Old Trains (Non-NTT)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    #create combined result
    result_new_old_train <- p1+p2 + 
      plot_annotation(
        title = "NYC Subway Ridership v. On-Time Performance (October, 2026)",
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    
    result_new_old_train
    
    return(result_new_old_train)
    
  }
  
  #GROUPING 5: Share Vs. Isolated Track (Routes that interline) 
  
  if(comparison == "share_isolated_track") {
    
    share_iso_trk <- otp_ridrp |>
      mutate(track = ifelse(
        route_id %in% c("1", "6", "7", "S 42nd", "S Fkln",
                        "L"), "isolated", "share"))
    
    #CREATE PLOT FOR ISOLATED TRAINS
    
    p1 <- share_iso_trk |>
      filter(track == "isolated") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "darkslateblue", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 1200, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(500,190000))+
      labs(x = "Daily Ridership", 
           y = "Term. On-Time Perform.", 
           title = 
             "Isolated Track (Non-Interlined)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    
    #CREATE PLOT FOR INTERLINED TRAINS
    p2 <- share_iso_trk |>
      filter(track == "share") |>
      ggplot(aes(x = num_passengers, y = term_otp))+
      geom_point(color = "olivedrab", size = 1.8)+
      #label line on each point
      geom_text(aes(label = route_id),
                #set to the top right corner of the 
                hjust = 0, vjust = 0,
                #move text further then bounds of point
                nudge_x = 1500,        
                nudge_y = 0.010,
                size = 3,
                color = "black",
                #remove if overlap
                check_overlap = TRUE)+
      #add cor. line (pearson)
      geom_smooth(method = "lm", color = "grey30",fill = "grey30", se = FALSE)+
      stat_cor(method = "pearson", label.x = 3000, label.y = 1.068) +
      #use scales function to add commas ridership labels 
      scale_x_continuous(breaks = c(50000,100000,150000),
                         labels = label_comma())+
      #convert OTP to percent
      scale_y_continuous(breaks = c(0.6,0.7,0.8,0.9),
                         labels = percent)+
      #set min and max for both axis to align with p2
      coord_cartesian(ylim = c(0.50, 1.08),
                      xlim= c(2000,180000))+
      labs(x = "Daily Ridership", 
           y = NULL, 
           title = 
             "Shared Track (Interlined)")+
      theme(plot.title = element_text(face = "bold", size = 10.5, hjust = 0.5))
    
    #create combined result
    result_shared_track <- p1+p2 + 
      plot_annotation(
        title = "NYC Subway Ridership v. On-Time Performance (October, 2026)",
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    
    return(result_shared_track)
    
  }
  
}