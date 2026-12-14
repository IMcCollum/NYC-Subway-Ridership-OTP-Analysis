#LOAD LIBRARIES 
library(tidyverse)
library(lubridate)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)
library(testthat)

#LOAD FUNCTIONS 
source("Calc_visualize_functions.R")
source("Data_clean_function.R")

#LOAD SUBWAY DATA 10/19/26 - 10/20/26

#use colClasses to ensure all columns are character class 
sch_trps <- read.csv ("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/trips.txt", colClasses = "character")
sch_stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stop_times.txt", colClasses = "character")
stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stops.txt",colClasses = "character")

#October trips 
act_stps_list <- list (
  "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"),
  "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_stop_times.csv", colClasses = "character"))


act_trps_list <- list (
  "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"),
  "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_trips.csv", colClasses = "character"))

ridrp <- read.csv('/Users/ianzmccollum/Desktop/STAT1560 Final Project/ridership_data/MTA_Subway_Customer_Journey-Focused_Metrics__Beginning_2015_20261209.csv', colClasses = "character")

#Calculate matched trips for 2026-10-19 and 2026-10-20 

matched_trps_19_20 <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                                 act_stps_list)

#MATCH TRIP FUNCTION TESTS

#TEST #1: Ensure match_trps rejects live subway data that isn't a list of two or 
#more days 

test_that("match_trps rejects live subway data that isn't a list of two 
          or more days", {
  
  #create single day lists
  act_trps_list_19 <- list (
    "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"))
  act_stps_list_19 <- list (
    "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"))
  
  #create single day data frames
  act_trps_data_frame_19 <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character")
  act_stps_data_frame_19 <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character")
  
  #ensure rejection 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_19, 
                          ct_stps_list_19))
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_data_frame_19,
                          act_trps_data_frame_19))
})


#TEST #2: Ensure match_trps rejects unlabeled, duplicated, mismatched, or 
#improperly formatted live subway data 

test_that("match_trps rejects unlabeled live subway data", {
  
  #create unlabeled lists
  act_stps_list_unlabeled <- list (read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"), 
                         read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_stop_times.csv", colClasses = "character"))
  
  
  act_trps_list_unlabeled <- list (read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"),
                         read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_trips.csv", colClasses = "character"))
  
  #create duplicated dates 
  
  act_stps_list <- list (
    "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"),
    "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_stop_times.csv", colClasses = "character"))
  
  
  act_trps_list <- list (
    "2026-10-19" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:19/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"),
    "2026-10-20" = read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_live_subway/10:20/subwaydatanyc_2026-10-20_trips.csv", colClasses = "character"))
  
  act_stps_list_dup <- 
 
  
   #ensure rejection
  expect_error(match_trps(sch_trps, sch_stps, stps, act_stps_list_unlabeled,
                          act_trps_list_unlabeled))
  
  
})


#TEST #: ensure every date has exact number of scheduled trips 

test_that("every date has exact same number of scheduled stops", {

  oct_19_stps <- matched_trps_19_20$all_sbwy_trps |>
    filter(date == "2026-10-19")
  oct_20_stps <- matched_trps_19_20$all_sbwy_trps |>
    filter(date == "2026-10-20")
  
  #ensure scheduled trips for both days are the same 
  expect_equal(nrow(oct_19_stps), nrow(oct_20_stps))
})

#TEST #: Ensure that matched and unmatched trips for each line add up to total
#for unmatched_by_line

test_that("matched and unmatched trips for each line add up to total for 
          unmatched_by_line", {
  matched_unmatched <- matched_trps_19_20$unmatched_by_line$unmatched_trips + 
    matched_trps_19_20$unmatched_by_line$matched_trips
  total <- matched_trps_19_20$unmatched_by_line$total_scheduled_trips
  
  #ensure unmatched and unmatched add to total 
  expect_equal(total, matched_unmatched)
})


#TEST #: Ensure that matched and unmatched trips for each line add up to total
#for every day in unmatched_by_day

test_that("matched and unmatched trips for each line add up to total for 
          every day in unmatched_by_day", {
            
            #calculate matched and unmatched trips for each day
            unmatched_by_day_oct_19 <- matched_trps_19_20$unmatched_by_day |>
              filter(date == "2026-10-19")
            unmatched_by_day_oct_20 <- matched_trps_19_20$unmatched_by_day |>
              filter(date == "2026-10-20")
            
            #add unmatched and matched together for each day 
            oct_20_matched_unmatched <- unmatched_by_day_oct_20$matched_trips + 
             unmatched_by_day_oct_20$unmatched_trips
            
            oct_19_matched_unmatched <- unmatched_by_day_oct_19$matched_trips + 
              unmatched_by_day_oct_19$unmatched_trips
            
            #ensure matched and unmatched add to total for each day 
            expect_equal(oct_20_matched_unmatched, 
                         unmatched_by_day_oct_20$total_scheduled_trips) 
            expect_equal(oct_19_matched_unmatched, 
                           unmatched_by_day_oct_19$total_scheduled_trips)
})


#ESTIMATE ON-TIME PERFORMANCE FUNCTION TESTS 

#TEST #1: ensure intended number of unique subway lines are recorded 

test_that("intended number of unique subway lines are recorded", {
  
  #run match_trps function (above) and calculate number of unique subway lines
  all_sbwy_lines <- length(unique(matched_trps_19_20$all_sbwy_trps$route_id))
  
  #run estimate_otp function and calculate number of unique subway lines
  otp_by_line <- estimate_otp(matched_trps_19_20)
  filtered_sbwy_lines <- length(unique(otp_by_line$route_id))
  
  #ensure number of unique subway lines before filtering is five less then after
  expect_equal(all_sbwy_lines, filtered_sbwy_lines + 5)

})


#TEST #2: ensure daily otp averages work properly 

test_that("daily otp averages work as intended", {
  
  #run estimate_otp function using output from match_trps function       
  multi_day_otp <- estimate_otp(matched_trps_19_20) 
  
  #divide up matched stops by date (need to be list to pass through estimate
  #otp stops)
  oct_19_stps <- list(all_sbwy_trps = matched_trps_19_20$all_sbwy_trps |> 
    filter(date == "2026-10-19"))
  
  oct_20_stps <- list(all_sbwy_trps = matched_trps_19_20$all_sbwy_trps |>
    filter(date == "2026-10-20"))
  
  #rerun estimate_otp function which individual dates 
  otp_oct_19 <- estimate_otp(oct_19_stps)
  otp_oct_20 <- estimate_otp(oct_20_stps)
  
  #verify two day average by comparing manually calculated to function 
  #calculated
  expected_avg <- (otp_oct_19$term_otp + otp_oct_20$term_otp) / 2
  expect_equal(expected_avg, multi_day_otp$term_otp)

})


#RIDERSHIP AND OTP RELATIONSHIP FUNCTION TESTS 

#TEST #1: ensure that this function returns a plot for each comparison input

test_that("function runs for every single comparison input", {
  
  #list all five comparison options 
  comparison <- c("express_local", "new_old_signals", "a_b_division",
                     "share_isolated_track", "new_old_train")
  
  #create estimated_otp 
  estimated_otp <- estimate_otp(matched_trps_19_20)
  
  #initialize plot
  plot <- list() 
  
  for(i in comparison) {
  
  #iterate through comparison and add to plot   
  plot[[i]] <- ridership_otp_relationship(i, estimated_otp, ridrp)
  }
  
  #ensure all five plots are created 
  expect_length(plot, 5)
  
})
