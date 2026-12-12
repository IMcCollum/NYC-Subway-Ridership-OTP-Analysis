<<<<<<< Updated upstream
#LOAD LIBRARIES 

=======
#LOAD LIBRARIES  
>>>>>>> Stashed changes
library(tidyverse)
library(lubridate)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)
library(testthat)

#LOAD FUNCTIONS 
source("On-Time Performance (OTP).R")
<<<<<<< Updated upstream
=======
source("Ridership_OTP.R")
>>>>>>> Stashed changes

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

#MATCH TRIP FUNCTION TESTS

#TEST #1: ensure every date has exact number of scheduled trips 

test_that("every date has exact same number of scheduled stops", {
  matched_trps <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                           act_stps_list)
  oct_19_stps <- matched_trps$all_sbwy_trps |>
    filter(date == "2026-10-19")
  oct_20_stps <- matched_trps$all_sbwy_trps |>
    filter(date == "2026-10-20")
  
  #ensure scheduled trips for both days are the same 
  expect_equal(nrow(oct_19_stps), nrow(oct_20_stps))
})

#TEST #2: Ensure that matched and unmatched trips for each line add up to total
#for unmatched_by_line

test_that("matched and unmatched trips for each line add up to total for 
          unmatched_by_line", {
  matched_trps <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                             act_stps_list)
  matched_unmatched <- matched_trps$unmatched_by_line$unmatched_trips + 
    matched_trps$unmatched_by_line$matched_trips
  total <- matched_trps$unmatched_by_line$total_scheduled_trips
  
  #ensure unmatched and unmatched add to total 
  expect_equal(total, matched_unmatched)
})


#TEST #3: Ensure that matched and unmatched trips for each line add up to total
#for every day in unmatched_by_day

test_that("matched and unmatched trips for each line add up to total for 
          every day in unmatched_by_day", {
            
            #calculate matched and unmatched trips for each day
            matched_trps <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                                       act_stps_list)
            unmatched_by_day_oct_19 <- matched_trps$unmatched_by_day |>
              filter(date == "2026-10-19")
            unmatched_by_day_oct_20 <- matched_trps$unmatched_by_day |>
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


#ESTIMATE ON-TIME PERFORMANCE FUNCTION TESTS (utilizes match_trps so tests
#above also apply)

#USE DATA ABOVE FOR TESTS 

#TEST #1: ensure intended number of unique subway lines are recorded 

test_that("intended number of unique subway lines are recorded", {
  
  #run match_trps function and calculate number of unique subway lines
  matched_list <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                              act_stps_list)
  all_sbwy_lines <- length(unique(matched_list$all_sbwy_trps$route_id))
  
  #run estimate_otp function and calculate number of unique subway lines
  otp_by_line <- estimate_otp(matched_list)
  filtered_sbwy_lines <- length(unique(otp_by_line$route_id))
  
  #ensure number of unique subway lines before filtering is five less then after
  expect_equal(all_sbwy_lines, filtered_sbwy_lines + 5)

})


#TEST #2: ensure daily otp averages work properly 

test_that("daily otp averages work as intended", {
  
  #run match_trps function           
  matched_trps <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
                                       act_stps_list)
  #run estimate_otp function using output from match_trps function       
  multi_day_otp <- estimate_otp(matched_trps) 
  
  #divide up matched stops by date (need to be list to pass through estimate
  #otp stops)
  oct_19_stps <- list(all_sbwy_trps = matched_trps$all_sbwy_trps |> 
    filter(date == "2026-10-19"))
  
  oct_20_stps <- list(all_sbwy_trps = matched_trps$all_sbwy_trps |>
    filter(date == "2026-10-20"))
  
  #rerun estimate_otp function which individual dates 
  otp_oct_19 <- estimate_otp(oct_19_stps)
  otp_oct_20 <- estimate_otp(oct_20_stps)
  
  #verify two day average by comparing manually calculated to function 
  #calculated
  expected_avg <- (otp_oct_19$term_otp + otp_oct_20$term_otp) / 2
  expect_equal(expected_avg, multi_day_otp$term_otp)

})


#RIDERSHIP AND OTP RELATIONSHIP FUNCTION TESTS (utilizes match_trp and estimate
#otp so tests above also apply)

#LOAD DATA AND USE DATA ABOVE 

ridrp <- read.csv('/Users/ianzmccollum/Desktop/STAT1560 Final Project/ridership_data/MTA_Subway_Customer_Journey-Focused_Metrics__Beginning_2015_20261209.csv', colClasses = "character")

#TEST #1: ensure that this function returns a plot for each comparison input

test_that("function runs for every single comparison input", {
  
  #list all five comparison options 
  comparison <- c("express_local", "new_old_signals", "a_b_division",
                     "share_isolated_track", "new_old_train")
  
  #create estimated_otp 
   matched_list <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
             act_stps_list)
   
   estimated_otp <- estimate_otp(matched_list)
  
  #initialize plot
  plot <- list() 
  
  for(i in comparison) {
  
  #iterate through comparison and add to plot   
  plot[[i]] <- ridership_otp_relationship(i, estimated_otp, ridrp)
  }
  
  #ensure all five plots are created 
  expect_length(plot, 5)
  
})

