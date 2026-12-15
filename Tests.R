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
sch_trps <- read.csv ("data/trips.txt", colClasses = "character")
sch_stps <- read.csv("data/stop_times.txt", colClasses = "character")
stps <- read.csv("data/stops.txt",colClasses = "character")

#October trips 
act_stps_list <- list (
  "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                          colClasses = "character"),
  "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                          colClasses = "character"))


act_trps_list <- list (
  "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                          colClasses = "character"),
  "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                          colClasses = "character"))

ridrp <- read.csv("data/MTA_Subway_Customer_Journey-Focused_Metrics__Beginning_2015_20261209.csv", 
                  colClasses = "character")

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
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"))
  act_stps_list_19 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"))
  
  #create single day data frames
  act_trps_data_frame_19 <- read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                                     colClasses = "character")
  act_stps_data_frame_19 <- read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                                     colClasses = "character")
  
  #ensure rejection 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_19, 
                          act_stps_list_19))
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_data_frame_19,
                          act_stps_data_frame_19))
})


#TEST #2: Ensure match_trps rejects unlabeled live subway data 

test_that("match_trps rejects unlabeled live subway data", {
  
  #create unlabeled lists
  act_stps_list_unlabeled <- list (read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                                            colClasses = "character"), 
                                   read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                                            colClasses = "character"))
  act_trps_list_unlabeled <- list (read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                                            colClasses = "character"),
                                   read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                                            colClasses = "character"))
  
  #ensure rejection of unlabeled list 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_unlabeled, 
                          act_stps_list_unlabeled))
  
})

#TEST #3: Ensure match_trps rejects incorrectly labeled lists (mismatch between
#date and imported file)

test_that("match_trps rejects incorrectly labeled lists", {
  
  #create incorrectly labeled dates (2026-10-19 doesn't match file 
  #in act_stps_list)
  act_stps_list_incor1 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                            colClasses = "character"))
  
  act_trps_list_incor1 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                            colClasses = "character"))
  
  #create incorrectly labeled dates (2026-10-19 doesn't match file 
  #in act_trps_list)
  act_stps_list_incor2 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                            colClasses = "character"))
  
  act_trps_list_incor2 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                            colClasses = "character"))
  
  #incorrect label 
  #act_stps_list label incorrect
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_incor1,
                          act_stps_list_incor1))
  #act_trps_list label incorrect 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_incor2,
                          act_stps_list_incor2))
})


#TEST #4: Ensure that match_trps rejects improper formatting of date labels


test_that("match_trps rejects improper formatting of live subway data date 
          labels", { 
            
  #create improperly formatted date labels on both lists
  act_stps_list_form <- list (
    "26-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                          colClasses = "character"),
    "Oct.19, 2026" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                              colClasses = "character"))
  act_trps_list_form <- list (
    "10-19-2026" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"),
    "10/20/26" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                          colClasses = "character"))
  #ensure rejection for improper format (Not YYYY-MM-DD)
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_form,
                          act_stps_list_form))
})


#TEST #5: Ensure match_trps rejects duplicated live subway dates

test_that("match_trps rejects duplicate live subway data labels", {
  
  #create duplicated dates on both lists
  act_stps_list_dup <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"),
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"))
  
  
  act_trps_list_dup <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"),
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"))
 
  #create duplicate dates on one list (caught by exact order stop)
  act_stps_list_dup1 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"),
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"))
  act_trps_list_dup1 <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                            colClasses = "character"))

  
  #ensure rejection for duplicate date on both lists
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_dup,
                          act_stps_list_dup))
  
  #ensure rejection for duplicate date on one list (caught by exact order stop)
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_dup1,
                          act_stps_list_dup1))
  
})

#TEST #6: Ensure match_trps rejects mismatched live subway dates 

test_that("match_trps rejects mismatched live subway dates", {
  
  #create mismatched order list 
  act_stps_list_mism <- list (
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", 
                            colClasses = "character"),
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", 
                            colClasses = "character"))
  
  act_trps_list_mism <- list (
    "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", 
                            colClasses = "character"),
    "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", 
                            colClasses = "character"))
  
  
  
  #mismatched order (same days, wrong order)
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list_mism, 
                          act_stps_list_mism))
  
})


#TEST #7 Ensure match_trps rejects live subway data that aren't data frames 

test_that("match_trps rejects non-dataframe inputs to act_stps_list", {
  
  #create non dataframe for act_stps_list
  act_stps_list[["2026-10-20"]] <- c(1,6,9,34) 
  
  #ensure function stops if act_stps_list has non-dataframe
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))
  
})

test_that("match_trps rejects non-dataframe inputs to act_trps_list", {
  
  #create non dataframe for act_strps_list
  act_trps_list[["2026-10-20"]] <- c(7,2,0,10)  
  
  #ensure function stops if act_trps_list has non-dataframe
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))
  
})

#TEST #8: Ensure that match_trps rejects live subway data frames with improper 
#columns 

test_that("match_trps rejects live subway data if act_stps_list data frames 
          are missing column(s)", {
  
  #create wrong column in act_stps_list
  act_stps_list[["2026-10-20"]] <- act_stps_list[["2026-10-20"]] |>
  select(-arrival_time)
  
  #ensure function stops for act_stps_list missing column
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))

})

test_that("match_trps rejects live subway data if act_trps_list data frames 
          are missing column(s)", {
            
  #create wrong column in act_trps_list
  act_trps_list[["2026-10-20"]] <- act_trps_list[["2026-10-20"]] |>
    select(-route_id)
            
  #ensure function stops for act_trps_list missing column
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                                    act_stps_list))
            
})

#TEST #9: ensure that match_trps rejects static subway data if isn't a dataframe

test_that("match_trps rejects non-dataframe sch_stps", {
  
  #create non-dataframe 
  sch_stps <- c(1,2,3,4,5)
  
  #ensure function stops for non dataframe sch_stps 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))
})


test_that("match_trps rejects non-dataframe sch_trps", {
  
  #create non-dataframe 
  sch_trps <- c(1,2,3,4,5)
  
  #ensure function stops for non dataframe sch_stps 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))
})

test_that("match_trps rejects non-dataframe stps", {
  
  #create non-dataframe 
  stps <- c(1,2,3,4,5)
  
  #ensure function stops for non dataframe stps 
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                          act_stps_list))
})


#TEST #10: Ensure that match_trps rejects static subway data if missing columns

test_that("match_trps rejects static subway data if sch_stps is missing 
          column(s)", {
            
  #create wrong column in sch_stps
  sch_stps <- sch_stps |>
    select(-c(trip_id, arrival_time))
            
  #ensure function stops for sch_stps missing column
  expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                                    act_stps_list))
            
})

test_that("match_trps rejects static subway data if sch_trps is missing 
          column(s)", {
            
            #create wrong column in sch_trps
            sch_trps <- sch_trps |>
              select(-service_id)
            
            #ensure function stops for act_trps missing column
            expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                                    act_stps_list))
            
          })


test_that("match_trps rejects static subway data if stps is missing column(s)",{
            
            #create wrong column in stps
            stps<- stps |>
              select(-stop_id)
            
            #ensure function stops for stps missing column
            expect_error(match_trps(sch_trps, sch_stps, stps, act_trps_list, 
                                    act_stps_list))
            
          })



#TEST #11: ensure every date has exact number of scheduled trips 

test_that("every date has exact same number of scheduled stops", {

  oct_19_stps <- matched_trps_19_20$all_sbwy_trps |>
    filter(date == "2026-10-19")
  oct_20_stps <- matched_trps_19_20$all_sbwy_trps |>
    filter(date == "2026-10-20")
  
  #ensure scheduled trips for both days are the same 
  expect_equal(nrow(oct_19_stps), nrow(oct_20_stps))
})

#TEST #12: Ensure that matched and unmatched trips for each line add up to total
#for unmatched_by_line

test_that("matched and unmatched trips for each line add up to total for 
          unmatched_by_line", {
  matched_unmatched <- matched_trps_19_20$unmatched_by_line$unmatched_trips + 
    matched_trps_19_20$unmatched_by_line$matched_trips
  total <- matched_trps_19_20$unmatched_by_line$total_scheduled_trips
  
  #ensure unmatched and unmatched add to total 
  expect_equal(total, matched_unmatched)
})


#TEST #13: Ensure that matched and unmatched trips for each line add up to total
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
