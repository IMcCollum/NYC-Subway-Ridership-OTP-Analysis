#LOAD LIBRARIES 
library(tidyverse)
library(lubridate)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)

#LOAD SUBWAY DATA 10/19/26 - 10/23/26

#use colClasses to ensure all columns are character class 
sch_trps <- read.csv ("data/trips.txt", colClasses = "character")
sch_stps <- read.csv("data/stop_times.txt", colClasses = "character")
stps <- read.csv("data/stops.txt",colClasses = "character")

#October trips 
act_stps_list <- list (
  "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_stop_times.csv", colClasses = "character"),
  "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_stop_times.csv", colClasses = "character"),
  "2026-10-21" = read.csv("data/subwaydatanyc_2026-10-21_stop_times.csv", colClasses = "character"),
  "2026-10-22" = read.csv("data/subwaydatanyc_2026-10-22_stop_times.csv", colClasses = "character"),
  "2026-10-23" = read.csv("data/subwaydatanyc_2026-10-23_stop_times.csv", colClasses = "character")
)


act_trps_list <- list (
  "2026-10-19" = read.csv("data/subwaydatanyc_2026-10-19_trips.csv", colClasses = "character"),
  "2026-10-20" = read.csv("data/subwaydatanyc_2026-10-20_trips.csv", colClasses = "character"),
  "2026-10-21" = read.csv("data/subwaydatanyc_2026-10-21_trips.csv", colClasses = "character"),
  "2026-10-22" = read.csv("data/subwaydatanyc_2026-10-22_trips.csv", colClasses = "character"),
  "2026-10-23" = read.csv("data/subwaydatanyc_2026-10-23_trips.csv", colClasses = "character")
)

#LOAD RIDERSHIP DATA 

ridrp <- read.csv("data/MTA_Subway_Customer_Journey-Focused_Metrics__Beginning_2015_20261209.csv", colClasses = "character")

#LOAD FUNCTIONS 
source("Calc_visualize_functions.R")
source("Data_clean_function.R")

#MATCH TRIPS 

matched_list <- match_trps(sch_trps, sch_stps, stps, act_trps_list,
            act_stps_list)


#CALCULATE OTP 

estimated_otp <- estimate_otp(matched_list)


#CREATE PLOTS SHOWING RIDERSHIP & OTP RELATIONSHIP 


#create all comparisons and save to results in github
express_local <- ridership_otp_relationship("express_local", estimated_otp, 
                                            ridrp, "2026-10-01")
ggsave(file.path("results", "express_local.png"), express_local,
       width = 9, height = 5, dpi = 300, bg = "white")
 
new_old_signals <- ridership_otp_relationship("new_old_signals", estimated_otp, 
                                              ridrp, "2026-10-01")
ggsave(file.path("results", "new_old_signals.png"), new_old_signals,
       width = 9, height = 5, dpi = 300, bg = "white")

a_b_division <- ridership_otp_relationship("a_b_division", estimated_otp, 
                                              ridrp, "2026-10-01")
ggsave(file.path("results", "a_b_division.png"), a_b_division,
       width = 9, height = 5, dpi = 300, bg = "white")

share_isolated_track <- ridership_otp_relationship("share_isolated_track", 
                                                   estimated_otp, ridrp, 
                                                   "2026-10-01")
ggsave(file.path("results", "share_isolated_track.png"), share_isolated_track,
       width = 9, height = 5, dpi = 300, bg = "white")

new_old_train <- ridership_otp_relationship("new_old_train", 
                                             estimated_otp, ridrp, 
                                            "2026-10-01")
ggsave(file.path("results", "new_old_train.png"), new_old_train,
       width = 9, height = 5, dpi = 300, bg = "white")


