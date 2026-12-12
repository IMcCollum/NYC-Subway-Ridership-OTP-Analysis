<<<<<<< Updated upstream
#load libraries 

library(tidyverse)
library(lubridate)
library(testthat)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)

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
=======
#LOAD LIBRARIES 
>>>>>>> Stashed changes

library(tidyverse)
library(lubridate)
library(hms)
library(patchwork)
library(scales)
library(ggpubr)
