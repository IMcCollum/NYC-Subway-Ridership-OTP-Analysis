#Average Delay Function 

library(tidyverse)
library(lubridate)
library(hms)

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



#MATCH TRIPS FUNCTION  

#'Match Trips Function 
#' @description Matches scheduled subway trips to actual subway trips for two
#'or more days. 
#' @param sch_trps data frame with scheduled subway trips (trips.txt)
#' @param sch_stps data frame with scheduled subway stop times (stop_times.txt)
#' @param stps data frame with subway stops (stops.txt)
#' @param act_trps_list list of data frames, each labeled "YYYY-MM-DD", 
#' with actual subway trips (subwaydatanyc_YYYY-MM-DD_trips.csv)
#' @param act_stps_list list of data frames, each labeled "YYYY-MM-DD", 
#' with actual subway stop times (subwaydatanyc_YYYY-MM-DD_stop_times.csv)
#' @return a list with the following data frames: 
#' all_sbwy_trps (scheduled subway runs, NA = no match),
#' unmatched_by_line (summary of matched and unmatched runs by line across days), 
#' unmatched_by_day (summary of matched and unmatched runs by day)


match_trps <- function(sch_trps, sch_stps, stps, act_trps_list,
                       act_stps_list) {

#STOPS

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
    stop("act_trps_list elements are either not data frames or are 
          missing columns")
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

  #CREATE LISTS FOR LATER
  
  #create list to return all matched and unmatched trips later
  
  daily_unmatched_list <- NULL
  daily_joined_list <- NULL
  
  #create dates to be used to iterate through the list later 
  date <- names(act_stps_list)
  
  #CLEAN STATIC SUBWAY DATA 
  
  sch_trps <- sch_trps |>
    
    #convert to character
    lapply(as.character) |>
    as.data.frame() |>
    
    #filter to weekday trips only 
    filter(service_id == "Weekday")
  
  #remove columns to simplify stops table 
  stps <- stps |>
    
    #convert to character 
    lapply(as.character) |>
    as.data.frame() |>
    #remove columns
    select(-c(parent_station,location_type,stop_lat,stop_lon))
  
  sch_stps <- sch_stps |>
    
    #convert to character 
    lapply(as.character) |>
    as.data.frame() 
    
  #use inner_join to match scheduled stops to trips, thereby removing weekend 
  #and unplanned trips 
 sch_stps <- inner_join(sch_stps, sch_trps, by = "trip_id")
  
  #use inner_join to match stops, thus filtering out parent stations 
  sch_stps <-inner_join(sch_stps, stps, by = "stop_id")
  
  #clean combined data frame 
  
  sch_stps <- sch_stps |>
    #arrival and departure time are the same 
    select(-c(departure_time, service_id))
  
  #adjust time format and naming for later comparison with actual times
  sch_stps <- sch_stps |>
    #convert time to hms format 
    mutate(arrival_time = parse_hms(arrival_time)) |>
    rename(sch_arrival = arrival_time)
  
  #begin for loop which iterates through live gtfs data 
  for(i in 1:length(act_stps_list)) {
   
  act_trps <- act_trps_list[[i]] 
  act_stps <- act_stps_list[[i]]
  
  #CLEAN ACTUAL SUBWAY DATA 
  
  act_trps <- act_trps |>
    #convert to character 
    lapply(as.character) |>
    as.data.frame() |>
    #remove unnecessary rows 
    select(-c(last_observed, marked_past,vehicle_id,num_updates))
  
  act_stps <- act_stps |>
    #convert to character 
    lapply(as.character) |>
    as.data.frame() |>
    #remove unnecessary rows 
    select(-c(track, departure_time, marked_past,last_observed))
  
  #match trips to stops using uid 
  act_stps <- inner_join(act_trps,act_stps, by="trip_uid")
  
  #CLEAN COMBINED DATA  
  
  act_stps <- act_stps |>
    #convert Unix timestamp to EST 
    mutate(arrival_time = as.POSIXct(as.numeric(arrival_time), 
                                     origin = "1970-01-01", 
                                     tz = "America/New_York")) |>
    #convert POSIXct to H:M:S format to ease comparison with scheduled time
    mutate(arrival_time = as_hms(arrival_time)) 
  
  #remove unnecessary columns
  act_stps <- act_stps |> 
    select(-c(num_schedule_rewrites,
              num_schedule_changes,direction_id,start_time)) |>
    rename(act_arrival = arrival_time)
  
  
  #CREATE THRESHOLD FOR TIME DIFF AHEAD OF MERGE 
  #act_stps's trip_id can be shifted by a few minutes changing the trip_id and 
  #causing it not to match during left_join.To ensure these trips don't get 
  #erased allow for trip_id matching for trips within specified time for 
  #low-frequency lines only. 
  
  # define high-frequency lines and ensure threshold is 1min for them below 
  high_frequency <- c("L", "7","7X", "1", "6", "6X","GS")
  
  #use inner_join to match each act trip to all scheduled trips for particular 
  #route and direction, then filter down to threshold difference 
  matched_trps <- act_trps |>
    
    #use inner-join to pair each actual trip to every scheduled trip
    inner_join(sch_trps, by = c("route_id", "direction_id"), 
               relationship = "many-to-many") |>
    
    #extract the departure time from the trip_ids
    mutate(act_origin_time = as.numeric(str_extract(trip_id.x, "\\d{6}(?=_)")),
           sch_origin_time = as.numeric(str_extract(trip_id.y, "\\d{6}(?=_)")),
           
           #use abs to calculate difference (allow for before and after)
           diff_origin_time = abs(act_origin_time - sch_origin_time),
           
           #set maximum difference to 3min (measured in hundredths of a min) 
           #for low frequency and 1min for high frequency 
           max_diff = if_else(route_id %in% high_frequency, 100, 300)) |>
    
    #limit trips included in final otp calculation to those below threshold above
    filter(diff_origin_time <= max_diff) |>
    
    #identify the closest sch trip match for each act trip, drop all other trips
    group_by(route_id, trip_id.x) |>
    slice_min(diff_origin_time, n = 1, with_ties = FALSE) |>
    ungroup() |>
    
    #however, this could mean multiple actual trips (trip_id.x) matching with 
    #same sch trip (trip_id.y). Must ensure a 1:1 match with no duplicates.
    
    #limit each sch trip (trip_id.y) to one act trip (trip_id.x). Slice min 
    #keeps the closer one and then drop the further one
    group_by(route_id, trip_id.y) |>
    slice_min(diff_origin_time, n = 1, with_ties = FALSE) |>
    ungroup() |>
    
    #these dropped trains are likely put-in trains (trains added to schedule),
    #as it doesn't closely align to scheduled runs 
    
    #reassemble data frame 
    select(route_id, act_trip_id = trip_id.x, sch_trip_id = trip_id.y) |>
    
    #rename to allow for easier merging later 
    rename(trip_id = act_trip_id)
  
  
  #USE CLEANED TRIP DATA TO UPDATE STOP DATA 
  
  act_stps <- act_stps |>
    #user inner_join to match cleaned trips to stops, removing trips with no 
    #match (these are in-fill trips, unscheduled, or duplicates dropped above). 
    inner_join(matched_trps, by = c("trip_id","route_id")) 
  
  #this may lead to some trip_ids have multiple uids (trips)
  
  #filter these duplicates by keeping irregular time stamp trips (act trip) and 
  #removing even, 00:00:00/00:00:30, time stamp trips (sch trips 
  #unnecessarily inserted)
  
  #create new column that determines if station has uneven arrival or not
  act_stps <- act_stps |>
    mutate(uneven_arr = !is.na(act_arrival) & 
             !(second(act_arrival) %in% c(30, 0))) |>
    group_by(route_id, sch_trip_id, trip_uid) |>
    
    #calculate number of uneven arrival times for a given trip
    mutate(trip_uneven_count = sum(uneven_arr)) |>
    group_by(route_id, sch_trip_id, stop_id) |>
    
    #create tie-breaking scheme, first by uneven_count, then uneven arrival time,
    #then pick earlier time if still tied 
    arrange(desc(trip_uneven_count), desc(uneven_arr), act_arrival, 
            
            #ensure the group_by created above is honored
            .by_group = TRUE) |>
    
    #take the best trip
    slice(1) |>
    ungroup() |>
    
    #remove added columns
    select(-uneven_arr, -trip_uneven_count)
  
  #MERGE ACTUAL & SCHEDULED DATA 
  
  #note: extra trips added because of delay, outside of above threshold
  # are not included in this calculation. These are considered in-fill trips.  
  
  sbwy_stps <- left_join(sch_stps, act_stps, by=c("route_id",
                                                  "trip_id" = "sch_trip_id",
                                                  "stop_id"), 
                         relationship = "one-to-one")
  
  #CLEAN MATCHED TRIPS 
  
   #reorder columns
  sbwy_stps <- sbwy_stps |>
    select(trip_id,route_id,shape_id,
           direction_id,trip_headsign,
           stop_sequence,stop_id,stop_name,sch_arrival,
           act_arrival) |>
    
    #calculate scheduled start time 
    group_by(route_id, trip_id) |>
    
    #gets rid of station stops after 24:00:00
    filter(!is.na(sch_arrival)) |>
    mutate(sch_start_time = as_hms(min(sch_arrival, na.rm = TRUE))) |>
    ungroup() |>
  
    #filter data to 6am to 8pm to minimize planned service changes during off 
    #peak hours 
    filter(sch_start_time >= as_hms("06:00:00"),
         sch_start_time <= as_hms("20:00:00")) |>
    
    #add column that includes service date from inputted act_stps list
    mutate(date = date[i])
  
  #CALCULATE PERCENTAGE OF MATCHED TRIPS 
  
    unmatched_daily <- sbwy_stps |>
    group_by(date, route_id, trip_id) |>
    #identify trips where all act_arrivals are NA (unmatched)
    summarize(is_unmatched = all(is.na(act_arrival)),.groups="drop") |>
    group_by(date, route_id) |>
    #add columns for total, matched, and unmatched trips 
    summarize(total_scheduled_trips = n(), 
              matched_trips = sum(!is_unmatched),
              unmatched_trips = sum(is_unmatched),
              #add ratios 
              ratio_matched = round((sum(!is_unmatched) / 
                                       total_scheduled_trips), digits = 3),
              ratio_unmatched = round((sum(is_unmatched) / 
                                         total_scheduled_trips), digits = 3)) |>
    ungroup() 
    
    #store all of the values in growing list
    
    daily_unmatched_list <- rbind(unmatched_daily, daily_unmatched_list)
    daily_joined_list <- rbind(sbwy_stps, daily_joined_list)
   
  }
  
  #RETURN LIST 
  
  #create a full list 
  total_unmatched_byline <- daily_unmatched_list |>
    group_by(route_id) |>
    summarize(
      
      #create summary across all days, distill earlier calculations to one table
      total_scheduled_trips = sum(total_scheduled_trips),
      matched_trips = sum(matched_trips),
      unmatched_trips = sum(unmatched_trips),
      ratio_matched = round((sum(matched_trips) / 
                               total_scheduled_trips), digits = 3),
      ratio_unmatched = round((sum(unmatched_trips) / 
                                 total_scheduled_trips), digits = 3),
      .groups = "drop") |>
    #arrange so line with greatest is at the top
    arrange(desc(ratio_unmatched)
            )

return(list(
  all_sbwy_trps = daily_joined_list,
  unmatched_by_line = total_unmatched_byline, 
  unmatched_by_day = daily_unmatched_list
))

}


#ESTIMATE ON-TIME PERFORMANCE FUNCTION

#'Estimate On-time Performance Function 
#' @description Calculates the average on-time performance of subway lines 
#' across multiple days. 
#' @param matched_list the output list of the match trips function 
#' @return a data frame with all subway lines and average on-time performance
#' across multiple days 


estimate_otp <- function(matched_list) {
  
#STOPS
  
  required_col <- c("trip_id", "route_id", "shape_id","direction_id", 
                        "trip_headsign", "stop_sequence","stop_id",
                        "stop_name","sch_arrival","act_arrival",
                        "sch_start_time", "date")

  if (!is.list(matched_list) ||
      #check that all_sbwy_trps in list
      !("all_sbwy_trps" %in% names(matched_list)) ||
      #ensure it's a data frame 
      !is.data.frame(matched_list$all_sbwy_trps) ||
      #ensure all_sbwy_trps has all required columns
      !all(required_col %in% colnames(matched_list$all_sbwy_trps))) {
    stop("Please input the output list of the matched_trps() function.")
  } 
  
  
#CALCULATE TERMINAL ON-TIME PERFORMANCE PER LINE
  
all_sbwy_trps <- matched_list$all_sbwy_trps 

trp_otp <- all_sbwy_trps |>    
    #convert stop sequence character to numeric 
    mutate(stop_sequence = as.numeric(stop_sequence)) |>
    
    #arrange by date, route_id, trip_id, and stop_sequence to ensure pull 
    #terminal station later
    arrange(date, route_id, trip_id, stop_sequence) |>
    select(-sch_start_time,-stop_id) |>
    
    #calculate difference in time 
    mutate(diff_arrival = as.numeric(act_arrival - sch_arrival, 
                                     units = "secs")) |>
    
    #isolate the each trip's terminal station arrival time difference 
    group_by(date,route_id,trip_headsign,trip_id) |>
    summarize(term_diff_arrival = last(diff_arrival),.groups = "drop") 
  
  #calculate on-time performance 
  
  trp_otp <- trp_otp |>
    
    #aligned with the MTA's definition that only trains which didn't make 
    #scheduled run (term_diff_arrival = NA) or late by 5min (300sec) are delayed. 
    #Early trains aren't delayed.
    mutate(status = case_when(term_diff_arrival > 300 ~ "delayed",
                              is.na(term_diff_arrival) ~ "delayed",
                              .default = "on-time")) 
  
  #create table for line otp
  line_otp <- trp_otp |>
    #change names to align with ridership data set to be compared to later 
    mutate(route_id = case_when(route_id %in% c("6", "6X") ~ "6",
                                route_id %in% c("7", "7X") ~ "7",
                                route_id %in% c("F", "FX") ~ "F",
                                route_id == "FS" ~ "S Fkln",
                                route_id == "H" ~ "S Rock",
                                route_id == "GS" ~ "S 42nd",
                                route_id %in% c("J", "Z") ~ "JZ",
                                .default = route_id)) |>
    #filter out SI because not connected to NYC Subway System 
    filter(route_id != "SI") |>
    #calculate OTP for each day
    group_by(date, route_id)|>
    summarize(term_otp = sum(status=="on-time")/n(), .groups = "drop")
    
  #calculate final OTP by average for all days
  estimated_otp <- line_otp |>
    group_by(route_id)|>
    summarize(term_otp = mean(term_otp), .groups = "drop")
  
  estimated_otp <- data.frame(estimated_otp)
  
  return(estimated_otp)
  
}
  
