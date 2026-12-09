#Average Delay Function 

library(tidyverse)
library(lubridate)
library(testthat)
library(hms)

#LOAD STATIC SUBWAY DATA 

#use colClasses to ensure all columns are character class 
sch_trps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/trips.txt", colClasses = "character")

sch_stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stop_times.txt", colClasses = "character")

stps <- read.csv("/Users/ianzmccollum/Desktop/STAT1560 Final Project/Data/gtfs_static_subway/stops.txt",colClasses = "character")




#LOAD ACTUAL SUBWAY DATA 

act_stps_list <- list (
  "2026-11-04" = read.csv("/Users/ianzmccollum/Downloads/subwaydatanyc_2026-11-04_csv_339385893548/subwaydatanyc_2026-11-04_stop_times.csv", colClasses = "character"),
  "2026-11-05" = read.csv("/Users/ianzmccollum/Downloads/subwaydatanyc_2026-11-05_csv_de0de2910faf/subwaydatanyc_2026-11-05_stop_times.csv", colClasses = "character")
  )


act_trps_list <- list (
  "2026-11-04" = read.csv("/Users/ianzmccollum/Downloads/subwaydatanyc_2026-11-04_csv_339385893548/subwaydatanyc_2026-11-04_trips.csv", colClasses = "character"),
  "2026-11-05" = read.csv("/Users/ianzmccollum/Downloads/subwaydatanyc_2026-11-05_csv_de0de2910faf/subwaydatanyc_2026-11-05_trips.csv", colClasses = "character")
)


#sample run
estimate_otp(sch_trps,sch_stps, act_trps_list, act_stps_list, stps)


#add roxygen comments here?!
#NEED TO ADD STOPS!

estimate_otp <- function(sch_trps, sch_stps, act_trps_list,
                             act_stps_list, stps) {
  
  #create blank data frame 
  
  combined_otp <- NULL
  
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
    
    select(-c(parent_station,location_type,stop_lat,stop_lon))
  
  #ensure that sch_trips has no duplicate trip_ids 
  test_that("sch_trips has no duplicate trip_ids", {
    unique <- length(unique(sch_trps$trip_id))
    rows <- nrow(sch_trps)
    
    expect_equal(rows, unique)
  })
  
  #inspect the trip IDs that don't match in sch_stps and sch_trps using setdiff 
  #which takes all all elements present in x and not in y  
  #they are either Saturday, Sunday, or planned work trips. These are all unplanned
  #changes that won't be included in my analysis 
  missing_trp_ids <- as.data.frame(setdiff(unique(sch_stps$trip_id), sch_trps$trip_id))
  
  sch_stps <- sch_stps |>
    
    #convert to character 
    lapply(as.character) |>
    as.data.frame() 
    
    #use inner_join to match scheduled stops to trips, thereby removing weekend and 
    #unplanned trips 
 sch_stps <- inner_join(sch_stps, sch_trps, by = "trip_id")
  
  #store initial length to test later
  sch_stps_initial_lng <- nrow(sch_stps)
  
  #use inner_join to match stops, thus filtering out parent stations 
  sch_stps <-inner_join(sch_stps, stps, by = "stop_id")
  
  #ensure no unexpected row changes occurred in sch_stps join
  test_that("sch_stps had no row changes after inner_join", {
    sch_stps_final_lng <- nrow(sch_stps)
    
    expect_equal(sch_stps_final_lng, sch_stps_initial_lng)
  })
  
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
  
  #store initial length to test later
  act_stps_initial_lng <- nrow(act_stps)
  
  #match trips to stops using uid 
  act_stps <- inner_join(act_trps,act_stps, by="trip_uid")
  
  #ensure no unexpected changes occurred to act_stps rows
  test_that("act_stps had no changes after inner_join", {
    act_stps_final_lng <- nrow(act_stps)
    
    expect_equal(act_stps_final_lng, act_stps_initial_lng)
  })
  
  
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
  #causing it not to match during left_join.To ensure these trips don't get erased 
  #allow for trip_id matching for trips within specified time for low-frequency 
  #lines only. 
  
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
    
    #however, this could mean multiple actual trips (trip_id.x) matching with same 
    #sch trip (trip_id.y). Must ensure a 1:1 match with no duplicates.
    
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
  
 
  
  
  #END OF FUNCTION #1 -- consider adding percentage of trips per line that 
  #didn't match 
  
  #start second function to 
  
  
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
    ungroup()
  
  #CALCULATE TERMINAL ON-TIME PERFORMANCE PER LINE
  #filter data to 6am to 8pm to minimize planned service changes during off peak
  #hours 
  
  trp_otp <- sbwy_stps |>
    filter(sch_start_time >= as_hms("06:00:00"),
           sch_start_time <= as_hms("20:00:00")) |>
    
    #convert stop sequence character to numeric 
    mutate(stop_sequence = as.numeric(stop_sequence)) |>
    
    #arrange by route_id, trip_id, and stop_sequence to ensure pull terminal 
    #station later
    arrange(route_id, trip_id, stop_sequence) |>
    select(-sch_start_time,-stop_id) |>
    
    #calculate difference in time 
    mutate(diff_arrival = as.numeric(act_arrival - sch_arrival, 
                                     units = "secs")) |>
    
    #isolate the each trip's terminal station arrival time difference 
    group_by(route_id,trip_headsign,trip_id) |>
    summarize(term_diff_arrival = last(diff_arrival),.groups = "drop") 
  
  #calculate on-time performance 
  
  trp_otp <- trp_otp |>
    
    #aligned with the MTA's definition that only trains which didn't make scheduled 
    #run (term_diff_arrival = NA) or late by 5min (300sec) are delayed. Early 
    #trains aren't delayed.
    mutate(status = case_when(term_diff_arrival > 300 ~ "delayed",
                              is.na(term_diff_arrival) ~ "delayed",
                              .default = "on-time")) 
  
  #ensure there are no NA values in status column 
  test_that("the status column has no NA values", {
    
    expect_equal(sum(is.na(trp_otp$status)), 0)
  })
  
  #create table for line otp
  line_otp <- trp_otp |>
    group_by(route_id)|>
    summarize(term_otp = sum(status=="on-time")/n()) |>
    
    #filter out SI because not connected to NYC Subway System 
    filter(route_id != "SI")
  
   combined_otp <- rbind(line_otp, combined_otp)
  
  }
  
  #calculate final otp
  estimated_otp <- combined_otp |>
    #change names to align with ridership data set to be compared to later 
    mutate(route_id = case_when(route_id %in% c("6", "6X") ~ "6",
                                route_id %in% c("7", "7X") ~ "7",
                                route_id %in% c("F", "FX") ~ "F",
                                route_id %in% "FS" ~ "S Fkln",
                                route_id %in% "H" ~ "S Rock",
                                route_id %in% "GS" ~ "S 42nd",
                                route_id %in% c("J", "Z") ~ "JZ",
                                .default = route_id)) |>
    group_by(route_id)|>
    summarize(term_otp = mean(term_otp))
  
  estimated_otp <- data.frame(estimated_otp)
  
  return(estimated_otp)
  
}
  



#consider making n() denominator only matched trips! becuase having issues w/ matching
#consider shwoing how many of each line wasn't matched on in the final summary! This could then be 
#added to the loop to give a better picture about what happened. 
#filter trains by time to ensure data is as accurate as possible 
#figure out why the Q train has such low OTP

#Stops when turn into a function 
  #if weekend date 


  