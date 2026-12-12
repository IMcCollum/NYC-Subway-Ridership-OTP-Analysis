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


#RIDERSHIP AND OTP RELATIONSHIP FUNCTION

#'Ridership and On-Time Performance Relationship Function 
#' @description Displays the relationship between daily ridership and on-time
#' performance and compares the relationship across groupings of subway lines 
#' @param comparison method of subway lines grouping: "express_local", 
#' "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train."
#' @param estimated_otp data frame with on-time performance by line
#' @param ridrp data frame with monthly subway ridership by line 
#' (MTA_Subway_Customer_Journey_Focused_Metrics_Beginning_2015[...])
#' @return a plot displaying relationship for specified grouping 


ridership_otp_relationship <- function(comparison, estimated_otp, ridrp) {

  #STOPS FOR ESTIMATED OTP 
  
  #ensure all columns exist 
  required_estimated_otp_cols <- c("route_id", "term_otp")
  
  if(!is.data.frame(estimated_otp) || !all(required_estimated_otp_cols %in% 
                                           colnames(estimated_otp))) {
    stop("estimated_otp must be a data frame with all required columns")
  }
  
  
  #STOPS FOR COMPARISON
  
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
  
  
  #STOPS FOR RIDRP 
  
  required_ridrp_cols <- c("month", "division", "line", "period",
                           "num_passengers", "additional.platform.time", 
                           "additional.train.time", "total_apt", "total_att", 
                           "over_five_mins", "over_five_mins_perc",
                           "customer.journey.time.performance")
  
  
  if(!is.data.frame(ridrp) || !all(required_ridrp_cols %in% colnames(ridrp))) {
    stop("ridrp must be a data frame with all required columns")
  }
  
  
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

