#ESTIMATE ON-TIME PERFORMANCE FUNCTION

#'Estimate On-time Performance Function 
#' @description Calculates the average on-time performance of subway lines 
#' across days inputted in act_stps_list and act_trps_list
#' @param matched_list the output list of the match_trps function 
#' @return a data frame with all subway lines and average on-time performance
#' across multiple days 

estimate_otp <- function(matched_list) {

  
#STOPS
  
 required_col <- c("trip_id", "route_id", "shape_id","direction_id", 
                        "trip_headsign", "stop_sequence","stop_id",
                        "stop_name","sch_arrival","act_arrival",
                        "sch_start_time", "date")

  #ensure matched_list is a list of data frames (since a single data frame is a
  #list need extra check to ensure it's not a singular data frame)
  if (!is.list(matched_list) || is.data.frame(matched_list) ||
     
       #check that all_sbwy_trps is included in the list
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
    #scheduled run (term_diff_arrival = NA) or late by more than 5min (300sec) 
    #are delayed. Early trains aren't delayed.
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
    
    #filter out Staten Island Railway (not included in this analysis)  
    filter(route_id != "SI") |>
   
     #calculate OTP for each day
    group_by(date, route_id)|>
    summarize(term_otp = sum(status=="on-time")/n(), .groups = "drop")
    
  #calculate final OTP by averaging across all days
  estimated_otp <- line_otp |>
    group_by(route_id)|>
    summarize(term_otp = mean(term_otp), .groups = "drop")
  
  #ensure data frame 
  estimated_otp <- data.frame(estimated_otp)
  
  return(estimated_otp)
  
}


#RIDERSHIP AND OTP RELATIONSHIP FUNCTION

#'Ridership and On-Time Performance Relationship Function 
#' @description Displays the relationship between daily ridership and on-time
#' performance, comparing the relationship across groupings of subway lines 
#' @param comparison method of subway lines grouping: "express_local", 
#' "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train."
#' @param estimated_otp data frame with on-time performance by line 
#' (output of estimate_otp function)
#' @param ridrp data frame with monthly subway ridership by line 
#' (MTA_Subway_Customer_Journey_Focused_Metrics_Beginning_2015[...])
#' @param month character string containing the month (and year) of the days 
#' used in the act_stps_list and act_trps_list for the match_trps function. 
#' Should be in "YYYY-MM-DD" format with DD = 01 and in quotes.
#' @return a plot displaying relationship for specified grouping 


ridership_otp_relationship <- function(comparison, estimated_otp, ridrp, 
                                       month) {

  
  #STOPS FOR ESTIMATED OTP 
  
  #ensure all columns exist 
  required_estimated_otp_cols <- c("route_id", "term_otp")
  
  if(!is.data.frame(estimated_otp) || !all(required_estimated_otp_cols %in% 
                                           colnames(estimated_otp))) {
    stop("estimated_otp must be a data frame with all required columns")
  }

  
  #STOPS FOR COMPARISON
  
  #if length is greater than one 
  if(length(comparison) > 1) {
    stop("Please provide a comparison option from one of the following:
          express_local, new_old_signals, a_b_division, share_isolated_track, 
          new_old_train. Ensure you only input ONE item in quotes.")
  }
  
  #if quoted text is incorrect (doesn't adhere to specified options)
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
  
  #STOPS FOR MONTH 
  
  if(!is.character(month) || length(month) != 1 || is.na(month)) {
    stop("month is incorrectly formatted. month should be a character string in 
    exact YYYY-MM-DD format in quotes. month should be between 2015-01-01 and 
    2026-11-01. For day input 01")
  }
  
  #confirm character string to date in YYYY-MM-DD format (use this later for 
  #plot labeling too)
  converted_month <- as.Date(month, format = "%Y-%m-%d")
  
  #check if as.Data is able to convert and it matches inputted labels 
  proper_month <- !is.na(converted_month) & 
    
    #setting equal confirms no extra characters after date
    format(converted_month, format = "%Y-%m-%d") == month
  
  #create stop that checks input  
  if(!proper_month) {
    stop("month is incorrectly formatted. month should be a character string in 
    exact YYYY-MM-DD format in quotes. month should be between 2015-01-01 and 
    2026-11-01. For day input 01")
  }
  
  #confirm 01 is inputted for day in month
  month_day <- day(month)
  if(month_day != 1) {
    stop("month is incorrectly formatted. month should be a character string 
    labeled in exact YYYY-MM-DD format in quotes. month should be between 
    2015-01-01 and 2026-11-01. Day should be 01")
  }
  
  #confirm month is between 2015-01-01 and 2026-11-01
  if(converted_month < as.Date("2015-01-01") || 
     converted_month > as.Date("2026-11-01")) {
    stop("month must be between 2015-01-01 and 2026-11-01")
  }
  
  #FILTER RIDERSHIP AND COMBINE WITH ESTIMATED OTP 
  
  ridrp <- ridrp |>
    #use .data and .env to ensure month input distinguished from column name
    filter(.data$month == .env$month, period == "peak") |>
    select(c(division,line,num_passengers)) |>
    
    #get rough daily count by dividing by 31 (number of days Oct 2026)
    #use parse_number to strip commas from character string and convert to 
    #numeric and divide by number of days in selected month
    mutate(num_passengers = as.numeric(parse_number(num_passengers))/
             days_in_month(month))
  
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
        #title plot based on inputted month, %B is written month. 
        #converted_month is as.Date created above
        title = paste("NYC Subway Ridership v. On-Time Performance",
                      format(converted_month, "(%B, %Y)")),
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
        title = paste("NYC Subway Ridership v. On-Time Performance",
                      format(converted_month, "(%B, %Y)")),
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
        title = paste("NYC Subway Ridership v. On-Time Performance",
                      format(converted_month, "(%B, %Y)")),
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
        title = paste("NYC Subway Ridership v. On-Time Performance",
                      format(converted_month, "(%B, %Y)")),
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
        title = paste("NYC Subway Ridership v. On-Time Performance",
                      format(converted_month, "(%B, %Y)")),
        theme = theme(
          #center the title using hjust
          plot.title = element_text(face = "bold", size = 13, hjust = 0.5)
        )
      )
    
    return(result_shared_track)
    
  }
  
}
