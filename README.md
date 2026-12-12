# STAT 1560: NYC Subway Analysis
#### Ian McCollum | December, 2026

## Description 
This project analyzes the relationship between ridership and on-time performance in the New York City Subway. It allows users to select various subway line attributes to compare variations across groupings.

## Purpose
In 2017, the New York City subway was experiencing widespread delays due to decades of deferred maintenance and poor fiscal management. However, instead of focusing on the root causes of low on-time-performance, elected officials and the press often pointed to high ridership or "crowding" as the culprit. Others refuted these claims by arguing that underlying infrastructure failures were the reason. My analysis aims to lay this debate to rest by providing insight into the relationship between ridership and on-time performance, desegregated by various subway line groupings. 

## Structure of Files 
[`Functions.R`](./Functions.R) contains all three functions used in the analysis. This includes the match_trps function which joins scheduled and actual trips, the estimate_otp function which calculates on-time performance for every line, and the ridership_otp_relationship function which returns on-time performance and ridership comparison plots. 

[`Tests.R`](./Tests.R) includes tests for all three functions. 

[`Run_analysis.R`](./Run_analysis.R) holds the final execution of all three function. First, match_trps and estimate_otp functions are called to calculate on-time-performance. Then, ridership_otp_relationship merges service with ridership data and creates plots. All five plots are housed in [`results`](./results). 

## Code Demo 

### Step #1: Load Data and Properly Label 

Begin by loading scheduled subway trips from the [Mobility Database website](https://mobilitydatabase.org/feeds/gtfs/mdb-516). Download the file that has a service date labeled "May 26, 2026 - Oct 31, 2026." Next use read.csv() with the colClasses = "character" argument to load in the trips.txt, stop_times.txt, and stops.txt. Label them as sch_trps, sch_stps, and stps respectively. 

Next, load in the actual subway trip data frames from the [Subway Data NYC website](https://subwaydata.nyc/browse-the-data). Select two or more days that occurred during the service date of your scheduled trips. From these dates, use read.csv(), with the colClasses = "character" argument, to import the "stop_times.csv" from each of the days you selected create a list called act_stps_list. Label each data frame in your list as its date in YYYY-MM-DD format. Next, repeat this process by creating a second list titled act_trps_list that takes in all of the "trips.csv" files from each of the days you selected and forms them into a list. 

Finally, load ridership data from the [Data NY website](https://data.ny.gov/Transportation/MTA-Subway-Customer-Journey-Focused-Metrics-Beginn/r7qk-6tcy/about_data) by selecting "export" and downloading a file in csv format. Then, use read.csv(), with the colClasses = "character" argument, to load the file a label it ridrp. 

### Step #2: Load Functions 

Without calling the functions, run both the On-Time Performance (OTP).R and Ridership_OTP.R files to store the match_trps, estimate_otp, and ridership_otp_relationship functions for later use. 

### Step #3: Run Ridership_OTP_Relationship Function 

Finally, select the line grouping of your ridership and on-time performance comparison. Options include: "express_local", "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train". Input one of these options into your function alongside ridrp, sch_trps, sch_stps, stps, act_trps_list, act_stps_list. Ensure your comparison (e.g. "express_local") is in quotes and the loaded data frames and lists are not. 

You are all set to run! The function should return two side-by-side plots based on the comparison you have chosen. 



is found in the On-Time Performance (OTP).R file in which two functions are listed. The first, match_trps, takes in scheduled and actual subway trips and matches them together. It also provides information about how many trips didn't match both by line and day. The second, estimate_otp, takes the output list from match_trps and calculates the average on-time performance of each subway line across the days specified in match_trps. 

The second section can be found in Ridership_OTP.R. This file includes the ridership_otp_relationship function which groups subway lines into distinct categories (e.g. express vs. local or a-division vs. b-division) and plots the relationship between on-time performance and daily ridership. This function incorporates both the match_trps and estimate_otp functions, both calculating on-time performance and displaying the specified comparison in a single run. Because of this, ridership_otp_relationship requires all of the inputs from match_trps in addition to a specified comparison ("express_local", "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train"). 
