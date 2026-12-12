# STAT 1560: NYC Subway Analysis

## Description 
This project analyzes the relationship between ridership and on-time performance in the New York City Subway. It allows users to select various subway line attributes to compare variations across groupings.

## Purpose
In 2017, the New York City subway was experiencing widespread delays due to decades of deferred maintenance and poor fiscal management. However, instead of focusing on the root causes of low on-time-performance, elected officials and the press often pointed to high ridership or "crowding" as the culprit. Others refuted these claims by arguing that underlying infrastructure failures were the reason. My analysis aims to lay this debate to rest by providing insight into the relationship between ridership and on-time performance, desegregated by various subway line groupings. 

## Structure of Files 
The data analysis pipeline is split up into two parts. The first is found in the "On-Time Performance (OTP).R" file in which two functions are listed. The first, match_trps, takes in scheduled and actual subway trips and matches them together. It also provides information about how many trips didn't match both by line and day. The second, estimate_otp, takes the output list from match_trps and calculates the average on-time performance of each subway line across the days specified in match_trps. 

The second section can be found in "Ridership_OTP.R." This file includes the ridership_otp_relationship function which groups subway lines into distinct categories (ex. express vs. local or a-division vs. b-division) and plots the relationship between on-time performance and daily ridership. This function incorporates both the match_trps and estimate_otp functions, both calculating on-time performance and displaying the specified comparison in a single run. Because of this, ridership_otp_relationship requires all of the inputs from match_trps in addition to a specified comparison ("express_local", "new_old_signals", "a_b_division", "share_isolated_track", "new_old_train"). 

## Code Demo 

### Step #1: Load Data and Properly Label 

Begin by loading scheduled subway trips from the [ MTA Website ] ( https://www.mta.info/developers ). The download link is on the top left corner labeled "Regular GTFS." Next, load  

### Step #2: Load Functions 

### Step #3: Run Ridership_OTP_Relationship Function 






