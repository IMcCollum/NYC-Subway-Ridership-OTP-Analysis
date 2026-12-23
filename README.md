# New York City Subway Ridership & On-Time Performance Analysis
#### Ian McCollum | December 2026

## Description 
This project analyzes the relationship between ridership and on-time performance in the New York City Subway. It allows users to select various subway line attributes to compare variations across groupings for New York City Subway data between January, 2015 and November, 2026.

## Purpose
In 2017, the New York City subway was experiencing widespread delays due to decades of deferred maintenance and poor fiscal management. However, instead of focusing on the root causes of low on-time performance, elected officials and the press often pointed to high ridership or "crowding" as the culprit. Others refuted these claims by arguing that underlying infrastructure failures were the reason. My analysis aims to lay this debate to rest by providing insight into the relationship between ridership and on-time performance, disaggregated by various subway line groupings. 

## File Structure 
[`Data_clean_function.R`](./Data_clean_function.R) contains the first of three functions used in the analysis. The `match_trps` function joins scheduled and actual trips together and summarizes matched outcomes for later analysis. [`Calc_visualize_functions.R`](./Calc_visualize_functions.R) includes the second two functions. The `estimate_otp` function takes in the output of the `match_trps` function and calculates on-time performance for every line. The `ridership_otp_relationship` function takes in the output of the `estimate_otp` function and combines it with ridership data, a comparison argument, and the month of the subway data used in `match_trps`. It returns on-time performance and ridership comparison plots. 

[`Tests.R`](./Tests.R) includes tests for all three functions. 

[`Run_analysis.R`](./Run_analysis.R) holds the final execution of all three functions. First, `match_trps` and `estimate_otp` functions are called to calculate on-time performance. Then, `ridership_otp_relationship` creates all five plots which are housed in [`results`](./results). 

## Code Demo (2026-10-19 to 2026-10-23 Subway Data) 

### Step #1: Load Data and Properly Label 

Begin by loading scheduled subway trips from the [Mobility Database website](https://mobilitydatabase.org/feeds/gtfs/mdb-516). Download the file that has a service date labeled "May 26, 2026 - Oct 31, 2026." Use the file downloaded on "Thu Aug 27 2026." Next, use `read.csv()` with the `colClasses = "character"` argument to load in the trips.txt, stop_times.txt, and stops.txt files. Label them `sch_trps`, `sch_stps`, and `stps` respectively. 

Next, load in the actual subway trip data frames from the [Subway Data NYC website](https://subwaydata.nyc/browse-the-data). Select all days including and between 2026-10-19 and 2026-10-23. From these dates, use `read.csv()`, with the `colClasses = "character"` argument, to import the stop_times.csv from each of the days you are importing to create a list called `act_stps_list`. Label each data frame in your list by its date in YYYY-MM-DD format. Repeat this process by creating a second list titled `act_trps_list` that takes in all of the trips.csv files from each of the days and form them into a second list. 

Finally, load ridership data from the [Data NY website](https://data.ny.gov/Transportation/MTA-Subway-Customer-Journey-Focused-Metrics-Beginn/r7qk-6tcy/about_data) by selecting "export" and downloading a file in CSV format. Then, use `read.csv()`, with the `colClasses = "character"` argument, to load the file and label it `ridrp`. 

### Step #2: Load Functions and Libraries 

Load the `tidyverse`, `lubridate`, `hms`, `patchwork`, `scales`, and `ggpubr` libraries. Next use `source()` to load [`Data_clean_function.R`](./Data_clean_function.R) which contains the `match_trps` function and [`Calc_visualize_functions.R`](./Calc_visualize_functions.R) which includes the `estimate_otp` and `ridership_otp_relationship` functions. Have these ready for later use. 

### Step #3: Calculate On-Time Performance 

Call the `match_trps` function and input `sch_trps`, `sch_stps`, `stps`, `act_trps_list`, `act_stps_list` in this exact order. This should return a list containing three data frames. The first, `all_sbwy_trps`, is a complete list of scheduled subway trips with corresponding actual arrival times. The second, `matching_by_line`, is a summary of the total trips for each line that were matched and unmatched. Finally, `matching_by_day` returns the same as `matching_by_line` but disaggregates by day. 

Next, call the `estimate_otp` function and input the output list from the `match_trps` function. This should return a data frame listing terminal on-time performance by subway line. 

### Step #4: Create Comparison Plots 

Finally, select a `comparison` (line grouping) to examine the relationship between ridership and on-time performance. Options include: `"express_local"`, `"new_old_signals"`, `"a_b_division"`, `"share_isolated_track"`, `"new_old_train"`. Input one of these options into your function alongside the output from `estimate_otp`, `ridrp`, and `"2026-10-01` for the `month` input. List inputs in this exact order. Ensure your `comparison` (e.g. `"express_local"`) and `month` is in quotes while `ridrp` is not.

You are all set to run! The function should return two side-by-side plots based on the comparison you have chosen. Create different plots by swapping out the comparison input.  

## Code Checks 

### How to Run 

[`Tests.R`](./Tests.R) includes code checks for all functions. First, load the `tidyverse`, `lubridate`, `hms`, `patchwork`, `scales`, `ggpubr`, and `testthat` libraries. To run, simply get rid of existing loaded data and repeat the data importing process outlined above for the `match_trps` function. However, this time, only include 2026-10-19 and 2026-10-20 in the `act_stps_list` and the `act_trps_list`. Ensure that each data frame is listed exactly as specified above and the data frames within `act_stps_list` and the `act_trps_list` are labeled in YYYY-MM-DD format. 

### What They Test 

For `match_trps`, function stops are tested. This includes proper formatting of all inputs and the inclusion of all columns among other tests. Test #12 confirms that the length of the `all_sbwy_trps` data frame output is the same for all days. Test #13 ensures that matched and unmatched trips per line add to the total in the `matching_by_line` data frame. Finally, test #14 does the same as test #13 but for the `matching_by_day` data frame output. 

For `estimate_otp`, function stops are tested. Test #5 ensures that the subway line thinning included in the function results is the desired number of distinct train lines. Test #6 ensures that averaging of on-time performance calculations over multiple days is correct. 

Finally, for `ridership_otp_relationship`, function stops are tested. Test #7 confirms that all five plots are generated by the five distinct comparison inputs. 
