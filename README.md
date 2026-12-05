# STAT1560_Lab_12

# Comparing Fleet Placements for Bike-Share Networks

This repository contains functions for wrangling and analyzing bike-share data for the purposes of determining the optimal distribution of a fleet of bikes of a set size. It also includes the corresponding tests for these functions as well as a completed analysis based on them.

`bike_functions.R` contains the functions `estimate_arrival_rates()`, `simulate_arrivals()`, `gen_fleet_dist()`, and `est_bike_outcomes()`.

## Function Overview

These are described below:

1\. `estimate_arrival_rates()` is designed to calculate the number of people who went from one bike station to another (ex. got a bike from station A and rode it to station B), calculate the proportion of the time bikes are available for that trip, and estimate the demand based on this observed number and the actual availability.\
2. `simulate_arrivals()` uses the output of `estimate_arrival_rates()` to simulate trips for each combination of starting and ending stations using exponential distributions and poisson processes to thin arrivals.

3\. `gen_fleet_dist()` uses the simulated arrivals and a given fleet size to create a table that can be used as a starting inventory in `est_bike_outcomes()`. It also has an argument to determine if the bikes should be distributed evenly across all stations or if they should be distributed proportionally to the number of arrivals at each starting station.

4\. Finally, `est_bike_outcomes()` uses the output of `simulate_arrivals()` and `gen_fleet_dist()` to keep track of inventory during the observation period and determine if customers are able to complete their trip when they arrive at a given station. That is, it determines if a bike is available at a station when a customer arrives with intent to take a bike from that station. Our main focus of interest is if these customers are NOT able to complete their trip due to bikes being unavailable, which is recorded in this function. This function returns a list of four dataframes containing (1) every customer arrival and the outcome stored as a row (2) the ending inventory of each station, (3) the number and percentage of customers who were dissatisfied overall, and (4) the number and percentage of customers dissatisfied at each station.

As alluded to above, these functions are largely dependent on each others' output. These dependencies will be described below:

1\. `simulate_arrivals()` requires the output of `estimate_arrival_rates()`

2\. `gen_fleet_dist()` requires the output of `simulate_arrivals()`

3\. `est_bike_outcomes()` requires the output of both `simulate_arrivals()` and `gen_fleet_dist()`.

I encourage the reading of the roxygen documentation in `bike_functions.R` before making use of any functions to understand each functions outputs and arguments.

## Necessary Packages

These functions and the subsequent analysis utilizing them make use of the following packages. Please load them in prior to using any of the functions!

```{r}
library(dplyr)
library(tidyverse)
library(ggplot2)
library(gt)
library(lubridate)
library(stringr)
library(webshot2)
```

## Repository Overview

This repository contains 3 key files: `bike_functions.R`, which contains only the functions and their documentation, `bike_tests.R` which contains tests to make sure these functions are running as intended, and `run_analysis.R` which conducts analysis using these functions on simulations of 100 and 200 days.

## Example and Note

All of these functions also work on the assumption that your data is structured in a specific way. Errors will occur if these criteria are not met. See the `bike_functions.R` and `run_analysis.R` (specifically Step 2) files to read the functions documentation and see an example of the necessary data cleaning. Also see example below as it contains this cleaning.

The following is an example of how this code could be run using a 1 day simulation and a 200 bike fleet. This is pulled directly from `bike_tests.R`

```{r}
# 1 DAY SIMULATION OF EVERYTHING PUT TOGETHER


fleet_size <- 200
num_days <- 1

#start date can remain the same, it should not impact our arrivals
start_date <- as.POSIXct("2024-01-01")

# end date is the start date plus our defined number of days 
end_date <- start_date + days(num_days)

# import data and assign it the name "bike"

# uncomment to use and import data if neede
# bike <- read.csv()
# head(bike)


# CLEANING DATA

#saving data as character labels
bike$start_station <- as.character(bike$start_station)
bike$end_station <- as.character(bike$end_station)

#checking unique station numbers 
unique(bike$start_station)
unique(bike$end_station)

#converting times as dates and times
bike$start_time <- as.POSIXct(bike$start_time, 
                              format = "%Y-%m-%d %H:%M:%S")
bike$end_time <- as.POSIXct(bike$end_time, 
                            format = "%Y-%m-%d %H:%M:%S")
#checking if this saved as a date
is.POSIXct(bike$start_time)
is.POSIXct(bike$end_time)
head(bike)


# ESTIMATING RATES BASED ON SAMP DATA

# Estimating rates for duration of sample data
bike_rate <- estimate_arrival_rates(bike, 
                                    window_start = "2022-02-16 00:00:00",
                                    window_end = "2022-02-22 00:00:00")
# check output
head(bike_rate)

# 1 DAY SIMULATION
# Simulating arrivals given arrival rates
bike_1_day <- simulate_arrivals(bike_rate,
                                  start_time = start_date,
                                  end_time = end_date)

# check estimation output 
#for beginning of time frame, making sure date is consistent
head(bike_1_day)
#for the end of time frame, making sure date is consistent
tail(bike_1_day)

# 100 DAYS, EVEN DISTRIBUTION
# DETERMINING STARTING INVENTORY
start_inv1 <- gen_fleet_dist(bike_1_day, 
                               fleet_size = fleet_size,
                               even = TRUE)
head(start_inv100)

# SIMULATING OUTCOMES BASED ON STARTING INVENTORY AND OUTCOMES
res_1_list_even <- est_bike_outcomes(bike_1_day, 
                                  starting_inv = start_inv1)

# saving results list as individual dfs
# outcomes
even_1_outcomes <- res_1_list_even$outcomes
even_1_outcomes

#ending inventory
even_1_endinv <- res_1_list_even$end_inv
even_1_endinv

# total dissatis stats
even_1_totaldis <- res_1_list_even$total_dis
even_1_totaldis

# station dissatis stats
even_1_stationdis <- res_1_list_even$station_dis
even_1_stationdis


# CHECKING OUTPUT

# all inventory changes should sum to 0
sum(even_1_outcomes$inventory_change) == 0

# the sum of the ending inv should be close to the set fleet size
# might not be exact due to rounding rules in function
# set MOE to 3
MOE <- 3

# make sure this is within MOE
abs(sum(even_1_endinv$count) - fleet_size) < 3
```
