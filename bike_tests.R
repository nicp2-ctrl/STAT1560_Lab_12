
# TESTS FOR BIKE_FUNCTIONS

# pulling functions from bike functions file
source("https://github.com/nicp2-ctrl/STAT1560_Lab_12/blob/main/bike_functions.R")

# creating toy DFs to test with 

# correct one based on the output of simulate arrivals
bike_toy <- data.frame(origin = rep(c("a", "b", "c", "d"), 3),
                       destination = rep(c("a", "b", "c"), 4),
                       arrival_time = as.POSIXct(c("2022-02-16 10:20:00", 
                                                   "2022-02-16 16:30:00")))
# uncomment to check output
#bike_toy

# flawed ones based on error criteria
# creating empty dataframe
toy_empty <- data.frame(origin = as.character(),
                        destination = as.character(),
                        arrival_time = POSIXct())
#uncomment to check output
#toy_empty

# creating random mix obj to test stop conditions for functions
# where time col is not a POSIX col
toy_notime <- data.frame(origin = rep(c("a", "b", "c", "d"), 3),
                         destination = rep(c("a", "b", "c"), 4),
                         arrival_time = c("2022-02-16 10:20:00", 
                                          "2022-02-16 16:30:00"))

# where origin or dest are non character
toy_nonchar <- data.frame(origin = rep(c(2, 3, 4, 5), 3),
                          destination = rep(c("a", "b", "c"), 4),
                          arrival_time = as.POSIXct(c("2022-02-16 10:20:00", 
                                                      "2022-02-16 16:30:00")))

# where origin and destination are not cols 1 and 2
toy_out_order <- data.frame(arrival_time = as.POSIXct(c("2022-02-16 10:20:00", 
                                                        "2022-02-16 16:30:00")),
                            origin = rep(c("a", "b", "c", "d"), 3),
                            destination = rep(c("a", "b", "c"), 4))


# where needed columns arent included
toy_miss_col <- data.frame(arrival_time = as.POSIXct(c("2022-02-16 10:20:00", 
                                                       "2022-02-16 16:30:00")),
                           origin = rep(c("a", "b", "c", "d"), 3))

# where input is not a df
toy_vect <- rep(c("a", "b", "c", "d"), 3)


# based on output from gen_fleet_dist
# where column names are wrong 
toy_wrong_invcols <- data.frame(stat = c("a", "b", "c", "d"),
                                count = c(23, 14, 5, 16))

# where count is non numeric 
toy_nonnum <- data.frame(station = c("a", "b", "c", "d"),
                         count = c("23", "14", "5", "16"))


# TESTING GEN_FLEET_DIST

# data argument tests
# non df
expect_error(gen_fleet_dist(toy_vect),
             "data must be a dataframe")

# empty df
expect_error(gen_fleet_dist(toy_empty),
             "data must have at least one row")

# wrong columns
expect_error(gen_fleet_dist(toy_miss_col),
             "data must contain cols 'origin', 'destination', 'arrival_time'")

# fleet_size less than 1
tmp_flt <- 0
expect_error(gen_fleet_dist(bike_toy, fleet_size = tmp_flt),
             "'fleet_size' must be a number greater than 0")

# even not being TRUE or FALSE
tmp_even <- 6
expect_error(gen_fleet_dist(bike_toy, even = tmp_even),
             "'even' must be TRUE or FALSE")


# TESTING EST_BIKE_OUTCOMES
# DATA argument tests

# non df
expect_error(est_bike_outcomes(toy_vect, 
                               starting_inv = toy_fleet2),
             "data must be a dataframe")

# empty df
expect_error(est_bike_outcomes(toy_empty, 
                               starting_inv = toy_fleet2),
             "data must have at least one row")

# wrong columns
expect_error(est_bike_outcomes(toy_miss_col, 
                               starting_inv = toy_fleet2),
             "data must contain cols 'origin', 'destination', 'arrival_time'")

# time col not POSIX
expect_error(est_bike_outcomes(toy_notime, 
                               starting_inv = toy_fleet2),
             "'arrival_time' must be a POSIX object")

# checking origin and dest cols are character 
expect_error(est_bike_outcomes(toy_nonchar, 
                               starting_inv = toy_fleet2),
             "'origin' and 'destination' must be character columns")

# checking origin and dest are in right order
expect_error(est_bike_outcomes(toy_out_order, 
                               starting_inv = toy_fleet2),
             "columns 1 and 2 of 'data' must be 'origin' and 'destination'")


# STARTING_INV arg tests

# checking non dataframe
expect_error(est_bike_outcomes(bike_toy, 
                               starting_inv = toy_vect),
             "'starting_inv' must be a dataframe")

# checking column names
expect_error(est_bike_outcomes(bike_toy, 
                               starting_inv = toy_wrong_invcols),
             "'starting_inv' must contain cols 'station', 'count'")

# checking count is numeric
expect_error(est_bike_outcomes(bike_toy, 
                               starting_inv = toy_nonnum),
             "'count' column must be numeric")


# CHECKING MECHANICS OF EST_BIKE_OUTCOMES
#calculating true results of bike_toy
bike_toy_pivot <- pivot_longer(bike_toy, cols = c(1:2),
                               names_to = "start_or_end")
bike_toy_pivot <- bike_toy_pivot %>%
  #making the time column only correspond to the relevant time
  mutate(start_or_end = case_when(start_or_end == "origin" ~ "start",
                                  start_or_end == "destination" ~ "end")) %>%
  #setting the inventory chang counts to where:
  #rebalancing events (R at start station) count as an addtion
  #where start station events that arent R count as a removal
  #and end station events count as an additon
  mutate(inventory_change = case_when(start_or_end == "start" ~ -1,
                                      start_or_end == "end" ~ 1)) %>%
  #rename the "value" column to "station"
  rename("station" = value) %>%
  rename("time" = arrival_time) %>%
  #arranging the events by time 
  arrange(time)

# getting inventory after all trips (6 trips)
bike_toy_pivot %>%
  group_by(station) %>%
  summarize(invent = sum(inventory_change))
# sum of all equal to zero, as expected, 
# individually, d has -3 and all others have 1

# generating fleet dist based on est arrivals
# dist fleet size evenly, so there should be 2 at each station
toy_fleet_size <- 8
toy_fleet2 <- gen_fleet_dist(data = bike_toy, 
                             fleet_size = toy_fleet_size, 
                             even = TRUE)

# checking outcomes accounting for fleet dist
toy_outcome <- est_bike_outcomes(data = bike_toy, 
                                 starting_inv = toy_fleet2)$outcomes
toy_outcome
toy_end_inv <- est_bike_outcomes(data = bike_toy, 
                                 starting_inv = toy_fleet2)$end_inv
toy_end_inv



#expecting outcome count to match fleet size we set
#checking that the results of the outcomes
expect_equal(sum(toy_end_inv$count), toy_fleet_size)



# ESTIMATE_ARRIVAL_RATES AND SIMULATE_ARRIVALS TESTS

#create test df
bike_test <- data.frame(start_station = c("A", "C", "F", "F"),
                        end_station = c("B", "A", "L", "L"),
                        start_time = as.POSIXct(c("2022-02-15 00:00:01",
                                                  "2022-02-16 00:00:00",
                                                  "2022-02-16 10:00:00",
                                                  "2022-02-16 14:00:00"), 
                                                format = "%Y-%m-%d %H:%M:%S"),
                        end_time = as.POSIXct(c("2022-02-15 00:00:01",
                                                "2022-02-16 00:00:00",
                                                "2022-02-16 10:00:00",
                                                "2022-02-16 14:00:00"), 
                                              format = "%Y-%m-%d %H:%M:%S"))
#check bike_test output
head(bike_test)

#run function and save output 
bike_test_return <- estimate_arrival_rates(bike_test, 
                                           window_start = "2022-02-16 00:00:00",
                                           window_end = "2022-02-17 00:00:00")
#check output
#commening out because this is long
#bike_test_return

#pull the rows where observed rate is greater than 0
#make sure it checks out with what you're expecting
#given the time window that has been set
bike_test_return[bike_test_return$observed_rate > 0,]


#testing on bike df with given start and end times
bike_rates <- estimate_arrival_rates(bike, 
                                     window_start = "2022-02-16 00:00:00",
                                     window_end = "2022-02-22 00:00:00")

#pulling rows with observed rates greater than 0 as most
#rows are empty to make sure it looks right
#availability less than 1, rate is result of obs/avail
#bike_rates[bike_rates$observed_rate > 0,]

expect_equal(nrow(bike_rates[bike_rates$availability > 1,]), 0)

#testing input errors
not_a_df <- c(6,9,0,2)

wrong_df <- data.frame(start = rep(0,20),
                       end = rep(0,20))

wrong_df2 <- data.frame(start_station = rep(0,20),
                        end_station = rep(0,20),
                        start_time = rep("2022-02-16 00:00:00", 20),
                        end_time = rep("2022-02-16 00:00:00", 20))


needed <- c("origin", "destination", "hour", "rate")
expect_error(estimate_arrival_rates
             (wrong_df, 
               window_start = "2022-02-16 00:00:00", 
               window_end = "2022-02-17 00:00:00"), 
             "`data` must have columns: ")

expect_error(estimate_arrival_rates
             (wrong_df2, 
               window_start = "2022-02-16 00:00:00", 
               window_end = "2022-02-17 00:00:00"), 
             "Stations must be character and times POSIXct; clean the data first.")



# 1 DAY SIMULATION OF EVERYTHING PUT TOGETHER
# set seed
set.seed(1560)

fleet_size <- 200
num_days <- 1

#start date can remain the same, it should not impact our arrivals
start_date <- as.POSIXct("2024-01-01")

# end date is the start date plus our defined number of days 
end_date <- start_date + days(num_days)

# import data and assign it the name "bike"

# uncomment to use and import data if needed
bike <- read.csv("sample_bike.csv")
head(bike)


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




