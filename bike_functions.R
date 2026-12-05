
## BIKE DATA FUNCTIONS
# Encompasses all needed functions for generating and comparing bike placements

# Functions will listed in the order they will be performed during analysis

# 1.  ESTIMATING ARRIVAL RATES (FROM WEEK 11 SOLUTION)
## 

#' Estimate hourly request rates from bike-share trip data
#'
#' @param data A cleaned data frame (see Step 0) with columns
#'   `start_station` and `end_station` (character) and `start_time` and
#'   `end_time` (POSIXct, "UTC"). A start station of "R" adds a bike to the
#'   end station; an end station of "R" removes a bike from the start
#'   station. Rows before the window are used only to set the starting
#'   inventory.
#' @param window_start,window_end Dates such as "2022-02-16" giving the
#'   observation window [window_start, window_end), a whole number of days.
#' @return A tibble with one row per observed origin-destination pair and
#'   hour 0-23: `origin`, `destination`, `hour`, `observed_rate`
#'   (departures per day in that hour), `availability` (fraction of that
#'   hour's observation time with at least one bike at the origin), and
#'   `rate` = observed_rate / availability (NA when availability is 0).
#' @examples
#' # after cleaning the data as in Step 0:
#' estimate_arrival_rates(bikes, "2022-02-16", "2022-02-22")
estimate_arrival_rates <- function(data, window_start, window_end) {
  
  # 1. CHECK THE INPUT (the data were already cleaned in Step 0)
  needed <- c("start_station", "end_station", "start_time", "end_time")
  if (!all(needed %in% names(data))) {
    stop("`data` must have columns: ", paste(needed, collapse = ", "))
  }
  if (!is.character(data$start_station) || !is.character(data$end_station) ||
      !inherits(data$start_time, "POSIXct") ||
      !inherits(data$end_time, "POSIXct")) {
    stop("Stations must be character and times POSIXct; ",
         "clean the data first.")
  }
  trips <- data |> mutate(row = row_number())    # keep original row order
  if (anyNA(trips[needed])) {
    stop("Stations and times must not be missing.")
  }
  if (any(trips$end_time < trips$start_time)) {
    stop("Every end_time must be at or after its start_time.")
  }
  
  window_start <- as.POSIXct(window_start, tz = "UTC")
  window_end <- as.POSIXct(window_end, tz = "UTC")
  n_days <- as.numeric(difftime(window_end, window_start, units = "days"))
  if (is.na(n_days) || n_days < 1 || n_days != round(n_days) ||
      format(window_start, "%M:%S") != "00:00") {
    stop("The window must start on the hour and cover a whole number ",
         "of days.")
  }
  
  # EVENT TABLE (TAKEN FROM WEEK 10)
  # priority orders events with the same time:
  # 1 = rebalancing addition, 2 = customer departure,
  # 3 = customer arrival, 4 = rebalancing removal
  customers <- trips |> filter(start_station != "R", end_station != "R")
  added <- trips |> filter(start_station == "R")
  removed <- trips |> filter(end_station == "R")
  
  events <- bind_rows(
    tibble(station = added$end_station, time = added$end_time,
           change = 1, priority = 1, row = added$row),
    tibble(station = customers$start_station, time = customers$start_time,
           change = -1, priority = 2, row = customers$row),
    tibble(station = customers$end_station, time = customers$end_time,
           change = 1, priority = 3, row = customers$row),
    tibble(station = removed$start_station, time = removed$start_time,
           change = -1, priority = 4, row = removed$row)
  )
  
  # 3. HOUR MARKERS
  # added a "no change" event at every hr mark (and at window end) for
  # every station
  # then, the gap between 2 consecutive events at a station is always in
  # a single hour!
  hour_marks <- seq(window_start, window_end, by = "hour")
  markers <- expand_grid(station = unique(events$station),
                         time = hour_marks) |>
    mutate(change = 0, priority = 5, row = 0)
  
  # 4. INVENTORY AFTER EVERY EVENT (WEEK 10) 
  # every station starts at 0
  # cumsum() does the same job as the week 10 loop, this is just easier for me
  # next_time = when station next event happens 
  inventory <- bind_rows(events, markers) |>
    arrange(time, priority, row) |>
    group_by(station) |>
    mutate(count = cumsum(change),
           next_time = lead(time)) |>
    ungroup()
  
  if (any(inventory$count < 0)) {
    warning("Some station counts are negative (a bike left an empty ",
            "station); those periods count as unavailable.")
  }
  
  # 5. AVAILABILITY
  # calculates share of each hour with at least one bike
  # count stays the same from `time` until `next_time`
  availability <- inventory |>
    filter(time >= window_start, time < window_end, !is.na(next_time)) |>
    mutate(hour = hour(time),
           seconds = as.numeric(difftime(next_time, time, units = "secs")),
           seconds_with_bike = ifelse(count > 0, seconds, 0)) |>
    group_by(origin = station, hour) |>
    summarise(availability = sum(seconds_with_bike) / (n_days * 3600),
              .groups = "drop")
  
  # 6. OBSERVED DEPARTURES PER DAY (all 24 hours) 
  observed <- customers |>
    filter(start_time >= window_start, start_time < window_end) |>
    mutate(hour = hour(start_time)) |>
    count(origin = start_station, destination = end_station, hour) |>
    complete(nesting(origin, destination), hour = 0:23,
             fill = list(n = 0)) |>
    mutate(observed_rate = n / n_days)
  
  # 7. ADJUST FOR AVAILABILITY
  observed |>
    left_join(availability, by = c("origin", "hour")) |>
    mutate(rate = ifelse(availability > 0,
                         observed_rate / availability, NA)) |>
    select(origin, destination, hour, observed_rate, availability, rate) |>
    arrange(origin, destination, hour)
}



# 2. SIMULATING ARRIVALS (FROM LAB 11 SOLUTION)

#' Simulate bike-share requests from hourly rates using thinning
#'
#' @param rates A data frame with columns `origin`, `destination`, `hour`
#'   (0-23), and `rate` (requests per hour), such as the output of
#'   estimate_arrival_rates(). NA rates and missing hours count as 0.
#' @param start_time,end_time Date-times such as "2022-03-01" or
#'   "2022-03-01 08:30:00" giving the window [start_time, end_time).
#' @return A tibble with columns `origin`, `destination`, and
#'   `arrival_time`, sorted by time (zero rows if there are no arrivals).
#' @examples
#' toy <- tibble(origin = "A", destination = "B", hour = 0:23, rate = 2)
#' simulate_arrivals(toy, "2022-03-01", "2022-03-02")
simulate_arrivals <- function(rates, start_time, end_time) {
  
  # 0. CHECK THE INPUT
  needed <- c("origin", "destination", "hour", "rate")
  if (!all(needed %in% names(rates))) {
    stop("`rates` must have columns: ", paste(needed, collapse = ", "))
  }
  if (any(rates$rate < 0, na.rm = TRUE)) stop("Rates cannot be negative.")
  if (!all(rates$hour %in% 0:23)) stop("`hour` must be between 0 and 23.")
  
  start_time <- as.POSIXct(start_time, tz = "UTC")
  end_time <- as.POSIXct(end_time, tz = "UTC")
  total_hours <- as.numeric(difftime(end_time, start_time, units = "hours"))
  if (is.na(total_hours) || total_hours < 0) {
    stop("end_time must be at or after start_time.")
  }
  
  # PREPARE EMPTY TABLE WITH THE RIGHT STRUCTURE
  arrivals <- tibble(origin = character(), destination = character(),
                     arrival_time = as.POSIXct(character(), tz = "UTC"))
  
  pairs <- distinct(rates, origin, destination)
  for (k in seq_len(nrow(pairs))) {
    pair <- rates |>
      filter(origin == pairs$origin[k], destination == pairs$destination[k])
    
    # the pair's 24 hourly rates (position 1 = hour 0, ..., 24 = hour 23)
    hourly <- rep(0, 24)
    hourly[pair$hour + 1] <- pair$rate
    hourly[is.na(hourly)] <- 0
    M <- max(hourly)
    if (M == 0) next # means there were no arrivals for this pair
    
    # candidates from a constant-rate process with rate M: add exponential
    # waiting times (in hours) until we pass the end of the window
    candidates <- c()
    t <- 0
    repeat {
      t <- t + rexp(1, rate = M)
      if (t >= total_hours) break
      candidates <- c(candidates, t)
    }
    if (length(candidates) == 0) next
    times <- start_time + candidates * 3600   # hours -> seconds
    
    # thinning: keep a candidate in hour h with probability hourly[h] / M
    accept_prob <- hourly[hour(times) + 1] / M
    keep <- runif(length(times)) < accept_prob
    
    new_arrivals <- tibble(origin = as.character(pairs$origin[k]),
                           destination = as.character(pairs$destination[k]),
                           arrival_time = times[keep])
    arrivals <- bind_rows(arrivals, new_arrivals)
  }
  
  arrange(arrivals, arrival_time)
}


# 3. CREATING STARTING INVENTORY BASED ON FLEET SIZE 
#    AND (optionally) SIMULATED DEMAND


#' Create a table of starting counts for each station based on a fleet size
#' 
#' @description Makes use of output from `simulate_arrivals()` to create a 
#' dataframe containing starting counts for each unique station given a fleet
#' size and a method of distribution (even or proportional). Output is designed
#' to work for the 'starting_inv' argument in the `est_bike_outcomes()` function. 
#' 
#' @param data A dataframe, ideally the direct, unaltered output of 
#' `simulate_arrivals()`. This df must contain the columns "origin", 
#' "destination", and "arrival_time," and have at least 1 row.
#' @param fleet_size The number of bikes that will be distributed across all
#' stations. This must be a numeric value greater than zero. Default fleet_size
#' is 200.
#' @param even A logical, if TRUE (the default) the fleet_size will be divided 
#' evenly across all stations. If FALSE, the proportion of trips starting from
#' each station in the input dataframe will be calculated, and the fleet_size
#' will be multiplied by this value for each station. (NOTE: All non-whole 
#' numbers will be rounded to the nearest whole number for each station, 
#' which may result in a total slightly larger or smaller then the inputted 
#' fleet_size)
#' 
#' @return A two-column dataframe with one row per unique station from input 
#' dataframe and a corresponding portion of the suggested fleet size. Output 
#' designed to be used for 'starting_inv' argument in the `est_bike_outcomes()` 
#' function.
gen_fleet_dist <- function(data, fleet_size = 200, even = TRUE) {
  
  # TESTS BASED ON SIMULATE ARRIVALS OUTPUT
  
  # checking if input is dataframe
  if (!is.data.frame(data)) {
    stop("data must be a dataframe")
  }
  
  #checking input has at least 1 row
  if (nrow(data) < 1) {
    stop("data must have at least one row")
  }
  
  # checking correct columns are in data
  if (!all(c("origin", "destination", "arrival_time") 
           %in% names(data))) {
    stop("data must contain cols 'origin', 'destination', 'arrival_time'")
  }
  
  # TESTS FOR FLEET SIZE 
  if (!is.numeric(fleet_size) |
      fleet_size < 1) {
    stop("'fleet_size' must be a number greater than 0")
  }
  
  # TESTS FOR EVEN
  if (!(even %in% c(TRUE, FALSE))) {
    stop("'even' must be TRUE or FALSE")
  }
  
  # STORING RELEVANT INFO AS VECTORS
  # unique station names between orgin and destination
  uni_stat <- unique(c(data$origin, data$destination))
  # number of unique station names
  uni_length <- length(
    unique(c(data$origin, data$destination)))
  
  # GENERATING EMPTY FUNCTION BASED ON UNIQUE STATIONS IN DATA
  bike_cum_counts <- data.frame(station = uni_stat,
                                count = rep(0, uni_length))
  
  # IF EVEN IS SET AS TRUE (DEFAULT)
  if (even == TRUE) {
    bike_cum_counts <- bike_cum_counts %>%
      # update  column
      mutate(count = round(fleet_size/n()))
    
    # IF EVEN IS SET AS FALSE
  } else {
    # calculate the proportion of trips
    # that start at each orgin station
    prop_trips <- data %>%
      # group by orgin station
      group_by(origin) %>%
      # check how many trips started at each station
      summarize(tot_trips = n()) %>% 
      # ungroup output
      ungroup() %>%
      # calculate new column thats the overall number of trips
      mutate(overall = sum(tot_trips)) %>%
      # calculate the prop of trips from each origin station 
      mutate(prop = (tot_trips/overall))
    
    # for every row in the new bike count df
    for (i in 1:nrow(bike_cum_counts)) {
      # storing cumalative counts current station locally
      stat_num <- bike_cum_counts$station[i]
      # if the current number in station is in the prop_trips tab
      if (stat_num %in% prop_trips$origin) {
        # store the proportion for the row that matches the 
        #  station number
        prop <- prop_trips$prop[prop_trips$origin == stat_num]
        # update starting counts by multiplying the fleet size
        # by the proportion of rides that started at that orgin
        # and rounding it to nearest whole number
        bike_cum_counts$count[i] <- round(fleet_size*prop)
      }
    }
  }
  return(bike_cum_counts)
}



# 4. CALCULATING OUTCOMES BASED ON SIMULATED ARRIVALS AND STARTING INVENTORY

#' Simulating trip completions given a starting inventory at each station
#' 
#' @description Uses output from `simulate_arrivals()` and `gen_fleet_dist()` to
#' determine if each customer could complete their trip based on current 
#' inventory. Returns a list with four dataframes (1. `outcomes`, 2. `end_inv`,
#' 3. `total_dis`, 4. `station_dis`) containing per-arrival rates and updated 
#' inventory for each station at each trip, the total inventory after all
#' arrivals, and calculations relating the the number of dissatisfied customers
#' for each simulation.
#' 
#' @param data A dataframe, ideally the direct, unaltered output of 
#' `simulate_arrivals()`. This df must contain the columns "origin", 
#' "destination", and "arrival_time," and have at least 1 row. Importantly,
#' the first and second column in the dataframe MUST be "origin" and 
#' "destination." 
#' @param starting_inv A dataframe, ideally the direct, unaltered output of 
#' `gen_fleet_dist()`. This df must contain the columns "station" and "count," 
#' and have at least 1 row. The "count" column must be numeric.
#' 
#' @return A list of four dataframes. 
#' 1. `outcomes`- containing per-arrival trip info and updated inventory 
#' at each station for each trip
#' 2. `end_inv`- containing the ending counts at each station, same structure as
#' starting_inv, provided it was the output of `gen_fleet_dist()`.
#' 3. `total_dis` - contains columns for the total number of trips initiated, 
#' the number, proportion, and percent of dissatisfied customers OVERALL
#' 4. `station_dis` - contains columns for the total number of trips initiated, 
#' the number, proportion, and percent of dissatisfied customers PER STATION
est_bike_outcomes <- function(data, starting_inv) {
  
  # TESTS FOR DATA BASED ON SIMULATE ARRIVALS OUTPUT
  # checking if input is dataframe
  if (!is.data.frame(data)) {
    stop("data must be a dataframe")
  }
  
  #checking input has at least 1 row
  if (nrow(data) < 1) {
    stop("data must have at least one row")
  }
  
  # checking correct columns are in data
  if (!all(c("origin", "destination", "arrival_time") 
           %in% names(data))) {
    stop("data must contain cols 'origin', 'destination', 'arrival_time'")
  }
  
  # checking that time col is a POSIX object
  if (!is.POSIXct(data$arrival_time)) {
    stop("'arrival_time' must be a POSIX object")
  }
  
  # checking that origin and destination cols are character cols
  if (!is.character(data$origin) | 
      !is.character(data$destination)) {
    stop("'origin' and 'destination' must be character columns")
  }
  
  #checking that cols 1:2 are the origin destination columns
  if (!all(names(data)[1:2] %in% c("origin", "destination"))) {
    stop("columns 1 and 2 of 'data' must be 'origin' and 'destination'")
  }
  
  
  # TESTS FOR STARTING_INV BASED ON GEN_FLEET_DIST
  # checking starting_inv is a df
  if (!is.data.frame(starting_inv)) {
    stop("'starting_inv' must be a dataframe")
  }
  
  # checking needed cols are in df
  if (!all(c("station", "count") 
           %in% names(starting_inv))) {
    stop("'starting_inv' must contain cols 'station', 'count'")
  } 
  # checking count col is numeric 
  if (!is.numeric(starting_inv$count)) {
    stop("'count' column must be numeric")
  }
  
  
  
  # PIVOTING DATA 
  # starting initial pivot and storing
  data_pivot <- pivot_longer(data, cols = c(1:2),
                             names_to = "start_or_end")
  
  # MAKING DF USABLE IN INVENTORY COUNT LOOP
  # ADDING IMPORTANT COLUMNS 
  bike_local <- data_pivot %>%
    #making the time column only correspond to the relevant time
    mutate(start_or_end = case_when(start_or_end == "origin" ~ "start",
                                    start_or_end == "destination" ~ "end")) %>%
    #where start station events count as a removal
    #and end station events count as an additon
    mutate(inventory_change = case_when(start_or_end == "start" ~ -1,
                                        start_or_end == "end" ~ 1)) %>%
    #rename the "value" column to "station" 
    rename("station" = value) %>%
    # rename the "arrival_time" column to "time"
    rename("time" = arrival_time) %>%
    # ungroup data
    ungroup() %>%
    # add empty current inventory column
    mutate(curr_inventory = 0) %>% 
    # add customer dissatisfied colum
    mutate(cust_disatis = ifelse(start_or_end == "end",
                                 NA, 0)) %>%
    #arrange data by time to keep start and end in concurrent rows
    arrange(time) %>%
    #ungroup data
    ungroup()
  
  
  # STORING INVENTORY COUNT AS NEW OBJECT
  bike_cum_counts <- starting_inv
  
  # INVENTORY FOR LOOP
  for (i in 1:nrow(bike_local)) {
    # storing the station num as an object so i can ref
    station_num <- bike_local$station[i]
    # store current station inventory as a vector
    curr_inv <- bike_cum_counts$count[
      bike_cum_counts$station == station_num]
    # if customer went to a start station and the current inv
    # was zero or less (shouldnt ever be less)
    if (bike_local$start_or_end[i] == "start" 
        && curr_inv <= 0 ) {
      # then their inventory change is set to zero
      bike_local$inventory_change[i] <- 0
      # and so is the next row (the return of that bike)
      bike_local$inventory_change[i + 1] <- 0
      # their customer disatisfied set to 1
      bike_local$cust_disatis[i] <- 1
    } 
    #updating the current count in count df
    #where the current station matches row in count df
    bike_cum_counts$count[
      bike_cum_counts$station == station_num] <- 
      curr_inv + bike_local$inventory_change[i]
    
    #updating the current inventory number based on this information
    bike_local$curr_inventory[i] <- 
      curr_inv + bike_local$inventory_change[i]
  }
  # CALCULATE DISSATISFIED STATS FOR EASIER ANALYSIS
  
  
  # saving the total number of trips INITIATED and getting the prop of total
  # customers that were dissatisfied across all initiated trips
  total_dis <- bike_local %>%
    #grouping by starting or ending designation
    group_by(start_or_end) %>%
    # filtering out ending times
    filter(start_or_end == "start") %>%
    # getting the total num of trips, num of dissatisfied customers
    # and the prop and percent dissatisfied
    summarize(total_trips = n(),
              num_dis = sum(cust_disatis),
              prop_dis = sum(cust_disatis)/ n(),
              perc_dis = (sum(cust_disatis)/ n())*100) %>%
    # drop the first col (start_or_end) for cleaner df
    select(-1) %>%
    # ungroup output to avoid errors
    ungroup()
  
  # saving the total number of trips INITIATED PER STATION 
  # and getting the prop and perc of total
  # customers that were dissatisfied at each starting station
  station_dis <- bike_local %>%
    #grouping by starting or ending designation
    group_by(station, start_or_end) %>%
    # filtering out ending times
    filter(start_or_end == "start") %>%
    # getting the total num of trips, num of dissatisfied customers
    # and the prop and percent dissatisfied
    summarize(total_trips = n(),
              num_dis = sum(cust_disatis),
              prop_dis = sum(cust_disatis)/ n(),
              perc_dis = (sum(cust_disatis)/ n())*100) %>%
    # drop the second col (start_or_end) for cleaner df
    select(-2) %>%
    # ungroup output to avoid errors
    ungroup()
  
  #RETURNING LIST 
  
  # returning a list containing 
  # 1. the outcome df of each arrival
  # 2. the ending bike counts for each station
  # 3. the num, prop, and perc of dissatisfied customers OVERALL
  # 4. the num, prop, and perc of dissatisfied customers AT EACH STATION 
  return(list(outcomes = bike_local, 
              end_inv = bike_cum_counts,
              total_dis = total_dis,
              station_dis = station_dis))
}

