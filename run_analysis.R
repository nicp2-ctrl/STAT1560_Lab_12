################################################################################
# RUNNING ANALYSIS ON 100 AND 200 DAY SIMULATIONS
# steps 1-3 are performed once for all subsequent analyses

################################################################################
# 1. LOAD IN DATA AND PACKAGES

# pulling functions from bike functions file
source("https://github.com/nicp2-ctrl/STAT1560_Lab_12/blob/main/bike_functions.R")


# Ensure you have the appropriate packages installed
# Check README for all necessary packages

# import data and assign it the name "bike"
bike <- read.csv("sample_bike.csv")

# look at column names in data format
head(bike)


################################################################################
# 2. DATA CLEANING AND PREPPING FOR ESTIMATE_ARRIVAL_RATES

# CLEANING AND EXAMINING DATA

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

################################################################################
# 3. ESTIMATING RATES BASED ON SAMP DATA

# Estimating rates for duration of sample data
bike_rate <- estimate_arrival_rates(bike, 
                                    window_start = "2022-02-16 00:00:00",
                                    window_end = "2022-02-22 00:00:00")
# check output
head(bike_rate)



################################################################################
# 4. 100 DAY ANALYSIS

# 4A. SETTING FLEET SIZE AND OBS PERIOD AND SIMULATING ARRIVALS

# set seed
set.seed(1560)

# Setting fleet size and number of days
# This is performed only once and works for both types of fleet distributions
## even and proportional

# if you would prefer a different fleet size or day number, change here
fleet_size <- 200
num_days <- 100

#start date can remain the same, it should not impact our arrivals
start_date <- as.POSIXct("2024-01-01")

# end date is the start date plus our defined number of days 
end_date <- start_date + days(num_days)


# SIMULATING ARRIVALS
# given estimated rates, this is done once for both even and prop fleet dist
bike_100_day <- simulate_arrivals(bike_rate,
                                start_time = start_date,
                                end_time = end_date)

# check estimation output 
#for beginning of time frame, making sure date is consistent
head(bike_100_day)
#for the end of time frame, making sure date is consistent
tail(bike_100_day)


# 4B. SIMULATING EVEN FLEET DIST FOR 100 DAYS

# 100 DAYS, EVEN DISTRIBUTION
# DETERMINING STARTING INVENTORY
start_inv100 <- gen_fleet_dist(bike_100_day, 
                               fleet_size = fleet_size,
                               even = TRUE)
head(start_inv100)

# SIMULATING OUTCOMES BASED ON STARTING INVENTORY AND OUTCOMES
res_100_list_even <- est_bike_outcomes(bike_100_day, 
                                  starting_inv = start_inv100)

# saving results list as individual dfs
# outcomes
even_100_outcomes <- res_100_list_even$outcomes
#even_100_outcomes

#ending inventory
even_100_endinv <- res_100_list_even$end_inv
even_100_endinv

# total dissatis stats
even_100_totaldis <- res_100_list_even$total_dis
even_100_totaldis

# station dissatis stats
even_100_stationdis <- res_100_list_even$station_dis
even_100_stationdis


# 4C. SIMULATING PROPORTIONAL FLEET DIST FOR 100 DAYS

# 100 DAYS PROPORTIONAL STARTING DIST

# DETERMINING STARTING INVENTORY
start_inv100prop <- gen_fleet_dist(bike_100_day, 
                                   fleet_size = fleet_size,
                                   even = FALSE)
head(start_inv100prop)

# SIMULATING OUTCOMES BASED ON STARTING INVENTORY AND OUTCOMES
res_100_list_prop <- est_bike_outcomes(bike_100_day, 
                                       starting_inv = start_inv100prop)

# saving results list as individual dfs
# outcomes
prop_100_outcomes <- res_100_list_prop$outcomes
#prop_100_outcomes

#ending inventory
prop_100_endinv <- res_100_list_prop$end_inv
prop_100_endinv

# total dissatis stats
prop_100_totaldis <- res_100_list_prop$total_dis
prop_100_totaldis

# station dissatis stats
prop_100_stationdis <- res_100_list_prop$station_dis
prop_100_stationdis



################################################################################
# 5. 100 DAY ANALYSIS

# 5A. SETTING FLEET SIZE AND OBS PERIOD AND SIMULATING ARRIVALS

# Setting fleet size and number of days
# This is performed only once and works for both types of fleet distributions
## even and proportional

# if you would prefer a different fleet size or day number, change here
fleet_size <- 200
num_days <- 200

#start date can remain the same, it should not impact our arrivals
start_date <- as.POSIXct("2024-01-01")

# end date is the start date plus our defined number of days 
end_date <- start_date + days(num_days)



# SIMULATING ARRIVALS
# Simulating arrivals given arrival rates
bike_200_day <- simulate_arrivals(bike_rate,
                                start_time = start_date,
                                end_time = end_date)

# check estimation output 
#for beginning of time frame, making sure date is consistent
head(bike_200_day)
#for the end of time frame, making sure date is consistent
tail(bike_200_day)


# 5B. SIMULATING EVEN FLEET DIST FOR 200 DAYS

# 200 DAYS, EVEN DISTRIBUTION
# DETERMINING STARTING INVENTORY
start_inv200 <- gen_fleet_dist(bike_200_day, 
                               fleet_size = fleet_size,
                               even = TRUE)
head(start_inv200)

# SIMULATING OUTCOMES BASED ON STARTING INVENTORY AND OUTCOMES
res_200_list <- est_bike_outcomes(bike_200_day, 
                                  starting_inv = start_inv200)

# saving results list as individual dfs
# outcomes
even_200_outcomes <- res_200_list$outcomes
even_200_outcomes

#ending inventory
even_200_endinv <- res_200_list$end_inv
even_200_endinv

# total dissatis stats
even_200_totaldis <- res_200_list$total_dis
even_200_totaldis

# station dissatis stats
even_200_stationdis <- res_200_list$station_dis
even_200_stationdis


# 5C. SIMULATING PROPORTIONAL FLEET DIST FOR 200 DAYS


# 200 DAYS PROPORTIONAL STARTING DIST

# 200 DAYS, EVEN DISTRIBUTION
# DETERMINING STARTING INVENTORY
start_inv200prop <- gen_fleet_dist(bike_200_day, 
                                   fleet_size = fleet_size,
                                   even = FALSE)
head(start_inv200prop)

# SIMULATING OUTCOMES BASED ON STARTING INVENTORY AND OUTCOMES
res_200_list_prop <- est_bike_outcomes(bike_200_day, 
                                       starting_inv = start_inv200prop)

# saving results list as individual dfs
# outcomes
prop_200_outcomes <- res_200_list_prop$outcomes
prop_200_outcomes

#ending inventory
prop_200_endinv <- res_200_list_prop$end_inv
prop_200_endinv

# total dissatis stats
prop_200_totaldis <- res_200_list_prop$total_dis
prop_200_totaldis

# station dissatis stats
prop_200_stationdis <- res_200_list_prop$station_dis
prop_200_stationdis



################################################################################
# 6. ANALYZING RESULTS

# 6A. ANALYZING TOTAL NUMBER OF DISSATISFIED CUST FOR EACH SIM

# CLEANING DATA FOR EACH SIM
# adding labels to each row so i know which is which
even_100_totaldis <- even_100_totaldis %>%
  mutate(day_dist = "100 Days Evenly Distributed") %>%
  mutate(days = "100 Days") 

prop_100_totaldis <- prop_100_totaldis %>%
  mutate(day_dist = "100 Days Proportionally Distributed") %>%
  mutate(days = "100 Days")

even_200_totaldis <- even_200_totaldis %>%
  mutate(day_dist = "200 Days Evenly Distributed") %>%
  mutate(days = "200 Days") 

prop_200_totaldis <- prop_200_totaldis %>%
  mutate(day_dist = "200 Days Proportionally Distributed") %>%
  mutate(days = "200 Days")

# COMBINING INTO ONE DF
all_tot_dis <- rbind(even_100_totaldis, prop_100_totaldis,
                     even_200_totaldis, prop_200_totaldis)

# CREATING A NICE LOOKING TABLE
tab_all_tot_dis <- all_tot_dis %>%
  gt() %>%
  # adding title
  tab_header(title = "Customers Dissatisfied in Each Simulation") %>%
  # adding commas to num of trips and dissatisfied cust
  fmt_number(columns = c(total_trips, num_dis), 
             decimals = 0) %>%
  # adding a % sign to percent column
  fmt_percent(columns = perc_dis,
              decimals = 2,
              scale_values = FALSE) %>%
  # rounding prop column to 4 decimal places
  fmt_number(columns = prop_dis, 
             decimals = 4) %>%
  # changing labels to be prettier
  cols_label(total_trips = "Total Trips",
             num_dis = "Num of Customers Dissatisfied",
             perc_dis = "Percent Dissatisfied",
             prop_dis = "Proportion Dissatisfied",
             day_dist = "Days Obs and Fleet Distribution",
             days = "Days Observed")

# if you want to check output, uncomment below
#tab_all_tot_dis

# saving object 
gtsave(tab_all_tot_dis, 
       filename = "total_dis_tab.png")



# RUNNING PROP TESTS TO SEE IF PROPS ARE SIGNIFICANTLY DIFF FROM EACHOTHER

#running prop.tests with each different number of obs days
# 100 days
prop_test_100 <- prop.test(x = c(even_100_totaldis$num_dis, 
                prop_100_totaldis$num_dis),
          n = c(even_100_totaldis$total_trips, 
                prop_100_totaldis$total_trips))

# checking for significance
# interpret with caution, sample size is very large
# may not be substantively significant
prop_test_100$p.value

# 200 days
even_100_totaldis
prop_100_totaldis
prop_test_200 <- prop.test(x = c(even_200_totaldis$num_dis, 
                prop_200_totaldis$num_dis),
          n = c(even_200_totaldis$total_trips, 
                prop_200_totaldis$total_trips))

# checking for significance
# interpret with caution, sample size is very large
# may not be substantively significant
prop_test_200$p.value




# CREATING BAR GRAPH WITH PERCENTAGES TO COMPARE ALL

# trying a ggplot bar graph for totals
#saving pretty colors
mycolors <- c("#0074D9", "#B10DC9")

# geom_col graph
total_dis_bar <- ggplot(all_tot_dis) +
  # creating geom_col obj so i can get a bar graph w my data
  # filling w number of days observed
  geom_col(aes(x = day_dist, y = perc_dis, fill = days), 
           color = "black") +
  # making limits to 100 because it makes more sense for showing percentages
  scale_y_continuous(limits = c(0,100), 
                     name = "Percent of Customers Dissatisfied") +
  # labeling axes
  labs(title = "Percent of Customers who were Dissatisfied", 
       subtitle = "Within Each Number of Days Observed and Fleet Distribution",
       x = "Days Observed and Fleet Distribution") +
  # Labeling legend and changing fill colors
  scale_fill_manual(name = "Number of Days", 
                    values = mycolors) +
  # setting theme
  theme_bw()

# uncomment to check output, bars might be cluttered
#total_dis_bar

# save image to more easily parse out axes
ggsave("total_dissat_bar.png", plot = total_dis_bar, 
       width = 10, height = 5, units = "in")





# 6B. ANALYZING TOTAL NUMBER OF DISSATISFIED CUST FOR EACH STATION

# looking at each stations change
# labeling each outcome row for easier sorting
even_100_stationdis <- even_100_stationdis %>%
  mutate(day_dist = "100 Days Evenly Distributed") %>%
  mutate(days = "100 Days")

prop_100_stationdis <- prop_100_stationdis %>%
  mutate(day_dist = "100 Days Proportionally Distributed") %>%
  mutate(days = "100 Days") 

even_200_stationdis <- even_200_stationdis %>%
  mutate(day_dist = "200 Days Evenly Distributed") %>%
  mutate(days = "200 Days")

prop_200_stationdis <- prop_200_stationdis %>%
  mutate(day_dist = "200 Days Proportionally Distributed") %>%
  mutate(days = "200 Days") 

# combing all dfs into one df
all_stat_dis <- rbind(even_100_stationdis, prop_100_stationdis,
                      even_200_stationdis, prop_200_stationdis)
all_stat_dis

# Creating nice looking table 
tab_all_stat_dis <- all_stat_dis %>%
  gt(groupname_col = "station") %>%
  # adding title and subtitle
  tab_header(title = "Customers Dissatisfied in Each Simulation",
             subtitle = "By Station") %>%
  # adding commas to num of trips and dissatisfied cust
  fmt_number(columns = c(total_trips, num_dis), 
             decimals = 0) %>%
  # adding a % sign to percent column
  fmt_percent(columns = perc_dis,
              decimals = 2,
              scale_values = FALSE) %>%
  # rounding prop column to 4 decimal places
  fmt_number(columns = prop_dis, 
             decimals = 4) %>%
  # changing labels to be prettier
  cols_label(total_trips = "Total Trips",
             num_dis = "Num of Customers Dissatisfied",
             perc_dis = "Percent Dissatisfied",
             prop_dis = "Proportion Dissatisfied",
             day_dist = "Days Obs and Fleet Distribution",
             days = "Days Observed")

# uncomment to check output
#tab_all_stat_dis

# saving object 
gtsave(tab_all_stat_dis, 
       filename = "station_dis_tab.png")



# USING TILE PLOT TO LOOK FOR ANY STATION BY STATION CHANGES OVERTIME

# Creating a tile plot with station by station data
stat_dis_plot <- ggplot(all_stat_dis) +
  # setting x to station num, setting y to the dist strategy/ day count,
  # and setting the fill to the perc of customers at each station who were
  # dissatisfied
  geom_tile(aes(x = station, y = day_dist, fill = perc_dis),
            colour = "white") +
  # labeling axes
  labs(title = "Percent of Customers who were Dissatisfied at Each Station",
       subtitle = "Within Each Number of Days Observed and Fleet Distribution",
       x = "Station",
       y = "Days Observed and Fleet Distribution") +
  # Reversing color order so it makes more visual sense
  scale_fill_continuous(name = "Pct Dissatisfied",
                        transform = "reverse") +
  # wrapping the y axis labels
  scale_y_discrete(labels = label_wrap(15)) +
  #setting theme
  theme_bw()

# uncomment to check output, might be crunched
# recommend saving with size pre-defined
#stat_dis_plot

ggsave("stat_dis_tile_plot.png", plot = stat_dis_plot,
       width = 10, height = 5, units = "in")







