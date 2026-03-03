# First, install the pacman package if you don't have it
if (!requireNamespace("pacman", quietly = TRUE)) {
  install.packages("pacman")
}

# Load multiple packages at once; pacman will install any that are missing
pacman::p_load(ggplot2, dplyr, tidyr, lubridate)

# Download the data
weather_station <- read.csv("activity04/campus_weather.csv", na.strings=c("#N/A", "NA"))
meta_data <- read.csv("activity04/meter_weather_metadata.csv")

# In-class activities ----
# Parse date in weather_station
weather_station$DateF <- mdy_hm(weather_station$Date)
weather_station$DateEST <- mdy_hm(weather_station$Date, tz="America/New_York")
weather_check <- weather_station %>% 
  filter(is.na(weather_station$DateEST)) # NAs for EST due to daylight saving time changing from 2AM to 3AM and data logged at 5AM

# Set up a time interval between the second and third rows
weather_station$DateF[2] %--% weather_station$DateF[3]
# Convert time interval in seconds
int_length(weather_station$DateF[2] %--% weather_station$DateF[3]) 

# Grab the first 10 observations
test <- weather_station$DateF[1:10]
# Remove the first observation
test[-1] 

# Create a function that checks if observations are in between 900s interval
# Arg: x --> date vector
timeCheck900 <- function(x)
{
  # Create intervals
  intervals <- x[-length(x)] %--% x[-1]
  interval_times <- int_length(intervals)
  # Subset intervals that do not have 900s
  intervals[interval_times != 900]
}

length(timeCheck900(weather_station$DateF))

# Combine all soil .csv files
# Get a list of file names
soilFiles <- list.files("activity04/soil/")
soilList <- list()

# Read in all csv files in soilFiles
for(i in 1:length(soilFiles)) {
  soilList[[i]] <- read.csv(paste0("activity04/soil/", soilFiles[i]))
}

# Append all rows across all csv files
soilData <- do.call("rbind", soilList)

# Calculate a moving average for air temperature
airMA <- numeric()

for(i in 8:length(weather_station$AirTemp))
{
  airMA[i] <- mean(weather_station$AirTemp[(i-7):i])
}

weather_station$air_MA <- airMA

# Make sure timezone (UTC) matches between data and interpret time via local timezone
# In-class prompts ----
# Prompt 1
# Only get the observations in January 2022
air_temp2022 <- weather_station %>%
  filter(year(DateF) == 2022 & month(DateF) == 1)

airMA2022 <- numeric()
# Calculate a rolling average every 8 15 minute interval
for(i in 8:length(air_temp2022$AirTemp))
{
  airMA2022[i] <- mean(air_temp2022$AirTemp[(i-7):i])
}

# Append the moving average with weather_station
air_temp2022$air_MA <- airMA2022

# Make a plot of the 15 minute air temperature and the rolling average
ggplot(air_temp2022, aes(x = DateEST, y = air_MA)) +
  geom_line() +
  labs(
    x = "Date",
    y = "Temperature (Celsius)",
    title = "Rolling Average of 15 Minute Air Temperature"
  )


# Homework ----
# Question 2
# Create a column that indicates if the battery voltage falls below 8.5 Volts
weather_station$failed_batt_volt <- ifelse(
  weather_station$BatVolt < 8.5, FALSE,
  TRUE
)
# Question 3
# Create a function that returns any observations that satisfies any of the
# following conditions about solar radiation and air temperature
check_unrealistic_airtemp_and_solar_rad <- function(data) {
  return( data %>%
    filter(
      SolRad < 0,
      SolRad > 1,100,
      AirTemp < -34,
      AirTemp > 32
    )
  )
}

# Question 4
# Get data from January to March in 2021
winter_air_temp2021 <- weather_station %>%
  filter(
    month(DateEST) >= 1 & month(DateEST) <= 3,
    year(DateEST) == 2021
  )

# Plot winter air temperature in Jan-Mar 2021
ggplot(winter_air_temp2021, aes(x = DateEST, y = AirTemp)) +
  geom_line() +
  labs(
    x = "Date",
    y = "Air Temperature (Celsius)",
    title = "Winter Air Temperatures in Jan-Mar of 2021"
  )

# Question 5
# Get observations that are between March and April in 2021
tot_daily_precip_mar_april_2021 <- weather_station %>%
  filter(
    year(DateEST) == 2021,
    month(DateEST) >= 3 & month(DateEST) <= 4,
  )

# Loop through all observations 
for (i in 1:length(tot_daily_precip_mar_april_2021$AirTemp)) {
  # Get the current air temperature
  curr_air_temp <- tot_daily_precip_mar_april_2021$AirTemp[i]
  
  # Convert from Celsius to Faranheit
  curr_air_temp_F <- (curr_air_temp * (9/5)) + 32
  # Convert to NA if curr_air_temp < 35 F
  if (curr_air_temp_F < 35) {
    tot_daily_precip_mar_april_2021$AirTemp[i] <- NA
  }
}

# Calculate how many NAs
sum(is.na(tot_daily_precip_mar_april_2021$AirTemp))

# Question 6
# Combine all soil .csv files
# Get a list of file names
soilFiles <- list.files("activity04/soil/")
soilList <- list()

# Read in all csv files in soilFiles
for(i in 1:length(soilFiles)) {
  soilList[[i]] <- read.csv(paste0("activity04/soil/", soilFiles[i]))
}

# Append all rows across all csv files
soilData <- do.call("rbind", soilList)

# Convert soilData's Timestamp into DateTime format
soilData$TimestampF <- ymd_hm(soilData$Timestamp)
soilData$Timestamp_EST <- ymd_hm(soilData$Timestamp, tz = "America/New_York")
# Create a function that checks if observations are in between a certain time
# interval
# Arg: x --> date vector
#      t --> user specified time interval (seconds)
timeCheck <- function(x, t)
{
  # Create intervals
  intervals <- x[-length(x)] %--% x[-1]
  interval_times <- int_length(intervals)
  # Subset intervals that do not have t
  intervals[interval_times != t]
}

timeCheck(soilData$TimestampF, 3600)

# Check how many observations that do not fall within the time interval
length(timeCheck(soilData$TimestampF, 3600))
