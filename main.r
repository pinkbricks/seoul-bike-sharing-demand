# Load data
data <- read.csv("SeoulBikeData.csv", fileEncoding = "latin1")

# read the data and check the structure
str(data)

# convert the Date column to Date type
data$Date <- as.Date(data$Date, format = "%d/%m/%Y")


names(data)

names(data) <- tolower(names(data))

# remove the trailing spaces and periods
names(data) <- gsub("\\s+|\\.+$", "", names(data))

names(data)

# replace the periods in the column names with underscores
names(data) <- gsub("\\.+", "_", names(data))
names(data)

# check for missing values
sum(is.na(data))

# check for duplicates
sum(duplicated(data))


# combine the date and hour columns into a single datetime column
data$datetime <- as.POSIXct(paste(data$date, data$hour), format = "%Y-%m-%d %H", tz="Asia/Seoul")

# chronological order of the data
data <- data[order(data$datetime), ]

# plot the time series of the number of bikes rented over time (hourly data)
library(ggplot2)
plot(
  data$datetime,
  data$rented_bike_count,
  type = "l",
  xlab = "Date",
  ylab = "Bikes rented",
  main = "Hourly bike rentals in Seoul",
  col = "deeppink"
)

# the above plot is too dense, so I aggregateD the data to daily rentals and plot that instead

# Average bike rentals for each hour across the dataset
hourly_avg <- aggregate(
  rented_bike_count ~ hour,
  data = data,
  FUN = mean
)

hourly_avg <- hourly_avg[order(hourly_avg$hour), ]

# Plot the average daily profile
ggplot(hourly_avg, aes(x = hour, y = rented_bike_count)) +
  geom_line(color = "deeppink") +
  geom_point(color = "deeppink") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    x = "Hour of day",
    y = "Average bikes rented",
    title = "Average hourly bike rentals"
  ) +
  theme_classic()

# forecast the number of bikes rented in the next hour using ml

# feature engineering: create lag features for the past  hours backshift
# lag would be the last 3 hours of bike rentals today and the target hour for yesterday's rentals
# For an 11 a.m. target, the features are 10 a.m., 9 a.m., 8 a.m., and 11 a.m. yesterday.

make_rental_lags <- function(data) {
    # stores the hourly differences between each pair of consecutive timestamps
    gaps <- as.numeric(diff(data$datetime), units = "hours")
    
    if (anyNA(data$datetime) || any(gaps != 1)) {
        stop("Data must be continuous hourly data without missing hours.")
    }

    data |> dplyr::mutate(
        datetime,
        lag_1 = dplyr::lag(rented_bike_count, 1),
        lag_2 = dplyr::lag(rented_bike_count, 2),
        lag_3 = dplyr::lag(rented_bike_count, 3),
        same_hour_yesterday = dplyr::lag(rented_bike_count, 24),
        temperature_lag_1 = dplyr::lag(temperature_c, 1),
    )
}

lagged_data <- make_rental_lags(data)

# check the date range of the data to see how to split the data into training and testing sets
range(data$datetime) # its a one year span "2017-12-01 00:00:00 KST" "2018-11-30 23:00:00 KST"

# training set - dec-aug
# validation test set - sep-oct

# test set - nov
validation_start <- as.POSIXct(
  "2018-09-01 00:00:00", tz = "Asia/Seoul"
)

test_start <- as.POSIXct(
  "2018-11-01 00:00:00", tz = "Asia/Seoul"
)

# training set
train_data <- data[data$datetime < validation_start, ]

# validation set
validation_data <- data[data$datetime >= validation_start & data$datetime < test_start, ]

# test set
test_data <- data[data$datetime >= test_start, ]

range(train_data$datetime)
range(validation_data$datetime)
range(test_data$datetime)


# temperature scatter plot
ggplot(train_data, aes(x = temperature_c, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  labs(
    x = "Temperature (°C)",
    y = "Bikes rented",
    title = "Bike rentals vs Temperature"
  ) +
  theme_classic()
