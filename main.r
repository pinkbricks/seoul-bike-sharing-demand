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

# there's a clear relationship between temperature and bike rentals. we don't have the forecasted weather data for the test set but we include the previous hour's temperatures.


table(train_data$holiday, useNA = "ifany")

train_data |>
  dplyr::group_by(holiday) |>
  dplyr::summarise(
    observations = dplyr::n(),
    mean_rentals = mean(rented_bike_count, na.rm = TRUE),
    median_rentals = median(rented_bike_count, na.rm = TRUE)
  )

ggplot(train_data, aes(x = holiday, y = rented_bike_count)) +
  geom_boxplot(fill = "plum", color = "black") +
  labs(
    title = "Bike rentals by holiday status",
    x = "Holiday status",
    y = "Bikes rented"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))

# the number of bikes rented is lower on holidays.

table(train_data$seasons, useNA = "ifany")

train_data |>
  dplyr::group_by(seasons) |>
  dplyr::summarise(
    observations = dplyr::n(),
    mean_rentals = mean(rented_bike_count, na.rm = TRUE),
    median_rentals = median(rented_bike_count, na.rm = TRUE)
  )

# check seasonal relationship with bike rentals.
ggplot(train_data, aes(x = seasons, y = rented_bike_count)) +
  geom_boxplot(fill = "plum", color = "black") +
  labs(
    title = "Bike rentals by season",
    x = "Season",
    y = "Bikes rented"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))
# the number of bikes rented is lower in winter and highest in summer.

# create a weekend indicator variable
# Monday = 1, ..., Saturday = 6, Sunday = 7
train_data$weekend <- ifelse(
  format(train_data$datetime, "%u", tz = "Asia/Seoul") %in% c("6", "7"),
  1, 0
)

# higher hourly rentals on weekdays than weekends.
train_data |>
  dplyr::group_by(weekend) |>
  dplyr::summarise(
    observations = dplyr::n(),
    mean_rentals = mean(rented_bike_count, na.rm = TRUE),
    median_rentals = median(rented_bike_count, na.rm = TRUE)
  )
# the number of bikes rented is higher on weekdays than weekends but this is a summary that could be hiding hourly patterns

# compare weekday and weekend hourly patterns
hourly_by_weekend <- train_data |>
  group_by(hour, weekend) |>
  summarise(
    mean_rentals = mean(rented_bike_count, na.rm = TRUE),
    .groups = "drop"
  ) |>
  mutate(
    day_type = factor(
      weekend,
      levels = c(0, 1),
      labels = c("Weekday", "Weekend")
    )
  )

# the relationship between hour of the day and average bike rentals is different for weekdays and weekends. On weekdays, there are two peaks in bike rentals: one in the morning (around 8 a.m.) and another in the evening (around 6 p.m.). On weekends, there is no single peak
# i think an interaction term between hour and weekend would be useful in the model to capture this difference.
ggplot(hourly_by_weekend,
       aes(x = hour, y = mean_rentals, color = day_type)) +
  geom_line(linewidth = 1) +
  geom_point(size = 2) +
  scale_x_continuous(breaks = 0:23) +
  scale_color_manual(
    values = c("Weekday" = "#7B2CBF", "Weekend" = "#E75480")
  ) +
  labs(
    title = "Hourly bike rentals: weekdays and weekends",
    x = "Hour of day",
    y = "Average bikes rented",
    color = "Day type"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))

# check snowfall and rainfall relationships with bike rentals
ggplot(train_data, aes(x = snowfall_cm, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  labs(
    x = "Snowfall (cm)",
    y = "Bikes rented",
    title = "Bike rentals vs Snowfall"
  ) +
  theme_classic()

# this plot shows that the number of bikes rented is way lower when there is snowfall. The same is true for rainfall, as shown in the plot below.
ggplot(train_data, aes(x = rainfall_mm, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  labs(
    x = "Rainfall (mm)",
    y = "Bikes rented",
    title = "Bike rentals vs Rainfall"
  ) +
  theme_classic()
# one way to model the effect of snowfall and rainfall is to create indicator variables for whether there was any snowfall or rainfall in the past hour. 
# This way, we can capture the effect of these weather conditions on bike rentals without having to worry about the exact amount of snowfall or rainfall.
# i can also use the previous hour's snowfall and rainfall as features in the model.
# check the relationship between humidity and bike rentals
ggplot(train_data, aes(x = humidity, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  labs(     
    x = "Humidity (%)",
    y = "Bikes rented",
    title = "Bike rentals vs Humidity"
  ) +
  theme_classic()

ggplot(train_data, aes(x = humidity, y = rented_bike_count)) +
        geom_point(color = "deeppink", alpha = 0.3) +
        geom_smooth(method = "loess", color = "purple4", se = FALSE) +
  labs(
    title = "Bike rentals and humidity",
    x = "Humidity (%)",
    y = "Bikes rented"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))


# the humidity curve shows that the rentals rise slightly up to round 60% then fall more noticeably. I could testa feature based on humidity > 60%
# Or a feature that tests how far above 60% humidity is.

# checking for multicollinearity between temp and huidity (its at 0.2 so weak positive linear relationship between the two variables)
cor(
  train_data$temperature_c,
  train_data$humidity,
  use = "complete.obs"
)
# I'll start by using previous-hour phumidiry and then also test humidity above 60


# include hour, holiday, weekend, holiday, and the hour–weekend term, plus rental lag for baseline model

names(train_data)

# check visibility and wind speed relationships with bike rentals
ggplot(train_data, aes(x = visibility_10m, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.3) +
  geom_smooth(method = "loess", color = "purple4", se = FALSE) +
  labs(
    title = "Bike rentals and visibility",
    x = "Visibility (10 m)",
    y = "Bikes rented"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))
# average rentals rise as visibility increases but it levels off at 1000 units. 
# i could cap the previous_hour visibility at 1000 and let the model learn the linear relationship up to that point.
# i can compare visibility_lag_1 and visibility_capped.

# the data definitely has a cutoff at 2000 and the relationship is linear.

# wind speed with curve
ggplot(train_data, aes(x = wind_speed_m_s, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  geom_smooth(method = "loess", color = "purple4", se = FALSE) +
  labs(
    x = "Wind speed (m/s)",
    y = "Bikes rented",
    title = "Bike rentals vs Wind speed"
  ) +
  theme_classic()
# can start with previous hour wind speed.

# check dew point temperature relationship with bike rentals
ggplot(train_data, aes(x = dew_point_temperature_c, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  geom_smooth(method = "loess", color = "purple4", se = FALSE) +
  labs(
    x = "Dew point temperature (°C)",  
    y = "Bikes rented",
    title = "Bike rentals vs Dew point temperature"
  ) +
  theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))
# definitely not a linear relationship
# high dewpoint indicate more moisture in the air
# rentals rise with dew point temperature up to around 14°C and then fall off.

# its highly correlated with temperature so i will not include it in the model
cor(
  train_data[, c("dew_point_temperature_c", "temperature_c", "humidity")],
  use = "complete.obs"
)

names(train_data)

# check solar radiation relationship with bike rentals
ggplot(train_data, aes(x = solar_radiation_mj_m2, y = rented_bike_count)) +
  geom_point(color = "deeppink", alpha = 0.5) +
  geom_smooth(method = "loess", color = "purple4", se = FALSE) +
  labs(
    x = "Solar radiation (MJ/m²)",
    y = "Bikes rented",
    title = "Bike rentals vs Solar radiation"
  ) + theme_classic() +
  theme(plot.title = element_text(hjust = 0.5))


cor(
  train_data[, c("solar_radiation_mj_m2", "temperature_c", "humidity")],
  use = "complete.obs"
)
