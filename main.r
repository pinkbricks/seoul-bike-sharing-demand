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
