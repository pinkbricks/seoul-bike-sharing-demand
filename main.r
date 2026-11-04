# install.packages("dplyr")
# install.packages("ggplot2")
# install.packages("tidymodels")
library(dplyr)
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

# # Can't use seasons as a feature because the model doesn't see autumn in the training data
# # I will have to use rolling time-based validatation 
# table(train_data$seasons)
# table(validation_data$seasons)
# table(test_data$seasons)

library(tidymodels)

# Put the observations in time order

# Check that each row is exactly one hour after the previous row
hour_gaps <- as.numeric(diff(data$datetime), units = "hours")

if (anyNA(data$datetime) || any(hour_gaps != 1)) {
  stop("datetime must contain valid, unique, consecutive hours.")
}

# Create the lags before splitting so each fold keeps its earlier history
lagged_data <- data |>
  dplyr::mutate(
    lag_1 = dplyr::lag(rented_bike_count, 1),
    lag_2 = dplyr::lag(rented_bike_count, 2),
    lag_3 = dplyr::lag(rented_bike_count, 3),
    same_hour_yesterday = dplyr::lag(rented_bike_count, 24),

    temperature_lag_1 = dplyr::lag(temperature_c, 1),
    rain_lag_1 = as.integer(dplyr::lag(rainfall_mm, 1) > 0),
    snow_lag_1 = as.integer(dplyr::lag(snowfall_cm, 1) > 0),

    visibility_lag_1 = dplyr::lag(visibility_10m, 1),
    visibility_capped = pmin(visibility_lag_1, 1000),

    weekend = as.integer(
      format(datetime, "%u", tz = "Asia/Seoul") %in% c("6", "7")
    )
  )

# Keep the columns needed for these three models
model_columns <- c(
  "rented_bike_count", "datetime",
  "hour", "weekend", "holiday",
  "lag_1", "lag_2", "lag_3",
  "same_hour_yesterday", "temperature_lag_1",
  "snow_lag_1", "visibility_capped"
)

model_data <- lagged_data |>
  dplyr::select(dplyr::all_of(model_columns)) |>
  dplyr::mutate(
    hour = factor(hour, levels = 0:23),
    weekend = factor(weekend, levels = c(0, 1)),
    holiday = factor(
      holiday,
      levels = c("No Holiday", "Holiday")
    )
  )

nov_start <- as.POSIXct("2018-11-01", tz = "Asia/Seoul")

# Use the same complete rows for all three models
development_data <- model_data |>
  dplyr::filter(datetime < nov_start) |>
  dplyr::filter(
    dplyr::if_all(dplyr::all_of(model_columns), ~ !is.na(.x))
  )

# Save November for the final test
test_data <- model_data |>
  dplyr::filter(datetime >= nov_start)

# Validate on June, July, August, and September–October
validation_starts <- as.POSIXct(
  c("2018-06-01", "2018-07-01", "2018-08-01", "2018-09-01"),
  tz = "Asia/Seoul"
)

validation_ends <- as.POSIXct(
  c("2018-07-01", "2018-08-01", "2018-09-01", "2018-11-01"),
  tz = "Asia/Seoul"
)

# Each fold trains on everything before its validation period
splits <- lapply(seq_along(validation_starts), function(i) {
  indices <- list(
    analysis = which(
      development_data$datetime < validation_starts[i]
    ),
    assessment = which(
      development_data$datetime >= validation_starts[i] &
        development_data$datetime < validation_ends[i]
    )
  )

  rsample::make_splits(indices, data = development_data)
})

time_folds <- rsample::manual_rset(
  splits,
  ids = paste0("fold_", seq_along(splits))
)

time_folds

# Use linear regression for all three models
lr_spec <- parsnip::linear_reg() |>
  parsnip::set_engine("lm")

baseline_formula <- rented_bike_count ~
  hour * weekend +
  holiday +
  lag_1 + lag_2 + lag_3 +
  same_hour_yesterday + temperature_lag_1

# Check whether adding previous-hour snow improves the baseline
snow_formula <- update(
  baseline_formula,
  . ~ . + snow_lag_1
)

# Test capped visibility as a separate addition to the baseline
visibility_formula <- update(
  baseline_formula,
  . ~ . + visibility_capped
)

# Pair each feature formula with the regression model
baseline_workflow <- workflows::workflow() |>
  workflows::add_model(lr_spec) |>
  workflows::add_formula(baseline_formula)

snow_workflow <- workflows::workflow() |>
  workflows::add_model(lr_spec) |>
  workflows::add_formula(snow_formula)

visibility_workflow <- workflows::workflow() |>
  workflows::add_model(lr_spec) |>
  workflows::add_formula(visibility_formula)

my_metrics <- yardstick::metric_set(
  yardstick::mae,
  yardstick::rmse
)

set.seed(123)

# Train each model separately within every fold
baseline_results <- tune::fit_resamples(
  baseline_workflow,
  resamples = time_folds,
  metrics = my_metrics
)

snow_results <- tune::fit_resamples(
  snow_workflow,
  resamples = time_folds,
  metrics = my_metrics
)

visibility_results <- tune::fit_resamples(
  visibility_workflow,
  resamples = time_folds,
  metrics = my_metrics
)

# Look at each fold to see whether improvements are consistent
all_results <- dplyr::bind_rows(
  "Baseline LR" = tune::collect_metrics(
    baseline_results, summarize = FALSE
  ),
  "LR + snow" = tune::collect_metrics(
    snow_results, summarize = FALSE
  ),
  "LR + capped visibility" = tune::collect_metrics(
    visibility_results, summarize = FALSE
  ),
  .id = "model"
) |>
  dplyr::arrange(id, .metric, model)

all_results

# Compare the average scores, giving each fold equal weight
aggregate_results <- dplyr::bind_rows(
  "Baseline LR" = tune::collect_metrics(baseline_results),
  "LR + snow" = tune::collect_metrics(snow_results),
  "LR + capped visibility" = tune::collect_metrics(visibility_results),
  .id = "model"
)

aggregate_results # baseline still beats the other models

# Trying random forest

# Install ranger
if (!requireNamespace("ranger", quietly = TRUE)) {
  install.packages("ranger")
}

# Starting with these settings for the forest
rf_spec <- parsnip::rand_forest(
  trees = 500,
  mtry = 3,
  min_n = 10
) |>
  parsnip::set_engine("ranger") |>
  parsnip::set_mode("regression")


# Use the baseline predictors
# The trees can learn hour–weekend interactions themselves so not including that interaction term
rf_formula <- rented_bike_count ~
  hour + weekend + holiday +
  lag_1 + lag_2 + lag_3 +
  same_hour_yesterday + temperature_lag_1


rf_workflow <- workflows::workflow() |>
  workflows::add_model(rf_spec) |>
  workflows::add_formula(rf_formula)

# Fit and evaluate on the same time-ordered folds
set.seed(123)

rf_results <- tune::fit_resamples(
  rf_workflow,
  resamples = time_folds,
  metrics = my_metrics
)

# Compare average fold scores
rf_comparison <- dplyr::bind_rows(
  "Baseline LR" = tune::collect_metrics(baseline_results),
  "Random forest" = tune::collect_metrics(rf_results),
  .id = "model"
)

rf_comparison

# Check whether the difference is consistent across folds
rf_fold_results <- dplyr::bind_rows(
  "Baseline LR" = tune::collect_metrics(
    baseline_results, summarize = FALSE
  ),
  "Random forest" = tune::collect_metrics(
    rf_results, summarize = FALSE
  ),
  .id = "model"
) |>
  dplyr::arrange(id, .metric, model)

rf_fold_results # RF has a lower MSE in all four folds and lower RMSE in 3 out of 4

# I'm gonna try tuning mtry and min_n on these folds

rf_tune_spec <- parsnip::rand_forest(
  trees = 500,
  mtry = tune::tune(),
  min_n = tune::tune()
) |>
  parsnip::set_engine("ranger") |>
  parsnip::set_mode("regression")

rf_tune_workflow <- workflows::workflow() |>
  workflows::add_model(rf_tune_spec) |>
  workflows::add_formula(rf_formula)

# Trying 12 combinations
rf_grid <- tidyr::expand_grid(
  mtry = c(2L, 3L, 5L, 8L),
  min_n = c(5L, 10L, 20L)
)

set.seed(123)

rf_tuning <- tune::tune_grid(
  rf_tune_workflow,
  resamples = time_folds,
  grid = rf_grid,
  metrics = my_metrics,
  control = tune::control_grid(save_pred = TRUE)
)

# the five settings with the lowest average MAE
tune::show_best(rf_tuning, metric = "mae", n = 5)

best_rf <- tune::select_best(rf_tuning, metric = "mae")
best_rf


best_parameters <- best_rf |>
  dplyr::select(mtry, min_n)

# Get both MAE and RMSE for the selected settings
tuned_rf_metrics <- tune::collect_metrics(rf_tuning) |>
  dplyr::semi_join(
    best_parameters,
    by = c("mtry", "min_n")
  )


# Compare with the models you already evaluated
model_comparison <- dplyr::bind_rows(
  "Baseline LR" = tune::collect_metrics(baseline_results),
  "Original random forest" = tune::collect_metrics(rf_results),
  "Tuned random forest" = tuned_rf_metrics,
  .id = "model"
) |>
  dplyr::select(model, .metric, mean, n, std_err)

model_comparison

# Check how the selected settings performed in each fold
tuned_fold_results <- tune::collect_metrics(
  rf_tuning,
  summarize = FALSE
) |>
  dplyr::semi_join(
    best_parameters,
    by = c("mtry", "min_n")
  ) |>
  dplyr::select(id, .metric, .estimate) |>
  dplyr::arrange(id, .metric)

tuned_fold_results

# workflow with the selected settings for later fitting
best_rf_workflow <- tune::finalize_workflow(
  rf_tune_workflow,
  best_parameters
)

# Use the same development_data row order used to create time_folds
row_dates <- development_data |>
  dplyr::mutate(.row = dplyr::row_number()) |>
  dplyr::select(.row, datetime)

july_errors <- tune::collect_predictions(
  rf_tuning,
  parameters = best_parameters
) |>
  dplyr::filter(id == "fold_2") |>
  dplyr::left_join(row_dates, by = ".row") |>
  dplyr::mutate(
    error = rented_bike_count - .pred,
    absolute_error = abs(error)
  ) |>
  dplyr::arrange(dplyr::desc(absolute_error)) |>
  dplyr::select(
    datetime,
    rented_bike_count,
    predicted_rentals = .pred,
    error,
    absolute_error
  )

# Show the 15 hours with the largest errors - most of these errors are in the evening
july_errors |>
  dplyr::slice_head(n = 15)

hourly_errors <- july_errors |>
  dplyr::mutate(
    hour = as.integer(
      format(datetime, "%H", tz = "Asia/Seoul")
    )
  ) |>
  dplyr::group_by(hour) |>
  dplyr::summarise(
    observations = dplyr::n(),
    mean_actual = mean(rented_bike_count),
    mean_predicted = mean(predicted_rentals),
    mean_error = mean(error),
    mae = mean(absolute_error),
    rmse = sqrt(mean(error^2)),
    .groups = "drop"
  ) |>
  dplyr::arrange(dplyr::desc(rmse))

print(hourly_errors, n=24)
# the model underpredicts the morning and the evening peak and overpredicts after that

# testing the same_hour_last_week lag
# Create the weekly lag across the full hourly dataset
lagged_data <- lagged_data |>
  dplyr::arrange(datetime) |>
  dplyr::mutate(
    same_hour_last_week = dplyr::lag(rented_bike_count, 168)
  )

model_columns <- unique(c(
  model_columns,
  "same_hour_last_week"
))
# Prepare the data with the weekly lag included
weekly_model_data <- lagged_data |>
  dplyr::select(dplyr::all_of(model_columns)) |>
  dplyr::mutate(
    hour = factor(hour, levels = 0:23),
    weekend = factor(weekend, levels = c(0, 1)),
    holiday = factor(
      holiday,
      levels = c("No Holiday", "Holiday")
    )
  )

weekly_development_data <- weekly_model_data |>
  dplyr::filter(datetime < nov_start) |>
  dplyr::filter(
    dplyr::if_all(dplyr::all_of(model_columns), ~ !is.na(.x))
  )

#  November  with the new feature
weekly_test_data <- weekly_model_data |>
  dplyr::filter(datetime >= nov_start)

# Reuse your validation dates with the updated data
weekly_splits <- lapply(seq_along(validation_starts), function(i) {
  indices <- list(
    analysis = which(
      weekly_development_data$datetime < validation_starts[i]
    ),
    assessment = which(
      weekly_development_data$datetime >= validation_starts[i] &
        weekly_development_data$datetime < validation_ends[i]
    )
  )

  rsample::make_splits(indices, data = weekly_development_data)
})

weekly_folds <- rsample::manual_rset(
  weekly_splits,
  ids = paste0("fold_", seq_along(weekly_splits))
)

# Add the weekly lag to your existing random forest formula
weekly_rf_formula <- update(
  rf_formula,
  . ~ . + same_hour_last_week
)

# Using the settings from tuned rf
weekly_rf_workflow <- best_rf_workflow |>
  workflows::update_formula(weekly_rf_formula)

# Refit the forest without the weekly lag on these same rows
set.seed(123)

rf_without_weekly_results <- tune::fit_resamples(
  best_rf_workflow,
  resamples = weekly_folds,
  metrics = my_metrics,
  control = tune::control_resamples(save_pred = TRUE)
)

# Fit the version that includes the weekly lag
set.seed(123)

rf_with_weekly_results <- tune::fit_resamples(
  weekly_rf_workflow,
  resamples = weekly_folds,
  metrics = my_metrics,
  control = tune::control_resamples(save_pred = TRUE)
)

# Check for any fitting problems
tune::collect_notes(rf_without_weekly_results)
tune::collect_notes(rf_with_weekly_results)

# Compare average fold scores
weekly_comparison <- dplyr::bind_rows(
  "RF without weekly lag" =
    tune::collect_metrics(rf_without_weekly_results),
  "RF with weekly lag" =
    tune::collect_metrics(rf_with_weekly_results),
  .id = "model"
) |>
  dplyr::select(model, .metric, mean, n, std_err)

weekly_comparison # the metrics are quite similar so I'm just gonna keep the tuned rf model

# Check whether the improvement holds across folds
weekly_fold_comparison <- dplyr::bind_rows(
  "RF without weekly lag" = tune::collect_metrics(
    rf_without_weekly_results,
    summarize = FALSE
  ),
  "RF with weekly lag" = tune::collect_metrics(
    rf_with_weekly_results,
    summarize = FALSE
  ),
  .id = "model"
) |>
  dplyr::select(model, id, .metric, .estimate) |>
  dplyr::arrange(id, .metric, model)

weekly_fold_comparison

weekly_fold_comparison |>
  tidyr::pivot_wider(
    names_from = model,
    values_from = .estimate
  ) |>
  dplyr::mutate(
    change = `RF with weekly lag` - `RF without weekly lag`
  ) |>
  dplyr::arrange(id, .metric) #


# Add the rentals from 25 hours earlier
lagged_data <- lagged_data |>
  dplyr::arrange(datetime) |>
  dplyr::mutate(
    lag_25 = dplyr::lag(rented_bike_count, 25)
  )

# Use the original forest features, excluding the weekly lag
lag25_model_columns <- c(
  "rented_bike_count", "datetime",
  "hour", "weekend", "holiday",
  "lag_1", "lag_2", "lag_3",
  "same_hour_yesterday", "temperature_lag_1",
  "lag_25"
)

lag25_model_data <- lagged_data |>
  dplyr::select(dplyr::all_of(lag25_model_columns)) |>
  dplyr::mutate(
    hour = factor(hour, levels = 0:23),
    weekend = factor(weekend, levels = c(0, 1)),
    holiday = factor(
      holiday,
      levels = c("No Holiday", "Holiday")
    )
  )

# Use the same complete rows for both models
lag25_development_data <- lag25_model_data |>
  dplyr::filter(datetime < nov_start) |>
  dplyr::filter(
    dplyr::if_all(
      dplyr::all_of(lag25_model_columns),
      ~ !is.na(.x)
    )
  )

# Rebuild the folds because lag 25 removes another initial row
lag25_splits <- lapply(seq_along(validation_starts), function(i) {
  indices <- list(
    analysis = which(
      lag25_development_data$datetime < validation_starts[i]
    ),
    assessment = which(
      lag25_development_data$datetime >= validation_starts[i] &
        lag25_development_data$datetime < validation_ends[i]
    )
  )

  rsample::make_splits(indices, data = lag25_development_data)
})

lag25_folds <- rsample::manual_rset(
  lag25_splits,
  ids = paste0("fold_", seq_along(lag25_splits))
)

# Compare the original forest with the version that adds lag 25
lag25_formula <- update(
  rf_formula,
  . ~ . + lag_25
)

rf_without_lag25_workflow <- best_rf_workflow |>
  workflows::update_formula(rf_formula)

rf_with_lag25_workflow <- best_rf_workflow |>
  workflows::update_formula(lag25_formula)

set.seed(123)

rf_without_lag25_results <- tune::fit_resamples(
  rf_without_lag25_workflow,
  resamples = lag25_folds,
  metrics = my_metrics
)

set.seed(123)

rf_with_lag25_results <- tune::fit_resamples(
  rf_with_lag25_workflow,
  resamples = lag25_folds,
  metrics = my_metrics
)

# Compare average scores
lag25_comparison <- dplyr::bind_rows(
  "RF without lag 25" =
    tune::collect_metrics(rf_without_lag25_results),
  "RF with lag 25" =
    tune::collect_metrics(rf_with_lag25_results),
  .id = "model"
) |>
  dplyr::select(model, .metric, mean, n, std_err)

lag25_comparison

# Compare results fold by fold
lag25_fold_comparison <- dplyr::bind_rows(
  "RF without lag 25" = tune::collect_metrics(
    rf_without_lag25_results,
    summarize = FALSE
  ),
  "RF with lag 25" = tune::collect_metrics(
    rf_with_lag25_results,
    summarize = FALSE
  ),
  .id = "model"
) |>
  dplyr::select(model, id, .metric, .estimate) |>
  dplyr::arrange(id, .metric, model)

lag25_fold_comparison # its lower but not by much on average by a single point

# gonna try xgboost model next


# Install the XGBoost engine
  # install.packages(
  # "xgboost",
  # repos = c(
  #   "https://dmlc.r-universe.dev",
  #   "https://cloud.r-project.org"
  # ))

library(xgboost)
# Convert factor predictors to numeric indicators
xgb_recipe <- recipes::recipe(
  lag25_formula,
  data = lag25_development_data
) |>
  recipes::step_dummy(recipes::all_nominal_predictors())

# Tune a small set of XGBoost settings
xgb_spec <- parsnip::boost_tree(
  trees = 500,
  tree_depth = tune::tune(),
  min_n = tune::tune(),
  learn_rate = tune::tune(),
  sample_size = 0.8
) |>
  parsnip::set_engine("xgboost") |>
  parsnip::set_mode("regression")

xgb_workflow <- workflows::workflow() |>
  workflows::add_recipe(xgb_recipe) |>
  workflows::add_model(xgb_spec)

xgb_grid <- tidyr::expand_grid(
  tree_depth = c(2L, 4L, 6L),
  min_n = c(5L, 10L, 20L),
  learn_rate = c(0.03, 0.1)
)

set.seed(123)

xgb_tuning <- tune::tune_grid(
  xgb_workflow,
  resamples = lag25_folds,
  grid = xgb_grid,
  metrics = my_metrics,
  control = tune::control_grid(save_pred = TRUE)
)

# Check for warnings or failed fits
tune::collect_notes(xgb_tuning)

# Select the settings with the lowest average MAE
tune::show_best(xgb_tuning, metric = "mae", n = 5)
best_xgb <- tune::select_best(xgb_tuning, metric = "mae")
best_xgb

best_xgb_parameters <- best_xgb |>
  dplyr::select(tree_depth, min_n, learn_rate)

# Get MAE and RMSE for the selected XGBoost settings
best_xgb_metrics <- tune::collect_metrics(xgb_tuning) |>
  dplyr::semi_join(
    best_xgb_parameters,
    by = c("tree_depth", "min_n", "learn_rate")
  )

# Compare with the random forest that includes lag 25
xgb_comparison <- dplyr::bind_rows(
  "Random forest + lag 25" =
    tune::collect_metrics(rf_with_lag25_results),
  "XGBoost + lag 25" = best_xgb_metrics,
  .id = "model"
) |>
  dplyr::select(model, .metric, mean, n, std_err)

xgb_comparison

# Compare fold by fold
best_xgb_fold_metrics <- tune::collect_metrics(
  xgb_tuning,
  summarize = FALSE
) |>
  dplyr::semi_join(
    best_xgb_parameters,
    by = c("tree_depth", "min_n", "learn_rate")
  )

xgb_fold_comparison <- dplyr::bind_rows(
  "Random forest + lag 25" = tune::collect_metrics(
    rf_with_lag25_results,
    summarize = FALSE
  ),
  "XGBoost + lag 25" = best_xgb_fold_metrics,
  .id = "model"
) |>
  dplyr::select(model, id, .metric, .estimate) |>
  dplyr::arrange(id, .metric, model)

xgb_fold_comparison

xgb_fold_comparison |>
  tidyr::pivot_wider(
    names_from = model,
    values_from = .estimate
  ) |>
  dplyr::mutate(
    change = `XGBoost + lag 25` - `Random forest + lag 25`
  ) |>
  dplyr::arrange(id, .metric)


# Prepare development and test rows using the same predictors
final_development_data <- lag25_model_data |>
  dplyr::filter(datetime < nov_start) |>
  dplyr::filter(
    dplyr::if_all(
      dplyr::all_of(lag25_model_columns),
      ~ !is.na(.x)
    )
  )

final_test_data <- lag25_model_data |>
  dplyr::filter(datetime >= nov_start) |>
  dplyr::filter(
    dplyr::if_all(
      dplyr::all_of(lag25_model_columns),
      ~ !is.na(.x)
    )
  )

# Set the selected tuning parameters and fit on all development data
final_xgb_workflow <- tune::finalize_workflow(
  xgb_workflow,
  best_xgb_parameters
)

set.seed(123)

final_xgb_fit <- generics::fit(
  final_xgb_workflow,
  data = final_development_data
)

# Predict November rentals
test_predictions <- final_test_data |>
  dplyr::select(datetime, rented_bike_count, lag_1) |>
  dplyr::bind_cols(
    predict(final_xgb_fit, new_data = final_test_data)
  )

# Compare XGBoost with the previous-hour baseline
test_results <- tibble::tibble(
  model = c("Previous-hour baseline", "XGBoost + lag 25"),
  mae = c(
    yardstick::mae_vec(
      truth = test_predictions$rented_bike_count,
      estimate = test_predictions$lag_1
    ),
    yardstick::mae_vec(
      truth = test_predictions$rented_bike_count,
      estimate = test_predictions$.pred
    )
  ),
  rmse = c(
    yardstick::rmse_vec(
      truth = test_predictions$rented_bike_count,
      estimate = test_predictions$lag_1
    ),
    yardstick::rmse_vec(
      truth = test_predictions$rented_bike_count,
      estimate = test_predictions$.pred
    )
  ),
  observations = nrow(test_predictions)
)

test_results

# Plot actual and predicted rentals in November
test_predictions |>
  dplyr::select(
    datetime,
    actual = rented_bike_count,
    `Previous-hour baseline` = lag_1,
    `XGBoost + lag 25` = .pred
  ) |>
  tidyr::pivot_longer(
    cols = -datetime,
    names_to = "series",
    values_to = "rentals"
  ) |>
  ggplot2::ggplot(
    ggplot2::aes(x = datetime, y = rentals, color = series)
  ) +
  ggplot2::geom_line() +
  ggplot2::labs(
    title = "Actual and predicted bike rentals in November",
    x = "Time",
    y = "Bikes rented",
    color = "Series"
  ) +
  ggplot2::theme_classic()

# Fit linear regression using development data through October - for comparison 
final_lr_fit <- generics::fit(
  baseline_workflow,
  data = final_development_data
)

# Predict November rentals
lr_test_predictions <- final_test_data |>
  dplyr::select(datetime, rented_bike_count, lag_1) |>
  dplyr::bind_cols(
    predict(final_lr_fit, new_data = final_test_data)
  )

# Calculate November linear regression metrics
lr_test_results <- tibble::tibble(
  model = "Linear regression",
  mae = yardstick::mae_vec(
    truth = lr_test_predictions$rented_bike_count,
    estimate = lr_test_predictions$.pred
  ),
  rmse = yardstick::rmse_vec(
    truth = lr_test_predictions$rented_bike_count,
    estimate = lr_test_predictions$.pred
  ),
  observations = nrow(lr_test_predictions)
)

lr_test_results

# Calculate previous-hour baseline scores for each validation fold
baseline_validation_by_fold <- purrr::map2_dfr(
  lag25_folds$splits,
  lag25_folds$id,
  function(split, fold_id) {
    validation <- rsample::assessment(split)
    errors <- validation$rented_bike_count - validation$lag_1

    tibble::tibble(
      fold = fold_id,
      mae = mean(abs(errors)),
      rmse = sqrt(mean(errors^2)),
      observations = nrow(validation)
    )
  }
)

baseline_validation_by_fold

# Average the fold scores, giving each fold equal weight
baseline_validation_results <- baseline_validation_by_fold |>
  dplyr::summarise(
    model = "Previous-hour baseline",
    mae = mean(mae),
    rmse = mean(rmse),
    observations = sum(observations)
  )

baseline_validation_results
