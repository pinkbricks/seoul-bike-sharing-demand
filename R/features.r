# builds the lag and weather features and gets the data ready for modeling.

make_features <- function(bikes) {
  check_hourly_continuity(bikes)

  features <- bikes

  # one column per lag in the config
  for (k in RENTAL_LAGS) {
    features[[paste0("lag_", k)]] <- dplyr::lag(features$rented_bike_count, k)
  }

  features |>
    dplyr::mutate(
      # I won't have the forecast for the hour I'm predicting, so the weather features all come from the previous hour
      temperature_lag_1 = dplyr::lag(temperature_c, 1),
      rain_lag_1        = as.integer(dplyr::lag(rainfall_mm, 1) > 0),
      snow_lag_1        = as.integer(dplyr::lag(snowfall_cm, 1) > 0),
      visibility_lag_1  = dplyr::lag(visibility_10m, 1),
      visibility_capped = pmin(visibility_lag_1, VISIBILITY_CAP),

      # monday is 1 and sunday is 7
      weekend = as.integer(format(datetime, "%u", tz = TZ) %in% c("6", "7"))
    )
}


prepare_model_data <- function(features, predictors,
                               exclude_closed = EXCLUDE_CLOSED_HOURS) {
  # dropping the non-functioning hours 
  if (exclude_closed) {
    features <- dplyr::filter(features, functioning_day == "Yes")
  }

  columns <- unique(c("rented_bike_count", "datetime", predictors))

  missing_cols <- setdiff(columns, names(features))
  if (length(missing_cols) > 0) {
    stop("Unknown predictors: ", paste(missing_cols, collapse = ", "))
  }

  model_data <- features |>
    dplyr::select(dplyr::all_of(columns)) |>
    dplyr::mutate(
      dplyr::across(dplyr::any_of("hour"),
                    ~ factor(.x, levels = HOUR_LEVELS)),
      dplyr::across(dplyr::any_of("weekend"),
                    ~ factor(.x, levels = c(0, 1))),
      dplyr::across(dplyr::any_of("holiday"),
                    ~ factor(.x, levels = HOLIDAY_LEVELS))
    )

  model_data
}

# development, test split
split_development_test <- function(model_data) {
  complete <- stats::complete.cases(model_data)

  development <- model_data[model_data$datetime < TEST_START & complete, ]
  test        <- model_data[model_data$datetime >= TEST_START & complete, ]

  n_dropped <- sum(model_data$datetime < TEST_START) - nrow(development)
  message(
    nrow(development), " development rows (", n_dropped,
    " dropped for missing lags) and ", nrow(test), " test rows."
  )

  list(development = development, test = test)
}