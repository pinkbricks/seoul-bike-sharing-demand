# loads the raw seoul bike csv and turns it into a clean hourly time series.

REQUIRED_COLUMNS <- c(
  "date", "rented_bike_count", "hour", "temperature_c", "humidity",
  "wind_speed_m_s", "visibility_10m", "dew_point_temperature_c",
  "solar_radiation_mj_m2", "rainfall_mm", "snowfall_cm",
  "seasons", "holiday", "functioning_day"
)

# remove symbols, periods, and lowercase the column names. Also use underscores instead of periods
standardize_names <- function(x) {
  x <- tolower(x)
  x <- gsub("\\s+|\\.+$", "", x)
  gsub("\\.+", "_", x)
}

read_bike_data <- function(path = PATHS$raw_data) {
  if (!file.exists(path)) {
    stop(
      "Can't find ", path, ". Download the Seoul Bike Sharing Demand ",
      "dataset from the UCI repository and put it in data/raw/."
    )
  }
  read.csv(path, fileEncoding = "latin1")
}

# every row should be exactly one hour after the one before it.
check_hourly_continuity <- function(bikes) {
  if (anyNA(bikes$datetime)) {
    stop("datetime has missing values. Check that the dates parsed correctly.")
  }

  gaps <- as.numeric(diff(bikes$datetime), units = "hours")

  if (any(gaps != 1)) {
    first_bad <- which(gaps != 1)[1]
    stop(
      "Data must be continuous hourly data. First problem is near ",
      format(bikes$datetime[first_bad], tz = TZ), "."
    )
  }

  invisible(bikes)
}


clean_bike_data <- function(raw) {
  bikes <- raw
  names(bikes) <- standardize_names(names(bikes))

  # dates in the file are day/month/year
  bikes$date <- as.Date(bikes$date, format = "%d/%m/%Y")

  # one timestamp per row, built from the date and the hour of the day
  bikes$datetime <- as.POSIXct(
    paste(bikes$date, bikes$hour),
    format = "%Y-%m-%d %H",
    tz = TZ
  )

  # lags only make sense if the rows are in time order
  bikes <- bikes[order(bikes$datetime), ]
  rownames(bikes) <- NULL

  # this also catches dates that failed to parse, since those become NA
  n_missing <- sum(is.na(bikes))
  if (n_missing > 0) {
    stop(n_missing, " missing values")
  }

  n_duplicates <- sum(duplicated(bikes))
  if (n_duplicates > 0) {
    stop(n_duplicates, " duplicated rows")
  }

  check_hourly_continuity(bikes)

  # hours when the system was not operating have zero rentals because nothing could be rented, not because nobody wanted a bike.
  # I've kept these rows so the hourly series stays continuous
  n_closed <- sum(bikes$functioning_day == "No")
  message(n_closed, " non functioning hours.")

  bikes
}

load_bike_data <- function() {
  clean_bike_data(read_bike_data())
}


