# R/config.R
# everything that was hard coded in my original script lives here
# seed and timezone
SEED <- 123
TZ   <- "Asia/Seoul"

# paths relative to the project root
PATHS <- list(
  raw_data = file.path("data", "raw", "SeoulBikeData.csv"),
  figures  = file.path("outputs", "figures"),
  results  = file.path("outputs", "results")
)

# november is the final test set and I don't touch it while picking models
TEST_START <- as.POSIXct("2018-11-01 00:00:00", tz = TZ)

# each validation fold trains on everything before its window and then predicts that window, so the model never sees the future
VALIDATION_STARTS <- as.POSIXct(
  c("2018-06-01", "2018-07-01", "2018-08-01", "2018-09-01"),
  tz = TZ
)

VALIDATION_ENDS <- as.POSIXct(
  c("2018-07-01", "2018-08-01", "2018-09-01", "2018-11-01"),
  tz = TZ
)

# quick sanity check
stopifnot(
  length(VALIDATION_STARTS) == length(VALIDATION_ENDS),
  all(VALIDATION_STARTS < VALIDATION_ENDS),
  all(VALIDATION_ENDS <= TEST_START)
)

# lags of rented_bike_count, in hours.
# 1, 2 and 3 are the last few hours, 24 is the same hour yesterday, 25 is the hour before that, and 168 is the same hour last week
RENTAL_LAGS <- c(1, 2, 3, 24, 25, 168)

# the EDA plot flattens out past this visibility, so I capped previous hour visibility here
VISIBILITY_CAP <- 1000

# fixed factor levels so every dataset encodes them the same way
HOUR_LEVELS    <- 0:23
HOLIDAY_LEVELS <- c("No Holiday", "Holiday")

EXCLUDE_CLOSED_HOURS <- FALSE # flip this to exclude the non-funcioning days

# number of trees for the random forest and for xgboost
N_TREES <- 500

# random forest starting settings before any tuning, plus the tuning grid
RF_DEFAULTS <- list(mtry = 3L, min_n = 10L)

RF_GRID <- expand.grid(
  mtry  = c(2L, 3L, 5L, 8L),
  min_n = c(5L, 10L, 20L)
)

# xgboost keeps the subsample rate fixed and tunes the rest
XGB_SAMPLE_SIZE <- 0.8

XGB_GRID <- expand.grid(
  tree_depth = c(2L, 4L, 6L),
  min_n      = c(5L, 10L, 20L),
  learn_rate = c(0.03, 0.1)
)

# the metric I use to pick the best tuning settings
TUNING_METRIC <- "mae"

# for plots shouldn't see test data
EDA_END <- as.POSIXct("2018-09-01", tz = TZ)