# scoring and comparing models

# fold scores
# the score of one model on each validation fold. for a tuned model, pass the chosen settings in parameters for tuned models
fold_scores <- function(results, parameters = NULL) {
  scores <- tune::collect_metrics(results, summarize = FALSE)

  if (!is.null(parameters)) {
    scores <- dplyr::semi_join(scores, parameters, by = names(parameters))
  }

  scores <- dplyr::select(scores, id, .metric, .estimate)

  # a tuned result holds every combination from the grid, and mixing them would give nonsense averages. stop if more than one is left
  if (anyDuplicated(scores[c("id", ".metric")]) > 0) {
    stop("More than one set of settings found. Pass the chosen settings in parameters.")
  }

  scores
}

# Copies a column, like lag_1 for "same as last hour" or lag_24 for "same as this hour yesterday"
naive_fold_scores <- function(folds, column) {
  purrr::map2_dfr(folds$splits, folds$id, function(split, fold_id) {
    validation <- rsample::assessment(split)

    if (!column %in% names(validation)) {
      stop(column, " isn't in the fold data. Add it to the predictors.")
    }

    tibble::tibble(
      id = fold_id,
      .metric = c("mae", "rmse"),
      .estimate = c(
        yardstick::mae_vec(validation$rented_bike_count, validation[[column]]),
        yardstick::rmse_vec(validation$rented_bike_count, validation[[column]])
      )
    )
  })
}

# comparing models
# takes a named list of fold score tables and gives the average score for each model
compare_models <- function(scores) {
  dplyr::bind_rows(scores, .id = "model") |>
    dplyr::group_by(model, .metric) |>
    dplyr::summarise(
      mean = mean(.estimate),
      n = dplyr::n(),
      std_err = stats::sd(.estimate) / sqrt(n),
      .groups = "drop"
    ) |>
    dplyr::arrange(.metric, mean)
}

# the fold by fold view for two models, to see whether an improvement holds in every fold or only on average.
compare_by_fold <- function(scores, baseline, challenger) {
  dplyr::bind_rows(scores, .id = "model") |>
    dplyr::filter(model %in% c(baseline, challenger)) |>
    tidyr::pivot_wider(names_from = model, values_from = .estimate) |>
    dplyr::mutate(change = .data[[challenger]] - .data[[baseline]]) |>
    dplyr::arrange(id, .metric)
}

# the november test
# predictions from a fitted workflow
predict_test <- function(fit, test) {
  tibble::tibble(
    datetime = test$datetime,
    rented_bike_count = test$rented_bike_count,
    .pred = predict(fit, new_data = test)$.pred
  )
}

# naive predictions copy a column from the test data
naive_predictions <- function(test, column) {
  tibble::tibble(
    datetime = test$datetime,
    rented_bike_count = test$rented_bike_count,
    .pred = test[[column]]
  )
}

# takes a named list of prediction tables and scores each one on the test
score_test_predictions <- function(predictions) {
  purrr::imap_dfr(predictions, function(p, name) {
    tibble::tibble(
      model = name,
      mae = yardstick::mae_vec(p$rented_bike_count, p$.pred),
      rmse = yardstick::rmse_vec(p$rented_bike_count, p$.pred),
      observations = nrow(p)
    )
  }) |>
    dplyr::arrange(mae)
}

# actual against predicted rentals for the test period. added start and end for zoomin in purposes
plot_test_predictions <- function(predictions, start = NULL, end = NULL) {
  actual <- predictions[[1]] |>
    dplyr::transmute(datetime, series = "Actual", rentals = rented_bike_count)

  predicted <- dplyr::bind_rows(predictions, .id = "series") |>
    dplyr::transmute(datetime, series, rentals = .pred)

  plot_data <- dplyr::bind_rows(actual, predicted)
  plot_data$series <- factor(plot_data$series, levels = c("Actual", names(predictions)))

  if (!is.null(start)) plot_data <- dplyr::filter(plot_data, datetime >= start)
  if (!is.null(end)) plot_data <- dplyr::filter(plot_data, datetime < end)

  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = datetime, y = rentals, color = series)
  ) +
    ggplot2::geom_line() +
    ggplot2::labs(
      title = "Actual and predicted bike rentals",
      x = "Time",
      y = "Bikes rented",
      color = "Series"
    ) +
    theme_bike()
}

# where the model goes wrong
fold_errors <- function(results, development, parameters = NULL, fold = "fold_2") {
  row_dates <- development |>
    dplyr::mutate(.row = dplyr::row_number()) |>
    dplyr::select(.row, datetime)

  tune::collect_predictions(results, parameters = parameters) |>
    dplyr::filter(id == fold) |>
    dplyr::left_join(row_dates, by = ".row") |>
    dplyr::mutate(
      error = rented_bike_count - .pred,
      absolute_error = abs(error)
    ) |>
    dplyr::select(
      datetime,
      rented_bike_count,
      predicted_rentals = .pred,
      error,
      absolute_error
    ) |>
    dplyr::arrange(dplyr::desc(absolute_error))
}

# errors grouped by hour of the day. a positive mean_error means the model predicted too low on average for that hour
hourly_error_summary <- function(errors) {
  errors |>
    dplyr::mutate(hour = as.integer(format(datetime, "%H", tz = TZ))) |>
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
}

# saves a table as a csv in outputs/results
# save_plot()
save_table <- function(table, name) {
  dir.create(PATHS$results, recursive = TRUE, showWarnings = FALSE)

  utils::write.csv(
    table,
    file.path(PATHS$results, paste0(name, ".csv")),
    row.names = FALSE
  )

  table
}


# is there enough data in the validation folds to make an evaluation
flag_counts_by_fold <- function(folds, flag) {
  purrr::map2_dfr(folds$splits, folds$id, function(split, fold_id) {
    validation <- rsample::assessment(split)

    if (!flag %in% names(validation)) {
      stop(flag, " isn't in the fold data. Add it to the predictors.")
    }

    tibble::tibble(
      fold = fold_id,
      hours = nrow(validation),
      flagged_hours = sum(validation[[flag]]),
      share_flagged = mean(validation[[flag]])
    )
  })
}
