# builds the rolling time folds. each fold trains on everything before its validation window and is scored on that window, so the model never gets to see the future

make_time_folds <- function(data,
                            starts = VALIDATION_STARTS,
                            ends = VALIDATION_ENDS) {
  # the folds are built from row positions, so the rows have to be in time order or the splits would quietly be wrong
  if (is.unsorted(data$datetime)) {
    stop("data must be sorted by datetime before building folds.")
  }

  # november is the final test set, so it should never reach this function
  if (any(data$datetime >= TEST_START)) {
    stop("data contains test period rows. Pass the development data only.")
  }

  splits <- lapply(seq_along(starts), function(i) {
    indices <- list(
      analysis = which(data$datetime < starts[i]),
      assessment = which(data$datetime >= starts[i] & data$datetime < ends[i])
    )

    if (length(indices$analysis) == 0 || length(indices$assessment) == 0) {
      stop("fold ", i, " has no training rows or no validation rows.")
    }

    rsample::make_splits(indices, data = data)
  })

  rsample::manual_rset(splits, paste0("fold_", seq_along(splits)))
}

# one row per fold showing how many rows it trains and validates on and which dates they cover
summarize_folds <- function(folds) {
  purrr::map2_dfr(folds$splits, folds$id, function(split, fold_id) {
    training <- rsample::analysis(split)
    validation <- rsample::assessment(split)

    tibble::tibble(
      fold = fold_id,
      train_rows = nrow(training),
      train_end = max(training$datetime),
      validation_rows = nrow(validation),
      validation_start = min(validation$datetime),
      validation_end = max(validation$datetime)
    )
  })
}