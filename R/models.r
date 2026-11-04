
# the metrics I'll use to compare models
model_metrics <- yardstick::metric_set(
  yardstick::mae,
  yardstick::rmse
)

# formulas
# the baseline linear regression. I used the hour and weekend interaction because weekdays have a morning and evening commute peak and weekends don't
baseline_formula <- rented_bike_count ~
  hour * weekend +
  holiday +
  lag_1 + lag_2 + lag_3 +
  lag_24 + temperature_lag_1

# does previous hour snow help the baseline?
snow_formula <- update(baseline_formula, . ~ . + snow_lag_1)

# does precious hour rain help?
rain_formula <- update(baseline_formula, . ~ . + rain_lag_1)

# does capped visibility help the baseline?
visibility_formula <- update(baseline_formula, . ~ . + visibility_capped)

# the forest uses the baseline predictors without the interaction term, since the trees can find the hour and weekend pattern on their own
rf_formula <- rented_bike_count ~
  hour + weekend + holiday +
  lag_1 + lag_2 + lag_3 +
  lag_24 + temperature_lag_1

# the two forest experiments. I tested same hour last week, and the hour before that yesterday
rf_weekly_formula <- update(rf_formula, . ~ . + lag_168)
rf_lag25_formula  <- update(rf_formula, . ~ . + lag_25)

# xgboost uses the same predictors as the lag 25 forest
xgb_formula <- rf_lag25_formula

# Models have to be scored on the same rows for fair comparison. Pass both formulas to this and give the result to prepare_model_data()
predictors_for <- function(...) {
  vars <- unlist(lapply(list(...), all.vars))
  setdiff(unique(vars), "rented_bike_count")
}

# model specs
lr_spec <- function() {
  parsnip::linear_reg() |>
    parsnip::set_engine("lm")
}

# starts from the untuned defaults in the config. Pass tune::tune() for to turn it into a tunable spec
rf_spec <- function(mtry = RF_DEFAULTS$mtry, min_n = RF_DEFAULTS$min_n) {
  parsnip::rand_forest(trees = N_TREES, mtry = mtry, min_n = min_n) |>
    parsnip::set_engine("ranger") |>
    parsnip::set_mode("regression")
}

rf_tunable_spec <- function() {
  parsnip::rand_forest(
    trees = N_TREES,
    mtry = tune::tune(),
    min_n = tune::tune()
  ) |>
    parsnip::set_engine("ranger") |>
    parsnip::set_mode("regression")
}

xgb_tunable_spec <- function() {
  parsnip::boost_tree(
    trees = N_TREES,
    tree_depth = tune::tune(),
    min_n = tune::tune(),
    learn_rate = tune::tune(),
    sample_size = XGB_SAMPLE_SIZE
  ) |>
    parsnip::set_engine("xgboost") |>
    parsnip::set_mode("regression")
}

# workflows
# pairs a model with a formula. works for lm and for the forest
make_formula_workflow <- function(spec, formula) {
  workflows::workflow() |>
    workflows::add_model(spec) |>
    workflows::add_formula(formula)
}

# xgboost only takes number. THis recipe turns the factors (hour, weekend,  holiday) into 0/1 indicator columns first
make_xgb_workflow <- function(formula, data) {
  xgb_recipe <- recipes::recipe(formula, data = data) |>
    recipes::step_dummy(recipes::all_nominal_predictors())

  workflows::workflow() |>
    workflows::add_recipe(xgb_recipe) |>
    workflows::add_model(xgb_tunable_spec())
}

# fitting on the time folds
# fits a workflow on every fold and scores it on that fold's validation  window. the seed is set inside so the result doesn't depend on what ran before it
score_on_folds <- function(workflow, folds, save_pred = FALSE) {
  set.seed(SEED)

  tune::fit_resamples(
    workflow,
    resamples = folds,
    metrics = model_metrics,
    control = tune::control_resamples(save_pred = save_pred)
  )
}

# try every row of the grid on every fold
tune_on_folds <- function(workflow, folds, grid, save_pred = TRUE) {
  # expand.grid leaves an extra attribute on the grid, so I strip it to
  # keep tune happy
  grid <- as.data.frame(grid)
  attr(grid, "out.attrs") <- NULL

  set.seed(SEED)

  tune::tune_grid(
    workflow,
    resamples = folds,
    grid = grid,
    metrics = model_metrics,
    control = tune::control_grid(save_pred = save_pred)
  )
}

# pic  the best settings by the metric in the config and lock them into the workflow. Returns the settings for evaluation
finalize_best <- function(tuning_results, workflow, metric = TUNING_METRIC) {
  best <- tune::select_best(tuning_results, metric = metric)
  parameters <- dplyr::select(best, -dplyr::any_of(".config"))

  list(
    parameters = parameters,
    workflow = tune::finalize_workflow(workflow, parameters)
  )
}