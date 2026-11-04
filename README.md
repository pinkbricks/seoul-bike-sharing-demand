# Seoul bike sharing demand: forecasting as regression

The Seoul Bike Sharing Demand dataset contains hourly counts of public bicycle rentals, weather measurements, holiday information, and service-operation status. I used its 8,760 observations from 1 December 2017 to 30 November 2018 to forecast rental demand for short-term capacity planning.

Dataset citation: *Seoul Bike Sharing Demand* [Dataset]. (2020). UCI Machine Learning Repository. [https://doi.org/10.24432/C5F62R](https://doi.org/10.24432/C5F62R).

| Item | Definition |
| --- | --- |
| Target variable | `rented_bike_count`: number of bicycles rented in an hour |
| Time frequency | Hourly, using the `Asia/Seoul` timezone |
| Forecast horizon implemented here | One hour ahead |
| Practical purpose | Anticipate near-term demand to support bicycle availability, staffing, and capacity planning |

I compared linear regression, random forest, and XGBoost against two simple benchmarks, one that repeats the previous hour's count and one that repeats the same hour from yesterday. I judged every model by RMSE and MAE.

## Results at a glance

On the held-out month of November 2018, a tuned XGBoost model had an MAE of 55.63 rentals per hour and an RMSE of 85.19. That is about 68% lower MAE than repeating the previous hour, about 38% lower than a linear regression, and about 4% lower than a tuned random forest. The validation folds showed the same ordering, with each step from naive benchmark to linear regression to random forest to XGBoost lowering the error. Adding snow, visibility, or rain to the linear regression did not help.

## Turning the time series into a regression table

Each row of the table describes one target hour, and every feature uses only information that existed before that hour began.

| Feature | Category | Why it may help |
| --- | --- | --- |
| `lag_1` | Lag | Captures the most recent demand level and supplies the persistence baseline. |
| `lag_2` | Lag | Adds information about the direction of recent changes. |
| `lag_3` | Lag | Provides a longer view of recent demand, helping distinguish a sustained change from one unusual hour. |
| `lag_24` | Seasonal lag | Captures the daily cycle at the same hour yesterday. |
| `lag_25` | Seasonal lag | Adds the hour before yesterday's matching hour, providing context around yesterday's daily pattern. |
| `hour` | Calendar | Represents within-day patterns such as commuting peaks, and enters the models as a categorical variable. |
| `weekend` | Calendar | Allows weekend behaviour to differ from weekday commuting. |
| `holiday` | Calendar | Distinguishes holidays from ordinary days, as a binary categorical feature. |
| `temperature_lag_1` | External weather | Supplies the most recent observed temperature as a measure of cycling conditions that is available at forecast time. |
| `hour × weekend` | Calendar interaction | Lets the linear regression have different hourly profiles on weekdays and weekends, while the trees learn interactions through their splits. |

I included temperature because cycling demand follows the weather. The linear regression treats the temperature effect as a straight line, even though rentals might level off and then drop when it gets very hot, a pattern the tree models can pick up and the linear model cannot.

The raw data also has a `seasons` column, which I left out. The model would meet seasons it never trained on: fold 1 trains on winter and spring only and then validates on summer, and autumn first appears in the last fold and in November. A model can't learn what a season means before it has seen one.

The `functioning_day` column shows whether the rental was open, and closed hours have zero rentals. I kept those hours in the data and did not use the column as a predictor, because I wasn't sure whether closures are known ahead of time. If you would rather train and score without the closed hours, the `EXCLUDE_CLOSED_HOURS` setting in `R/config.r` drops them before modeling.



## How I avoided data leakage

Every feature for a target hour comes from the hour before it or earlier, so the count I'm trying to predict never appears among the predictors. The weather features follow the same rule, including the snow, rain, and visibility flags I tested. I used the previous hour's temperature rather than the temperature during the target hour, because I wouldn't have that measurement, or a forecast of it, at prediction time. I also kept everything in chronological order, so training data always comes before the data it's scored on, and I set aside November, the last month in the dataset, for the final test. I kept it out of every feature and hyperparameter comparison.

## Splitting the data chronologically

Random cross-validation would mix earlier and later observations, which lets a model trained on future demand patterns predict the past, and neighboring hours are so strongly related that this would flatter every score. Expanding-window folds, also called rolling-origin folds, keep the forecasting direction intact. Each fold trains on everything before its validation window and then predicts that window.

| Fold | Training starts in December 2017 and ends | Validation window | Validation hours |
| --- | --- | --- | ---: |
| 1 | 31 May 2018 | June 2018 | 720 |
| 2 | 30 June 2018 | July 2018 | 744 |
| 3 | 31 July 2018 | August 2018 | 744 |
| 4 | 31 August 2018 | September–October 2018 | 1,464 |

I dropped the initial training rows that don't have the lags they need, and every paired feature experiment uses identical rows and folds for both models. Each validation summary is the unweighted mean of the four fold scores, so the two-month fourth fold counts the same as each one-month fold. I chose tuning settings by MAE and used RMSE to keep an eye on larger misses. Both are measured in rentals per hour, and lower is better.

I held out November 2018 because it is the last complete month, which gives me a later, unseen period for a final check after choosing features and hyperparameters on the development folds. The final models are refitted on all eligible rows before November.

These are sequential one-hour-ahead forecasts. During validation and in November, each prediction uses rentals and weather already observed before its target hour. The models stay fixed within each evaluation window while their lag inputs update as real observations arrive, so this isn't a month-long forecast issued on 1 November.

## Feature experiments

I started with a linear regression that used lags 1, 2, and 3, the same hour yesterday (lag 24), the weekend and holiday flags, the previous hour's temperature, and an hour-by-weekend interaction. It had to beat the naive baseline that repeats the previous hour, and it did, by a wide margin.

Then I added snow, visibility, and rain to that regression one at a time, and none of them beat the baseline. Rain and visibility raised the average MAE slightly, and snow couldn't be tested properly because no validation window contained a snowy hour. My best guess is that the last few hours of rentals already carry most of the weather signal.

I also tried a weekly lag (the same hour last week) and lag 25 in the random forest. The weekly lag lowered the average MAE a little but wasn't consistent across folds, so I rejected it. Lag 25 was close to a wash. It lowered the tuned forest's MAE by about 0.1 and raised its RMSE by about 0.7, so I kept it in the tree models mostly to give them one shared predictor set.

The big gains came from changing the model. Moving from linear regression to a random forest helped a lot, and XGBoost helped again. Full baseline scores, challenger scores, and changes for both MAE and RMSE are in [feature results by fold](outputs/results/readme_feature_folds.csv).

## Fitting the forecasting models

The table shows mean validation errors, before I looked at November.

| Model | Mean validation MAE | Mean validation RMSE |
| --- | ---: | ---: |
| Persistence: repeat the previous hour | 242.74 | 347.60 |
| Seasonal baseline: repeat the same hour yesterday | 344.47 | 573.42 |
| Linear regression | 140.53 | 202.77 |
| Random forest | 118.21 | 190.44 |
| Tuned random forest | 114.35 | 185.34 |
| Tuned random forest + lag 25 | 114.25 | 186.05 |
| Tuned XGBoost + lag 25 | **108.01** | **170.34** |

The linear regression combines the core rental lags, the previous hour's temperature, holiday status, and an hour-by-weekend interaction that lets weekdays and weekends have different daily profiles. The random forest uses the same inputs without the interaction term, because the trees can learn interactions and nonlinear relationships on their own. It starts with 500 trees, `mtry = 3`, and `min_n = 10`. Tuning then searches 12 combinations of `mtry` in {2, 3, 5, 8} and `min_n` in {5, 10, 20}, and it lands on `mtry = 5` and `min_n = 5`.

XGBoost also uses 500 trees with row subsampling of 0.8, and it searches 18 combinations of tree depth in {2, 4, 6}, minimum node size in {5, 10, 20}, and learning rate in {0.03, 0.1}. Its categorical predictors are dummy encoded. The search chose a depth of 6, a minimum node size of 5, and a learning rate of 0.03. Both final tree models include lag 25 so that their predictor sets match. Several of the winning settings sit at the edge of the grids I searched, so a wider search could do better. See the [selected parameters](outputs/results/readme_parameters.csv) and the [final tree-model scores by fold](outputs/results/readme_final_model_folds.csv).

## Evaluating on November

I measured error with MAE, the average absolute gap between actual and predicted rentals, and RMSE, the square root of the average squared error. MAE describes the typical miss, while RMSE punishes large misses more strongly. Both are in rentals per hour. I skipped MAPE because actual counts can be zero.

Every model is scored on the same 720 hours, 1 to 30 November 2018, using the [saved final test results](outputs/results/gradient_boosting_test_results.csv).

| Model | MAE | RMSE |
| --- | ---: | ---: |
| Previous-hour persistence | 173.87 | 278.81 |
| Same hour yesterday | 283.19 | 486.90 |
| Linear regression | 89.75 | 140.46 |
| Tuned random forest + lag 25 | 58.16 | 94.72 |
| **Tuned XGBoost + lag 25** | **55.63** | **85.19** |

XGBoost lowers November MAE by about 68% relative to previous-hour persistence and by about 4.4% relative to the tuned random forest. Its RMSE gain over the forest is larger, about 10%, which suggests it handles the big misses better. November errors are also much smaller than the validation averages, probably because rentals run lower in cooler months, so the same relative error means fewer bikes. That describes this particular month and doesn't show the same performance in other seasons. I would need a more varied test set with different months for proper comparison.

## Forecast plot

![Actual hourly rentals and tuned XGBoost predictions throughout November 2018](outputs/figures/november_predictions.png)

The plot compares actual rentals with sequential one-hour-ahead predictions from the final XGBoost model. The [exported predictions](outputs/results/readme_test_predictions.csv) also include the comparison models.

## What the results say

Tuned XGBoost with lag 25 performs best on both the validation averages and the November test. It adds a lot over persistence and linear regression, and a smaller gain over the tuned random forest. The November MAE of 55.63 rentals is an average error, not a bound on individual hourly mistakes.

Recent rental history together with the daily and calendar structure forms a strong feature set. The weather additions I tested didn't earn their place. Rain and visibility raised the linear regression's average MAE, and I couldn't judge snow because the validation windows contained no snowy hours. These experiments didn't isolate each core predictor's contribution, so I can't rank feature importance.

The November plot shows XGBoost following much of the daily demand pattern. From the exported predictions, MAE is about 18.7 rentals at 04:00, compared with 118.8 at 08:00 and 104.7 at 18:00, so errors grow around the commuting peaks, where demand is also higher. The two largest errors happen at midnight on 3 and 6 November, when actual rentals were zero and the forecasts were about 662 and 622. Sudden drops to zero are hard to anticipate from lagged demand alone.

In practice, I would use these hourly forecasts as one input to near-term capacity planning, with extra allowance around commute peaks and known closures. 

The main thing I learned is that forecasting only works as regression when every row respects what was available at prediction time. Comparing feature sets that lose different amounts of early history was a real challenge, since the weekly lag removes 168 initial rows and lag 25 removes 25, and I handled it by comparing models on matched rows within each experiment. Average scores also hid inconsistent gains, and looking at each chronological fold is what let me reject the weekly lag despite its small average MAE improvement.

## Limitations

The data covers only one year, so there's no repeated annual cycle to separate stable seasonal patterns from events specific to 2018, and November is a single test month, so its scores say little about summer or winter. The forecasts look one hour ahead and assume that recent actual rentals and weather are available for every prediction, so they don't measure multi-hour or day-ahead performance.


## Project files and reproduction

| Path | Purpose |
| --- | --- |
| `R/` | Configuration, cleaning, features, chronological folds, models, evaluation, and plotting helpers |
| `analysis/` | Quarto analyses for EDA, linear-regression features, random forests, and XGBoost |
| `data/raw/` | Original hourly dataset |
| `outputs/results/` | Model summaries and README evidence tables |
| `outputs/figures/` | EDA figures and the November prediction plot |
| `scripts/readme_results.R` | Recreates fold-level evidence, tunes the final models, and exports predictions and the plot |
| `main.r`, `assigment.r` | Earlier scripts; `main.r` contains the original weekly-lag and lag-25 experiments |
| `renv.lock` | R dependency lockfile (R 4.6.2) |

To reproduce the results, restore the R environment from the project root:

```sh
Rscript -e 'renv::restore()'
```

The raw data lives in `data/raw/`. If you start from a fresh copy without it, download the dataset from the UCI page linked above and save it as `data/raw/SeoulBikeData.csv`. The models use seed 123 and the grids in [R/config.r](R/config.r).