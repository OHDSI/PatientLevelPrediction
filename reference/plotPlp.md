# Plot all the PatientLevelPrediction plots

Plot all the PatientLevelPrediction plots

## Usage

``` r
plotPlp(plpResult, saveLocation = NULL, typeColumn = "evaluation")
```

## Arguments

- plpResult:

  Object returned by the runPlp() function

- saveLocation:

  Name of the directory where the plots should be saved (NULL means no
  saving)

- typeColumn:

  The name of the column specifying the evaluation type (to stratify the
  plots)

## Value

TRUE if it ran, plots are saved in the specified directory

## Details

Create a directory with all the plots

## Examples

``` r
# \donttest{
set.seed(42)
n <- 200
value <- stats::runif(n)
prediction <- data.frame(
  rowId = seq_len(n),
  value = value,
  outcomeCount = as.numeric(stats::rbinom(n, 1, value)),
  ageYear = sample(25:75, n, replace = TRUE),
  gender = sample(c(8507, 8532), n, replace = TRUE),
  evaluationType = "Test"
)
attr(prediction, "metaData") <- list(modelType = "binary")
plpResult <- list(
  performanceEvaluation = evaluatePlp(prediction),
  prediction = prediction,
  covariateSummary = data.frame(
    covariateId = 1:10,
    WithOutcome_CovariateMean = seq(0.1, 0.9, length.out = 10),
    WithNoOutcome_CovariateMean = seq(0.05, 0.85, length.out = 10),
    TrainWithOutcome_CovariateMean = seq(0.1, 0.9, length.out = 10),
    TestWithOutcome_CovariateMean = seq(0.12, 0.88, length.out = 10),
    TrainWithNoOutcome_CovariateMean = seq(0.05, 0.85, length.out = 10),
    TestWithNoOutcome_CovariateMean = seq(0.06, 0.84, length.out = 10),
    covariateValue = c(0.5, -0.3, rep(0, 8))
  )
)
#> Calulating evaluation summary Started @ 2026-12-12 14:43:59.210372
#> Calculating Performance for Test
#> =============
#> Calculating AUC
#> AUC                 81.53
#> 95% lower AUC:      75.65
#> 95% upper AUC:      87.42
#> Calculating AUPRC
#> AUPRC:              83.07
#> Calculating Brier Score
#> Brier:              0.18
#> Eavg:               0.03
#> Calculating Calibration-in-large
#> Calibration in large- Mean predicted risk 0.5222 : observed risk 0.53
#> Calibration in large- Intercept 0.0638
#> Calculating Weak Calibration
#> Weak calibration intercept: 0.0638 - gradient:0.8231
#> Calculating Hosmer-Lemeshow Calibration Line
#> Hosmer-Lemeshow calibration gradient: 0.92 intercept:         0.05
#> Average Precision:  0.83
#> Calulating threshold summary Started @ 2026-12-12 14:43:59.223257
#> Calulating Demographic Based Evaluation Started @ 2026-12-12 14:43:59.226752
#> Calculating Calibration Summary Started @ 2026-12-12 14:43:59.257774
#> Calculating Quantiles Started @ 2026-12-12 14:43:59.273658
#> Time to calculate evaluation metrics: 0.0684 secs
plotPlp(plpResult)
#> Smooth calibration plot for Test

# }
```
