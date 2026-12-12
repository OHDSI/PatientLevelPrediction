# Plot the Predicted probability density function, showing prediction overlap between true and false cases

Plot the Predicted probability density function, showing prediction
overlap between true and false cases

## Usage

``` r
plotPredictedPDF(
  plpResult,
  typeColumn = "evaluation",
  saveLocation = NULL,
  fileName = "PredictedPDF.png"
)
```

## Arguments

- plpResult:

  A plp result object as generated using the
  [`runPlp`](https://ohdsi.github.io/PatientLevelPrediction/reference/runPlp.md)
  function.

- typeColumn:

  The name of the column specifying the evaluation type

- saveLocation:

  Directory to save plot (if NULL plot is not saved)

- fileName:

  Name of the file to save to plot, for example 'plot.png'. See the
  function `ggsave` in the ggplot2 package for supported file formats.

## Value

A ggplot object. Use the
[`ggsave`](https://ggplot2.tidyverse.org/reference/ggsave.html) function
to save to file in a different format.

## Details

Create a plot showing the predicted probability density function,
showing prediction overlap between true and false cases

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
plpResult <- list(performanceEvaluation = evaluatePlp(prediction))
#> Calulating evaluation summary Started @ 2026-12-12 14:53:20.804349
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
#> Calulating threshold summary Started @ 2026-12-12 14:53:20.812701
#> Calulating Demographic Based Evaluation Started @ 2026-12-12 14:53:20.814977
#> Calculating Calibration Summary Started @ 2026-12-12 14:53:20.834074
#> Calculating Quantiles Started @ 2026-12-12 14:53:20.844758
#> Time to calculate evaluation metrics: 0.0434 secs
plotPredictedPDF(plpResult)

# }
```
