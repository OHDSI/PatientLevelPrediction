# Plot the net benefit

Plot the net benefit

## Usage

``` r
plotNetBenefit(
  plpResults,
  modelNames = NULL,
  typeColumn = "evaluation",
  saveLocation = NULL,
  showPlot = TRUE,
  fileName = "netBenefit.png",
  evalType = NULL,
  ylim = NULL,
  xlim = NULL
)
```

## Arguments

- plpResults:

  list of (named) plpResult objects or a single plpResult as generated
  using the
  [`runPlp`](https://ohdsi.github.io/PatientLevelPrediction/reference/runPlp.md)
  function.

- modelNames:

  (optional) names of the models to be used in the plot. If NULL, the
  names of the plpResults are used. Must have the same length as
  plpResults.

- typeColumn:

  The name of the column specifying the evaluation type

- saveLocation:

  Directory to save plot (if NULL plot is not saved)

- showPlot:

  If TRUE, the plot is shown on the screen, if FALSE the plot object is
  returned without plotting.

- fileName:

  Name of the file to save to plot, for example 'plot.png'. See the
  function `ggsave` in the ggplot2 package for supported file formats.

- evalType:

  Which evaluation type to plot for. For example `Test`, `Train`. If
  NULL everything is plotted

- ylim:

  The y limits for the plot, if NULL the limits are calculated from the
  data

- xlim:

  The x limits for the plot, if NULL the limits are calculated from the
  data

## Value

A list of ggplot objects or a single ggplot object if only one
evaluation type is plotted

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
  prediction = prediction
)
#> Calulating evaluation summary Started @ 2026-12-12 14:53:18.886875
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
#> Calulating threshold summary Started @ 2026-12-12 14:53:18.89535
#> Calulating Demographic Based Evaluation Started @ 2026-12-12 14:53:18.897869
#> Calculating Calibration Summary Started @ 2026-12-12 14:53:18.917756
#> Calculating Quantiles Started @ 2026-12-12 14:53:18.928654
#> Time to calculate evaluation metrics: 0.0449 secs
class(plpResult) <- "runPlp"
plotNetBenefit(plpResult)

# }
```
