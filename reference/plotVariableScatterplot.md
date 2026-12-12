# Plot the variable importance scatterplot

Plot the variable importance scatterplot

## Usage

``` r
plotVariableScatterplot(
  covariateSummary,
  saveLocation = NULL,
  fileName = "VariableScatterplot.png"
)
```

## Arguments

- covariateSummary:

  A prediction object as generated using the
  [`runPlp`](https://ohdsi.github.io/PatientLevelPrediction/reference/runPlp.md)
  function.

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

Create a plot showing the variable importance scatterplot \#'

## Examples

``` r
# \donttest{
covariateSummary <- data.frame(
  WithOutcome_CovariateMean = seq(0.1, 0.9, length.out = 10),
  WithNoOutcome_CovariateMean = seq(0.05, 0.85, length.out = 10),
  covariateValue = c(0.5, -0.3, rep(0, 8))
)
plotVariableScatterplot(covariateSummary)

# }
```
