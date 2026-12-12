# Plot the train/test generalizability diagnostic

Plot the train/test generalizability diagnostic

## Usage

``` r
plotGeneralizability(
  covariateSummary,
  saveLocation = NULL,
  fileName = "Generalizability.png"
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

Create a plot showing the train/test generalizability diagnostic \#'

## Examples

``` r
# \donttest{
covariateSummary <- data.frame(
  TrainWithOutcome_CovariateMean = seq(0.1, 0.9, length.out = 10),
  TestWithOutcome_CovariateMean = seq(0.12, 0.88, length.out = 10),
  TrainWithNoOutcome_CovariateMean = seq(0.05, 0.85, length.out = 10),
  TestWithNoOutcome_CovariateMean = seq(0.06, 0.84, length.out = 10)
)
plotGeneralizability(covariateSummary)

#> TableGrob (1 x 2) "arrange": 2 grobs
#>   z     cells    name           grob
#> 1 1 (1-1,1-1) arrange gtable[layout]
#> 2 2 (1-1,2-2) arrange gtable[layout]
# }
```
