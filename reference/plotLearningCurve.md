# plotLearningCurve

Create a plot of the learning curve using the object returned from
`createLearningCurve`.

## Usage

``` r
plotLearningCurve(
  learningCurve,
  metric = "AUROC",
  abscissa = "events",
  plotTitle = "Learning Curve",
  plotSubtitle = NULL,
  fileName = NULL
)
```

## Arguments

- learningCurve:

  An object returned by
  [`createLearningCurve`](https://ohdsi.github.io/PatientLevelPrediction/reference/createLearningCurve.md)
  function.

- metric:

  Specifies the metric to be plotted:

  - `'AUROC'` - use the area under the Receiver Operating Characteristic
    curve

  - `'AUPRC'` - use the area under the Precision-Recall curve

  - `'sBrier'` - use the scaled Brier score

- abscissa:

  Specify the abscissa metric to be plotted:

  - `'events'` - use number of events

  - `'observations'` - use number of observations

- plotTitle:

  Title of the learning curve plot.

- plotSubtitle:

  Subtitle of the learning curve plot.

- fileName:

  Filename of plot to be saved, for example `'plot.png'`. See the
  function `ggsave` in the ggplot2 package for supported file formats.

## Value

A ggplot object. Use the
[`ggsave`](https://ggplot2.tidyverse.org/reference/ggsave.html) function
to save to file in a different format.

## Examples

``` r
# \donttest{
learningCurve <- data.frame(
  trainFraction = c(0.25, 0.50, 0.75),
  Train_populationSize = c(250, 500, 750),
  Train_outcomeCount = c(25, 50, 75),
  Train_AUROC = c(0.82, 0.79, 0.77),
  Test_AUROC = c(0.68, 0.72, 0.75)
)
plotLearningCurve(learningCurve)

# }
```
