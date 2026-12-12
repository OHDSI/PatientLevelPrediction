# Get a demographic summary

Get a demographic summary

## Usage

``` r
getDemographicSummary(prediction, predictionType, typeColumn = "evaluation")
```

## Arguments

- prediction:

  A prediction object

- predictionType:

  The type of prediction (binary or survival)

- typeColumn:

  A column that is used to stratify the results

## Value

A dataframe with the demographic summary

## Details

Generates a data.frame with a prediction summary per each 5 year age
group and gender group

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
demographicSummary <- getDemographicSummary(
  prediction,
  "binary",
  typeColumn = "evaluationType"
)
# show the demographic summary dataframe
str(demographicSummary)
#> 'data.frame':    22 obs. of  12 variables:
#>  $ ageGroup                   : chr  "Age group: 25-29" "Age group: 25-29" "Age group: 30-34" "Age group: 30-34" ...
#>  $ genGroup                   : chr  "Female" "Male" "Female" "Male" ...
#>  $ PersonCountAtRisk          : int  6 11 11 13 6 6 13 10 9 12 ...
#>  $ PersonCountWithOutcome     : num  4 7 6 5 3 2 10 5 4 6 ...
#>  $ averagePredictedProbability: num  0.816 0.591 0.473 0.467 0.467 ...
#>  $ StDevPredictedProbability  : num  0.215 0.31 0.315 0.313 0.339 ...
#>  $ MinPredictedProbability    : Named num  0.388945 0.089981 0.001571 0.000239 0.029086 ...
#>   ..- attr(*, "names")= chr [1:22] "0%" "0%" "0%" "0%" ...
#>  $ P25PredictedProbability    : Named num  0.843 0.378 0.239 0.305 0.236 ...
#>   ..- attr(*, "names")= chr [1:22] "25%" "25%" "25%" "25%" ...
#>  $ P50PredictedProbability    : Named num  0.883 0.592 0.475 0.432 0.475 ...
#>   ..- attr(*, "names")= chr [1:22] "50%" "50%" "50%" "50%" ...
#>  $ P75PredictedProbability    : Named num  0.926 0.866 0.756 0.632 0.673 ...
#>   ..- attr(*, "names")= chr [1:22] "75%" "75%" "75%" "75%" ...
#>  $ MaxPredictedProbability    : Named num  0.971 0.963 0.935 0.974 0.926 ...
#>   ..- attr(*, "names")= chr [1:22] "100%" "100%" "100%" "100%" ...
#>  $ evaluation                 : chr  "Test" "Test" "Test" "Test" ...
# }
```
