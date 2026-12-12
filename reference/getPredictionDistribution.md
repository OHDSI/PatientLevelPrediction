# Calculates the prediction distribution

Calculates the prediction distribution

## Usage

``` r
getPredictionDistribution(
  prediction,
  predictionType = "binary",
  typeColumn = "evaluation"
)
```

## Arguments

- prediction:

  A prediction object

- predictionType:

  The type of prediction (binary or survival)

- typeColumn:

  A column that is used to stratify the results

## Value

The 0.00, 0.1, 0.25, 0.5, 0.75, 0.9, 1.00 quantile pf the prediction,
the mean and standard deviation per class

## Details

Calculates the quantiles from a predition object

## Examples

``` r
prediction <- data.frame(rowId = 1:100, 
                         outcomeCount = stats::rbinom(1:100, 1, prob=0.5), 
                         value = runif(100), 
                         evaluation = rep("Train", 100))
getPredictionDistribution(prediction)
#>   class PersonCount averagePredictedProbability StDevPredictedProbability
#> 1     0          51                   0.4791701                 0.3174206
#> 2     1          49                   0.4014959                 0.2658072
#>   MinPredictedProbability P05PredictedProbability P25PredictedProbability
#> 1             0.006921040              0.05281892               0.1585381
#> 2             0.007417523              0.03399552               0.1667830
#>   MedianPredictedProbability P75PredictedProbability P95PredictedProbability
#> 1                  0.5393603               0.7637245               0.9411549
#> 2                  0.3883403               0.5764457               0.8545851
#>   MaxPredictedProbability evaluation
#> 1               0.9875162      Train
#> 2               0.9009653      Train
```
