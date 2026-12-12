# Loads the prediction dataframe to json

Loads the prediction dataframe to json

## Usage

``` r
loadPrediction(fileLocation)
```

## Arguments

- fileLocation:

  The location with the saved prediction

## Value

                                The prediction data.frame

## Details

Loads the prediciton json file

## Examples

``` r
# \donttest{
prediction <- data.frame(
  rowIds = c(1, 2, 3),
  outcomeCount = c(0, 1, 0),
  value = c(0.1, 0.9, 0.2)
)
saveLoc <- file.path(tempdir(), "loadPrediction")
dir.create(saveLoc, recursive = TRUE)
savePrediction(prediction, saveLoc)
#> [1] "/tmp/RtmpFg5pqW/loadPrediction/prediction.json"
dir(saveLoc)
#> [1] "prediction.json"
loadedPrediction <- loadPrediction(file.path(saveLoc, "prediction.json"))
# clean up
unlink(saveLoc, recursive = TRUE)
# }
```
