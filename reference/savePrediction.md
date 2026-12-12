# Saves the prediction dataframe to a json file

Saves the prediction dataframe to a json file

## Usage

``` r
savePrediction(prediction, dirPath, fileName = "prediction.json")
```

## Arguments

- prediction:

  The prediciton data.frame

- dirPath:

  The directory to save the prediction json

- fileName:

  The name of the json file that will be saved

## Value

                           The file location where the prediction was saved

## Details

Saves the prediction data frame returned by predict.R to an json file
and returns the fileLocation where the prediction is saved

## Examples

``` r
prediction <- data.frame(
  rowIds = c(1, 2, 3),
  outcomeCount = c(0, 1, 0),
  value = c(0.1, 0.9, 0.2)
)
saveLoc <- file.path(tempdir())
savePrediction(prediction, saveLoc)
#> [1] "/tmp/RtmpEZoLmB/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file21a41a0ec7e1"                      
#>  [5] "file21a4220031e3"                      
#>  [6] "file21a422c5037f.duckdb"               
#>  [7] "file21a422c5037f.duckdb.wal"           
#>  [8] "file21a468e4cd42"                      
#>  [9] "file21a46f1e4ab0"                      
#> [10] "file21a47296185b.duckdb"               
#> [11] "file21a47296185b.duckdb.wal"           
#> [12] "file21a475797751.duckdb"               
#> [13] "file21a475fdf323.duckdb"               
#> [14] "prediction.json"                       
#> [15] "temp_libpath21a47b0b8ced"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
