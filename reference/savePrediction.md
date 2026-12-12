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
#> [1] "/tmp/RtmpFg5pqW/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file1f8c162e8d5"                       
#>  [5] "file1f8c1db3b9c5"                      
#>  [6] "file1f8c32cf2a2b.duckdb"               
#>  [7] "file1f8c32cf2a2b.duckdb.wal"           
#>  [8] "file1f8c4331be65"                      
#>  [9] "file1f8c4daec1a0.duckdb"               
#> [10] "file1f8c4daec1a0.duckdb.wal"           
#> [11] "file1f8c5539158a.duckdb"               
#> [12] "file1f8c70911dbd.duckdb"               
#> [13] "file1f8c760a91db"                      
#> [14] "prediction.json"                       
#> [15] "temp_libpath1f8c1c6e696f"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
