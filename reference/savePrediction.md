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
#> [1] "/tmp/RtmpqUALGe/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file207414d4d615.duckdb"               
#>  [5] "file207414d4d615.duckdb.wal"           
#>  [6] "file20741ce26cb1.duckdb"               
#>  [7] "file20741ce26cb1.duckdb.wal"           
#>  [8] "file207420f3a765"                      
#>  [9] "file2074231343ba.duckdb"               
#> [10] "file207436be1bf9.duckdb"               
#> [11] "file207436be1bf9.duckdb.wal"           
#> [12] "file20743df97e8e"                      
#> [13] "file20743eb1af7c.duckdb"               
#> [14] "file20743eb1af7c.duckdb.wal"           
#> [15] "file20745d41dd78.duckdb"               
#> [16] "file20745d41dd78.duckdb.wal"           
#> [17] "file207468c3af0d.duckdb"               
#> [18] "file207468c3af0d.duckdb.wal"           
#> [19] "file207478139c36"                      
#> [20] "file20747c42c7b1"                      
#> [21] "prediction.json"                       
#> [22] "temp_libpath207420edd826"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
