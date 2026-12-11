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
#> [1] "/tmp/RtmpqNUGip/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file20871161a4af"                      
#>  [5] "file208715fb90ad.duckdb"               
#>  [6] "file208715fb90ad.duckdb.wal"           
#>  [7] "file20871c7676d5"                      
#>  [8] "file208724383171.duckdb"               
#>  [9] "file208724383171.duckdb.wal"           
#> [10] "file208746871978.duckdb"               
#> [11] "file208746871978.duckdb.wal"           
#> [12] "file20875f53a5c.duckdb"                
#> [13] "file20876e28d376.duckdb"               
#> [14] "file20876e28d376.duckdb.wal"           
#> [15] "file208770920acd"                      
#> [16] "file208774f1bf6c.duckdb"               
#> [17] "file208774f1bf6c.duckdb.wal"           
#> [18] "file2087761d7a14.duckdb"               
#> [19] "file2087761d7a14.duckdb.wal"           
#> [20] "file20877dfa9593"                      
#> [21] "prediction.json"                       
#> [22] "temp_libpath20875146c4cb"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
