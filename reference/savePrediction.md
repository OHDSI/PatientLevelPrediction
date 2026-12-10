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
#> [1] "/tmp/Rtmpm47rJe/prediction.json"
dir(saveLoc)
#>  [1] "bslib-75c6fa7174b435157de4484d8e348aad"
#>  [2] "downlit"                               
#>  [3] "duckdb"                                
#>  [4] "file204e1ce53c40.duckdb"               
#>  [5] "file204e1ce53c40.duckdb.wal"           
#>  [6] "file204e233e6d3f.duckdb"               
#>  [7] "file204e233e6d3f.duckdb.wal"           
#>  [8] "file204e438c9160.duckdb"               
#>  [9] "file204e438c9160.duckdb.wal"           
#> [10] "file204e4940a159"                      
#> [11] "file204e504d5352.duckdb"               
#> [12] "file204e504d5352.duckdb.wal"           
#> [13] "file204e5c54793f"                      
#> [14] "file204e65deff2f"                      
#> [15] "file204e666e01ff.duckdb"               
#> [16] "file204e666e01ff.duckdb.wal"           
#> [17] "file204e6da29194"                      
#> [18] "file204e7f77872c.duckdb"               
#> [19] "file204eea804ea.duckdb"                
#> [20] "file204eea804ea.duckdb.wal"            
#> [21] "prediction.json"                       
#> [22] "temp_libpath204e5ca43f8e"              

# clean up
unlink(file.path(saveLoc, "prediction.json"))
```
