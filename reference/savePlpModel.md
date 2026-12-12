# Saves the plp model

Saves the plp model

## Usage

``` r
savePlpModel(plpModel, dirPath)
```

## Arguments

- plpModel:

  A trained classifier returned by running `runPlp()$model`

- dirPath:

  A location to save the model to

## Value

                        The directory path where the model was saved

## Details

Saves the plp model to a user specificed folder

## Examples

``` r
# \donttest{
plpModel <- createGlmModel(
  coefficients = data.frame(covariateId = c(1002, 8532001), coefficient = c(0.05, 0.3)),
  intercept = -2
)
saveLoc <- file.path(tempdir(), "savePlpModel")
path <- savePlpModel(plpModel, file.path(saveLoc, "savedModel"))
#> Creating directory to save model
# show the saved model
dir(path, full.names = TRUE)
#> [1] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/attributes.json"        
#> [2] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/covariateImportance.csv"
#> [3] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/model.json"             
#> [4] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/modelDesign.json"       
#> [5] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/preprocessing.json"     
#> [6] "/tmp/RtmpFg5pqW/savePlpModel/savedModel/trainDetails.json"      

# clean up
unlink(saveLoc, recursive = TRUE)
# }
```
