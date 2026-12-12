# loads the plp model

loads the plp model

## Usage

``` r
loadPlpModel(dirPath)
```

## Arguments

- dirPath:

  The location of the model

## Value

                        The plpModel object

## Details

Loads a plp model that was saved using
[`savePlpModel()`](https://ohdsi.github.io/PatientLevelPrediction/reference/savePlpModel.md)

## Examples

``` r
# \donttest{
plpModel <- createGlmModel(
  coefficients = data.frame(covariateId = c(1002, 8532001), coefficient = c(0.05, 0.3)),
  intercept = -2
)
saveLoc <- file.path(tempdir(), "loadPlpModel")
savePlpModel(plpModel, file.path(saveLoc, "savedModel"))
#> Creating directory to save model
#> [1] "/tmp/RtmpEZoLmB/loadPlpModel/savedModel"
loadedModel <- loadPlpModel(file.path(saveLoc, "savedModel"))
# show design of loaded model
str(loadedModel$modelDesign)
#> List of 12
#>  $ targetId                  : NULL
#>  $ outcomeId                 : NULL
#>  $ restrictPlpDataSettings   :List of 5
#>   ..$ studyStartDate   : chr ""
#>   ..$ studyEndDate     : chr ""
#>   ..$ firstExposureOnly: logi FALSE
#>   ..$ washoutPeriod    : int 0
#>   ..$ sampleSize       : NULL
#>   ..- attr(*, "class")= chr "restrictPlpDataSettings"
#>  $ covariateSettings         :List of 40
#>   ..$ temporal                          : logi FALSE
#>   ..$ temporalSequence                  : logi FALSE
#>   ..$ DemographicsGender                : logi TRUE
#>   ..$ DemographicsAgeGroup              : logi TRUE
#>   ..$ DemographicsRace                  : logi TRUE
#>   ..$ DemographicsEthnicity             : logi TRUE
#>   ..$ DemographicsIndexYear             : logi TRUE
#>   ..$ DemographicsIndexMonth            : logi TRUE
#>   ..$ ConditionGroupEraLongTerm         : logi TRUE
#>   ..$ ConditionGroupEraShortTerm        : logi TRUE
#>   ..$ DrugGroupEraLongTerm              : logi TRUE
#>   ..$ DrugGroupEraShortTerm             : logi TRUE
#>   ..$ DrugGroupEraOverlapping           : logi TRUE
#>   ..$ ProcedureOccurrenceLongTerm       : logi TRUE
#>   ..$ ProcedureOccurrenceShortTerm      : logi TRUE
#>   ..$ DeviceExposureLongTerm            : logi TRUE
#>   ..$ DeviceExposureShortTerm           : logi TRUE
#>   ..$ MeasurementLongTerm               : logi TRUE
#>   ..$ MeasurementShortTerm              : logi TRUE
#>   ..$ MeasurementRangeGroupLongTerm     : logi TRUE
#>   ..$ MeasurementRangeGroupShortTerm    : logi TRUE
#>   ..$ MeasurementValueAsConceptLongTerm : logi TRUE
#>   ..$ MeasurementValueAsConceptShortTerm: logi TRUE
#>   ..$ ObservationLongTerm               : logi TRUE
#>   ..$ ObservationShortTerm              : logi TRUE
#>   ..$ ObservationValueAsConceptLongTerm : logi TRUE
#>   ..$ ObservationValueAsConceptShortTerm: logi TRUE
#>   ..$ CharlsonIndex                     : logi TRUE
#>   ..$ Dcsi                              : logi TRUE
#>   ..$ Chads2                            : logi TRUE
#>   ..$ Chads2Vasc                        : logi TRUE
#>   ..$ includedCovariateConceptIds       : list()
#>   ..$ includedCovariateIds              : list()
#>   ..$ addDescendantsToInclude           : logi FALSE
#>   ..$ excludedCovariateConceptIds       : list()
#>   ..$ addDescendantsToExclude           : logi FALSE
#>   ..$ shortTermStartDays                : int -30
#>   ..$ mediumTermStartDays               : int -180
#>   ..$ endDays                           : int 0
#>   ..$ longTermStartDays                 : int -365
#>   ..- attr(*, "class")= chr "covariateSettings"
#>   ..- attr(*, "fun")= chr "getDbDefaultCovariateData"
#>  $ populationSettings        :List of 13
#>   ..$ binary                        : logi TRUE
#>   ..$ includeAllOutcomes            : logi TRUE
#>   ..$ firstExposureOnly             : logi FALSE
#>   ..$ washoutPeriod                 : int 0
#>   ..$ removeSubjectsWithPriorOutcome: logi TRUE
#>   ..$ priorOutcomeLookback          : int 99999
#>   ..$ requireTimeAtRisk             : logi TRUE
#>   ..$ minTimeAtRisk                 : int 364
#>   ..$ riskWindowStart               : int 1
#>   ..$ startAnchor                   : chr "cohort start"
#>   ..$ riskWindowEnd                 : int 365
#>   ..$ endAnchor                     : chr "cohort start"
#>   ..$ restrictTarToCohortEnd        : logi FALSE
#>   ..- attr(*, "class")= chr "populationSettings"
#>  $ sampleSettings            :List of 1
#>   ..$ :List of 2
#>   .. ..$ numberOutcomestoNonOutcomes: int 1
#>   .. ..$ sampleSeed                 : int 1
#>   .. ..- attr(*, "class")= chr "sampleSettings"
#>   .. ..- attr(*, "fun")= chr "sameData"
#>  $ featureEngineeringSettings:List of 1
#>   ..$ : Named list()
#>   .. ..- attr(*, "class")= chr "featureEngineeringSettings"
#>   .. ..- attr(*, "fun")= chr "sameData"
#>  $ preprocessSettings        :List of 3
#>   ..$ minFraction     : int 0
#>   ..$ normalize       : logi FALSE
#>   ..$ removeRedundancy: logi FALSE
#>   ..- attr(*, "class")= chr "preprocessSettings"
#>  $ modelSettings             :List of 3
#>   ..$ param    :List of 1
#>   .. ..$ model:List of 4
#>   .. .. ..$ intercept         : int -2
#>   .. .. ..$ coefficients      :'data.frame': 2 obs. of  2 variables:
#>   .. .. .. ..$ covariateId: int [1:2] 1002 8532001
#>   .. .. .. ..$ coefficient: num [1:2] 0.05 0.3
#>   .. .. ..$ mapping           : chr "logistic"
#>   .. .. ..$ predictionFunction: chr "PatientLevelPrediction::predictGlm"
#>   ..$ settings :List of 5
#>   .. ..$ modelName          : chr "existingGlm"
#>   .. ..$ predict            : chr "predictGlm"
#>   .. ..$ saveType           : chr "RtoJson"
#>   .. ..$ modelType          : chr "binary"
#>   .. ..$ requiresDenseMatrix: logi FALSE
#>   ..$ modelName: chr "existingGlm"
#>   ..- attr(*, "class")= chr "modelSettings"
#>  $ splitSettings             :List of 4
#>   ..$ test : num 0.25
#>   ..$ train: num 0.75
#>   ..$ seed : int 123
#>   ..$ nfold: int 3
#>   ..- attr(*, "class")= chr "splitSettings"
#>   ..- attr(*, "fun")= chr "randomSplitter"
#>  $ hyperparameterSettings    :List of 7
#>   ..$ search               : chr "grid"
#>   ..$ tuningMetric         :List of 4
#>   .. ..$ fun     :function (prediction)  
#>   .. ..$ maximize: logi TRUE
#>   .. ..$ name    : chr "AUC"
#>   .. ..$ funArgs : list()
#>   ..$ sampleSize           : NULL
#>   ..$ randomSeed           : NULL
#>   ..$ generator            : NULL
#>   ..$ validation           : chr "cv"
#>   ..$ tuningMetricIsDefault: logi TRUE
#>   ..- attr(*, "class")= chr "hyperparameterSettings"
#>  $ executeSettings           :List of 6
#>   ..$ runSplitData         : logi TRUE
#>   ..$ runSampleData        : logi FALSE
#>   ..$ runFeatureEngineering: logi FALSE
#>   ..$ runPreprocessData    : logi TRUE
#>   ..$ runModelDevelopment  : logi TRUE
#>   ..$ runCovariateSummary  : logi TRUE
#>   ..- attr(*, "class")= chr "executeSettings"
#>  - attr(*, "class")= chr "modelDesign"

# clean up
unlink(saveLoc, recursive = TRUE)
# }
```
