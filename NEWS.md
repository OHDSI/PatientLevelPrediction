PatientLevelPrediction development
=================================

This release fixes the findings of a review of the whole package. Many of the
fixes change results; "Changes to results" says where, so that affected models
can be refitted or re-evaluated.

## Breaking changes
- PatientLevelPrediction needs Cyclops 4.0.0 or later.
- `setIterativeHardThresholding()` uses IterativeHardThresholding 2.0.0 or
  later, which fits L0-constrained logistic regression with a small ridge
  penalty as its documentation describes (version 1.0.3 ran Broken Adaptive
  Ridge with a cap of `K`). New arguments: `variance`, `algorithm`, `control`
  and `oneStandardError`; `threads` is no longer used. `K` and `variance` can
  be vectors, and the generic hyperparameter search then chooses them on the
  training folds, as for other models, by the held-out log-likelihood (or the
  `tuningMetric` of the hyperparameter settings). Each fold is converted to
  Cyclops data once and starts each candidate from its own nearest earlier
  fit, and `createHyperparameterSettings(foldWorkers = )` fits the folds in
  parallel. `K` counts only penalized covariates, so `K = 10` gives 10
  covariates instead of 9, and the default `K` is now 25 (was 10; still 10
  with `algorithm = "legacy"`); with fewer covariates than `K`, the model has
  all of them. The second argument is now `variance` instead of `penalty`, so
  `setIterativeHardThresholding(10, 2)` gives a warning and fits ridge variance
  2 instead of penalty 2; give the arguments by name. `exclude` takes covariate
  ids only (not `"(Intercept)"`, which is not penalized unless `forceIntercept
  = TRUE`). The model
  is saved as its coefficients and predicts new data like `createGlmModel()`
  models. `penalty`, `fitBestSubset`, `initialRidgeVariance`, `tolerance`,
  `maxIterations`, `threshold` and `delta` are only accepted with `algorithm =
  "legacy"`, which runs 1.0.3 unchanged (deprecated) through
  `fitCyclopsModel()`. Model settings saved by earlier versions run the legacy
  algorithm, with a warning, so that their models can be refitted.
- `createPlpResultTables()` now defaults to `deleteTables = FALSE`, and
  `deleteTables = TRUE` removes the existing results from a complete schema.
  `insertResultsToSqlite()` (new `deleteTables` argument, default `TRUE`) and
  `viewPlp()` replace the database contents instead of keeping the analyses of
  earlier runs.
- `createDefaultSplitSetting()` defaults `trainFraction` to `1 - testFraction`
  and stops when the fractions sum to more than 1. Calls that set `testFraction`
  other than 0.25 without `trainFraction` get different splits.
- scikit-learn AdaBoost models are fitted with SAMME and keep the saved
  algorithm when loaded. SAMME.R models stop with an error on recent
  scikit-learn instead of giving different risks.

## New features
- The hyperparameter search can tune models that start from earlier fits.
  A model's settings can name optional hooks: `prepareFold` (prepares each
  fold's training data once, for example as a Cyclops data object), a `train`
  function with a `context` argument (gets the state its fold kept from the
  earlier candidates), `updateState` (what the fold keeps), `fitInfo` (small
  results kept in the search history) and `parallelFolds`. The state never
  leaves its fold, and the final fit on all training rows starts without it.
  Models without these hooks are fitted as before.
- `createHyperparameterSettings()` gains `foldWorkers` (fit the folds in
  parallel worker processes, for models that support it, with the same
  results as one worker), `selector` (how the candidate is chosen from the
  history, for example a one-standard-error rule) and `generatorArgs` (a
  generator can be given by name, so that it survives saving as JSON). A
  model can name its default tuning metric and selector; the result database
  records the metric the model was tuned on.
- An interrupted hyperparameter search can resume, for models that ask for it
  with `resumeSearch = TRUE` in their settings (or for every model with
  `options(plp.resumeSearch = TRUE)`). `runPlp()` and `fitPlp()` then save the
  search under the analysis folder after each candidate, and a rerun with the
  same data and settings goes on after the last finished candidate, with the
  same result as an uninterrupted search. `runPlp()` removes the saved search
  once the result is saved and every step succeeded. A model can name a
  `fingerprint` function for data or settings PLP cannot look into. See
  "Resuming an interrupted search" in the custom models vignette.
- `runPlp()` no longer stops with an error when the prediction on the test
  set fails; the error is logged and the result has no test predictions, as
  intended.
- New exported `logLikelihoodMetric` (mean held-out log-likelihood);
  `aucMetric` and `auprcMetric` are now exported too.
- A tuning metric can be `NA` for a fold, for example the AUC of a fold with
  one class; the fold is left out of the mean instead of stopping the search.
- Custom feature engineering steps change the data they are given and record
  themselves with the new exported `recordFeatureEngineeringStep()`; the custom
  feature engineering vignette describes the contract. Steps recorded the old
  way still work.
- `createIterativeImputer()` keeps a seed for the random draws of predictive
  mean matching (`methodSettings$pmm$seed`, drawn when not given), so
  imputations can be reproduced from the settings.
- Faster runs that use less disk: fewer copies of the covariate data in
  covariate summaries, tidying and feature engineering at prediction,
  imputation, normalization, sampling and sparse matrix building, and the
  copies a run makes are closed instead of staying on disk until garbage
  collection.
- Model hooks (fit function, `prepareData`, `train`, `predict`,
  `variableImportance`, `saveType`) and the functions of feature engineering,
  sampling and splitting settings are found the same way everywhere: a
  function, a function name, or `"pkg::fn"` from a package that is loaded but
  not attached. A missing function stops with a message naming the hook.
- All hooks are looked up before fitting, so a misspelled one fails before
  the hyperparameter search instead of after it.
- `prepareData` gets the model settings when it has a `settings` argument.
- A save handler can name the file it writes in the model folder (`fileName`,
  a plain name, default `"model.json"`).
- New exported `stopCandidate()`: a model's train or predict function calls it
  when a hyperparameter candidate cannot be fitted (for example out of
  memory). The search warns, records the candidate with its message and goes
  on. Any other error still stops the search.
- Errors in a model's variable importance are logged as warnings instead of
  information.
- `createLearningCurve()` takes `hyperparameterSettings`.
- `createHyperparameterSettings(validation = "trainValidation")` fits each
  hyperparameter candidate once, on all folds but the last, and scores it on
  the last fold, instead of once per fold; for models where one fit takes
  long. The predictions kept from the search then have evaluationType
  `"TrainValidation"` instead of `"CV"`. Cyclops models ignore it.
- The custom models vignette describes the current model interface.

## Changes to results
### Evaluation
- The scaled Brier score is scaled by the observed prevalence. It changes
  wherever mean predicted risk differs from prevalence and can be negative for
  miscalibrated models; single-class groups give NA.
- Calibration E-statistics (Eavg, E90, Emax) include predictions of exactly 0
  or 1, and give NA instead of 0 when they cannot be estimated.
- Average precision treats tied scores as one threshold, which changes it for
  models with tied predictions such as tree models.
- F1 is 0 instead of NaN or NA at thresholds that capture no cases.
- `calibrationLine()` bases the Hosmer-Lemeshow degrees of freedom on occupied
  groups.
- Pooled covariate summaries count the subgroups in which a sparse covariate is
  absent, so pooled `CovariateMean` and `CovariateStDev` change, and with labels
  and strata also outcome-group means and `StandardizedMeanDiff`.
- Unknown gender concepts are reported as Unknown instead of Female in
  demographic summaries, stored results and plots.
- The "Person count" per outcome in `summary.plpData()` counts distinct people.

### Survival models
- Survival models are predicted and evaluated at the end of the risk window.
  The default window (days 1 to 365) keeps its 365-day horizon; windows that
  start at day 0 use day 366, and delayed windows get their statistics and
  calibration at the window end. Models whose window ends are anchored
  differently stop instead of giving risks at the wrong time.
- Survival calibration is evaluated at the prediction timepoint; bins without
  enough follow-up give NA.
- Survival statistics that cannot be estimated give NA instead of 0 or -1.
- Survival net benefit and threshold summaries are computed on predicted
  probabilities. Models whose predictions are not probabilities, such as a Cox
  model without baseline survival, get no threshold summary and a logged error.
- Cox absolute risks from `setCoxModel()` include the Cyclops baseline offset,
  which changes calibration and the Brier score but not the AUC. Models saved by
  earlier versions keep the old risks until refitted.
- Survival demographic summaries keep event-free, all-event and single-person
  groups, some with NA observed risk.
- Survival `weakRecalibration` uses the prediction horizon and no longer
  truncates follow-up at cohort end.
- `outcomeSurvivalPlot()` measures time from the start of the risk window.
- Plots: survival net benefit curves account for censoring,
  `plotSparseCalibration2()` uses the stored Kaplan-Meier bounds, and
  `plotSparseCalibration()` draws the pointwise interval of the fitted line.
  `plotSmoothCalibration()` stops for survival models (#270).

### Population, splitting and sampling
- With `restrictTarToCohortEnd = TRUE` and only same-day episodes, time at risk
  ends at cohort end.
- With `binary = FALSE` and recurrent outcomes, patients with more than one
  outcome stay in stratified and time splits, and xgboost, LightGBM and
  scikit-learn models train on outcome presence.
- Oversampled cases get unique rowIds with matching folds and covariates.
  Every model trained with `type = "overSample"` changes and should be
  refitted; oversampling a fold without outcomes stops instead of hanging.
- Under- and oversampling keep the sole control or case of a fold.
- `plpData` saved with a custom population trains and evaluates on that
  population after loading.
- Fixed `createRestrictPlpDataSettings(sampleSize = )`, which gave a biased sample
  and failed on Oracle. It now orders people by a hash of their person ID, counts
  people instead of cohort entries, and keeps all entries of a sampled person.
  With `firstExposureOnly = FALSE`, the result can have more rows than
  `sampleSize`. Any analysis using `sampleSize` will get a different sample than
  before (#689).

### Models and tuning
- Lasso, ridge and Cox models select their variance by cross-validation on
  PatientLevelPrediction's training folds (the split settings) instead of
  folds Cyclops drew at random, and the out-of-fold predictions and CV AUC of
  lasso and ridge models come from Cyclops's refits of those folds at the
  selected variance. The selected variance, and so the model, can differ from
  earlier versions. Fitting is faster, as the folds are no longer refitted a
  second time from scratch. The `selectorType` model setting is gone.
- The CV predictions and CV AUC of iterative hard thresholding and broken
  adaptive ridge models also come from Cyclops, which fits the model on each
  fold's training rows. Iterative hard thresholding now selects its covariates
  within each fold. Before, the fold refits kept the covariates selected on all
  training rows, so its CV AUC was optimistic (and with Cyclops 4 the refits
  did not converge).
- Fixed coefficient matching and cross-validation refits when using `priorCoefs`
  with lasso or ridge logistic regression. Fitting no longer adds covariates to
  the input data. Source coefficients for covariates absent from target training
  are dropped, with their count logged (#684).
- `priorCoefs` passes the source model to Cyclops as one offset covariate,
  each patient's source linear predictor, instead of copied columns held at the
  source coefficients. The model is the same, but the copies lost their fixed
  values on Cyclops 3.7.1's extra cross-validation threads (the default
  `threads = -1`), which on a dense source made fitting up to 14 times slower and
  selected the wrong penalty. The copies also doubled the data for a dense
  source.
- A transfer model whose fit failed predicts the same risk for everyone, as
  other failed fits do, instead of predicting like the source model.
- Random hyperparameter searches use `randomSeed` when it is set, and restore
  the global random stream.
- Legacy and JSON-restored settings that request random or custom search get
  it.
- On ties in the tuning metric, the cross-validation predictions come from the
  selected candidate; per-fold scores are reported against their real folds.
- LightGBM covariate importance is mapped to the right covariates; predictions
  do not change.
- Newly saved GLM and Cyclops models keep full numeric precision.

### Feature engineering and imputation
- Replaying saved feature engineering no longer changes the caller's data, and
  every saved selector or spline step is applied at prediction.
- Models with feature engineering predict after saving and loading exactly as
  before saving.
- Spline components of covariates that share an ID prefix get separate columns.
- Normalizers include the implicit zeros of `missingMeansZero = "Y"` covariates
  when fitting and applying.
- The rare feature remover measures prevalence over the whole training
  population.
- Missingness is measured over the labeled population, so imputers can remove
  more features when some patients have no covariates.
- Missingness indicators get IDs that cannot collide with covariate IDs.
- `createSimpleImputer()` imputes prediction patients who have no numeric
  covariates.
- `createIterativeImputer()` imputes trained features missing from a prediction
  batch, and selects the rows to impute by rowId.
- `createIterativeImputer()` draws from its own seed, so its imputations differ
  from earlier versions for the same global seed.
- The scikit-learn iterative imputer saves its fitted steps and applies them in
  R at prediction, without Python.
- Temporal models with `removeRedundancy = TRUE` replay the deleted
  covariate-time pairs at prediction, with a FeatureExtraction version that
  records them.

### Cohort covariates and simulation
- Count covariates with an age interaction hold count times age (or log age).
- Count and age-interaction cohort covariates are marked as non-binary, so
  normalizers scale them; their analysisId is the configured value plus 1000.
- `getCohortCovariateData()` applies `cohortIds` to the target cohort.
- The `analysisRef` of cohort covariates has one row per analysisId, so
  FeatureExtraction aggregates them correctly.
- `simulatePlpData()` derives cohort gender and the gender covariates from one
  draw, so seeded output from profiles with gender covariates changes, and keeps
  the configured outcome IDs in metadata and attrition.
- `simulatePlpData()` builds the covariates before any Andromeda work and gives
  each outcome its own seed, so its output for a given seed changes once and no
  longer depends on Andromeda.

### Validation, recalibration, diagnostics and importance
- External validation extracts data separately for models that define
  covariates differently.
- `recalibrationInTheLarge` matches mean predicted and observed risk, each
  recalibration method is fitted on the original predictions, and
  `recalibratePlpRefit()` restricts covariates to the new population and
  returns one prediction per patient. A failed recalibration no longer discards
  the validation results.
- Leakage diagnostics read temporal, detailed and cohort covariate windows;
  windows that cannot be determined give Unknown. Risk sets are counted on the
  index time axis.
- `pfi()` permutes features only within the evaluated population and keeps
  unrelated predictors when permuting categorical features.
- Direct `predictPlp()` calls on sparse models (xgboost, LightGBM,
  scikit-learn) return exactly the given population.

### Results database
- Analyses that differ only in a custom generator, a custom tuning metric or
  disabled preprocessing keep separate model designs.
- Re-uploading a model updates its stored row, and a re-upload without a
  summary removes the earlier one.
- Full cohort definitions are stored on PostgreSQL, SQL Server and other
  platforms.

## Bug fixes
- `extractDatabaseToCsv()` applies `minCellCount`. It looked the rules up by
  the upper case table name and found none, so the CSV files, which Strategus
  shares, kept counts of any size. The rules now also cover the threshold
  summary (a row's counts and rates), the attrition, the population size
  and outcome count of the evaluation statistics, the Kaplan-Meier counts and
  participant sizes of the diagnostics, and the attrition saved with each
  model in the `models` folder. Values that give a censored
  count back are censored with it: covariate means and the standardized mean
  difference, observed incidences, and the predicted risks of a small group.
  The three covariate counts are censored together, as their sum gave a
  censored count back. `savePlpShareable()` uses the same rules, so its
  threshold summary, calibration summary, prediction distribution and
  evaluation statistics are censored too; it still leaves censored cells empty
  and defaults to `minCellCount = 10`.
- Fixed `pfi()` for models other than Cyclops models (xgboost, LightGBM,
  scikit-learn, R classifiers, and existing GLM and scikit-learn models), which
  failed since 6.6.0 with "'what' must be a function or character string".
- Fixed `createSklearnModel()` without a `covariateMap`, which failed since
  6.4.0 (#531).
- Fixed `setPythonEnvironment()` with virtual environments.
- Fixed feature engineering on `simulatePlpData()` data: its `analysisRef` had
  no `isBinary` or `missingMeansZero`, so normalizers and imputers failed.
  Profiles made by `createSimulationProfile()` keep the `analysisRef` of their
  data.
- Saving a model whose `saveType` cannot be found stops instead of saving
  nothing.
- Cyclops models warn about each non-default hyperparameter setting they
  ignore; before, only when both the search and the tuning metric were changed.
- Fixed normalizer models in external validation, after reloading, and in
  `runPlp()` with a covariate summary, and saved rare feature removers on plain
  `plpData`, which all failed.
- Fixed imputers that apply saved settings to full `plpData` objects, and
  iterative imputers saved in the old format whose PMM model has no
  predictors.
- Fixed models saved by earlier versions whose normalizer or imputer learned an
  empty table.
- Fixed iterative imputation of patients whose PMM predictors were all unseen
  in training.
- Fixed PMM iterative imputation when sparse predictors are constant (or
  constant within a cross-validation fold), avoiding a `glmnet` 5.x sparse
  standardization failure.
- Fixed `createStratifiedImputationSettings()`, which did not work before.
- Fixed `setDecisionTree()` with a seed that is not an integer.
- Fixed loading tree models saved with older scikit-learn versions, which
  returned class counts instead of probabilities.
- Fixed saving and loading scikit-learn tree models (decision tree, random
  forest, AdaBoost) on scikit-learn 1.10 and later, while keeping compatibility
  with models saved on older scikit-learn versions.
- Fixed `covariateSummary()` with strata and no labels.
- Fixed `extractDatabaseToCsv()` with missing counts, which are now left
  uncensored.
- Fixed `viewPlp()` with a single external validation result.
- Survival calibration summaries are uploaded to the results database; they
  were dropped before (#691). `Migration_4` adds `observed_incidence_lb` and
  `observed_incidence_ub` (the Kaplan-Meier confidence bounds) to
  `calibration_summary`, `person_count_with_outcome` is NULL for survival rows,
  and survival summaries now include the predicted-risk statistics of each bin.
  An upload missing a column both model types share still warns. On export,
  survival bins with fewer than `minCellCount` events (incidence times number at
  risk) have their incidence and bounds censored.
- Models trained with `createPreprocessSettings(normalize = FALSE)` predict
  after `savePlpModel()` and `loadPlpModel()`, also when saved by earlier
  versions; `predictPlp()` stopped with "Data frame with at least one column
  required".
- `validateMultiplePlp()` stops with a clear message when it finds no analyses.

PatientLevelPrediction 6.7.0
============================

## New features
- Added `simulatePlpBenchmarkData()` to generate semi-synthetic benchmark data
  from covariate profiles or fitted PLP models.
- Added outcome-limited split settings for large data sets where training should
  use a target number of outcome-positive rows (#396).
- Added Broken Adaptive Ridge logistic regression via
  `setBrokenAdaptiveRidge()`, including automatic ridge initialization and
  out-of-fold penalty selection (#673).
- Added lifecycle-style custom hyperparameter generators.
- Persisted model names in the results data model for downstream viewers.

## Bug fixes
- Generated iterative hard thresholding CV predictions using fitted prior
  variances and restored intercept fitting.
- Ensured Cyclops CV refits honor thread, seed, tolerance, and iteration
  settings (#672).
- Validated simulation outcome covariates and added support for user-supplied
  PLP outcome models.
- Fixed scikit-learn SVC JSON loading to restore probability prediction,
  preserve sparse-model predictions, support dense models, and retain all-zero
  columns in sparse matrices (#682).
- Defaulted missing evaluation types in `evaluatePlp()`.
- Corrected imputation messages for the number of missing features.
- Added the existing `diagnostic_predictors.probast_id` column to the results
  data model specification (#674).

## Performance and maintenance
- Reduced hyperparameter database serialization overhead.
- Raised and tested minimum dependency versions and added an R 4.1.3 dependency
  floor check.

PatientLevelPrediction 6.6.0
======================

## New features
- Added flexible hyperparameter tuning with configurable tuning metrics and support for grid, random, and custom search strategies (#618).
- Standardized the non-Cyclops modeling interface to simplify tuning and maintenance of classification models (#618).
- Added ridge logistic regression settings via Cyclops with `setRidgeRegression()` (#621).
- Expanded imputation support and hardened the missing-indicator and predictive mean matching workflow (#622).
- Added support for using logits / linear predictors in rank-based metrics (#615).
- Persisted hyperparameter settings and model names in the results data model to improve downstream model identification and viewing (#633, #632).

## Bug fixes
- Improved upload of hyperparameter metadata and robustness of model settings persistence for database viewers and downstream tools (#628, #623).
- Ensured existing GLM and scikit-learn model settings retain model identity so uploads generate distinct model design records (#614).
- Fixed evaluation when outcomes are single-class (#624).
- Improved LightGBM model persistence using a more robust in-memory serialization path (#626).
- Removed deprecated sklearn AdaBoost usage for compatibility with newer scikit-learn versions (#627).
- Fixed serialization of `simpleImputer` metadata when saving PLP models (#630).
- Limited `batchRestrict` handling to SQLite-backed data to avoid incorrect behavior on other backends (#612).

## Performance and maintenance
- Improved `simpleImpute` performance for large feature sets (#629).
- Reduced GitHub Actions `R CMD check` runtime in CI (#625).

PatientLevelPrediction 6.5.1
======================
- [Feature] Added optional missingness indicators for features imputed with
  `createSimpleImputer()` and `createIterativeImputer()` via
  `addMissingIndicator` (default `FALSE` for backward compatibility)
- [Bug] Remove old R condition from Rd files throug new roxygen2 (PR #603)
- [Internal] Use reticulate's `py_require` for stating python dependencies (PR #600)
- [Bug] use `closeConnection` instead of `finalize` for RMM (PR #599)
- [Bug] Refresh the xgboost training call to remove watchlist/nthread deprecation warnings (PR #587)
- [Bug] Align querySql() usage and migration discovery with DatabaseConnector 7 to keep PLP uploads and exports working (PR #595)
- [Internal] Add pkgload to Suggests for dev/test tooling (PR #595)
- [Bug] Improve net benefit plot to handle multiple results and thresholdSummary (PR #586)

PatientLevelPrediction 6.5.0
======================
- [Feature] skip diagnostics when using `runMultiplePlp` (PR #581)
- [Bug] Add seed to `simulatePlpData` to stop convergence issues in examples (PR #583)
- [Bug] Conserve andromeda object when samplig (PR #579)
- [Bug] Fix `modelSettings` of existing GLM (PR #575)
- [Bug] Fix normalizers if feature is a constant (PR #573)
- [Bug] Fix failure of rclassifier and sklearn models with only one feature (PR #569)


PatientLevelPrediction 6.4.1
======================
- [Bug] Fix bug when sampleSize is NULL but restricting by dates in getPlpData (PR #559)
- [Bug] Add cohort definitions to external validation (PR #562)
- [Bug] Copy attributes correctly in new FE methods (PR #557)
- [Bug] Specify more settings for existing models (GLM and Scikit-learn) (PR #555)
- [Bug] temporal data compatibility (PR #554)
- [Bug] Specify start and endDays in cohortCovariates (PR #553)
- [Bug] Fix bugs when uploading same cohorts in parallel (PR #544)


PatientLevelPrediction 6.4.0
======================
- Official maintainer updated to Egill Fridgeirsson
- Feature: Added experimental imputation methods
    * Simple imputation using median or mean
    * Iterative imputation by chained equations using predictive mean matchin
- Feature: Added more feature engineering methods to deal with rare features and
 normalization of numerical features
    * Min/Max normalization
    * Robust normalization which normalizes by the interquartile range and
optionally squashes the features to a range -3 to 3
- Feature: Added existingSplit settings where users can split data bases on an 
existing split
- Feature: Added a net benefit plot `plotNetBenefit`
- Feature: Added timings that are printed to the log to most functions in the pipeline
- Feature: Now a model trained with `scikit-learn` in python can be converted with 
`createSklearnModel` and used to predict on new data with the package
- Feature: Added a convenience function `getEunomiaPlpData` to get some data
in one line.
- Docs: Added a new GIS example to the docs (thanks @jshoughtaling)
- Docs: All exported functions (about 120) now have runnable examples. All examples
are now conditinally executed if required. Shiny examples only executed in 
interactive sessions, examples using packages in suggests only executed if 
they are installed and so on.
- Docs: Fixed linting errors and R codestyle in docs to conform to HADES style
- Docs: Remove links to pdf's, point to website instead.
- Docs: Fix broken links in Readme and BuildingPredictiveModels vignette
- Internal: Added support for coming `duckdb` backed `Andromeda`
    * Only create indexes for `sqlite` backed `Andromeda`
- Internal: Removed the old simulationProfile and added a new one based on Eunomia
    * This will allow us to quickly simulate small datasets for examples
    * Manually specified an outcome model tailored to `Eunomia`
- Internal: Went through all tests and put `skip_if_offline` or `skip_if_not_installed`
where appropriate. Tests using `Eunomia` need internet and tests using any 
suggest packages need `skip_if_not_installed`. Put `skip_on_cran` for all 
tests requiring python
- Internal: Cleaned up dependencies. Moved what could be moved to suggest and put behind
a `rlang::check_installed` flag. This means the installation is much lighter if 
only using the basic functionality of the package, e.g. develop a model using 
Cyclops.
- CI: Use UV for python management on github actions and upgrade ubuntu version to 
24.04
- CI: Added an action to detect broken links in repo


PatientLevelPrediction 6.3.9
======================
- Hotfix adding schema to DatabaseConnector::getTableNames when creating results tables

PatientLevelPrediction 6.3.8
======================
- Add support for R4.4 
- Fix notes around documentation (vignette engine and brackets in itemize)
- Use webp image format where possible (not in pdfs) for smaller size
- Make sure random table names are unique in tests
- Remove remote info for Eunomia since it's in CRAN

PatientLevelPrediction 6.3.7
======================
- Clean up dependencies, tibble removed and IHT and ParallelLogger from CRAN
- Use cohortIds for cohortCovariates to comply with FeatureExtraction
- Add cdmDatabaseName from DatabaseDetails to model output
- Fix bug when attributes weren't preserved on trainData$covariateData after split
- Fix warnings in tests and speed them up
- Fix bug in assignment operator in configurePython
- Delay evaluation of plpData when using do.call like in learningCurves and 
runMultiplePlp
- Speed up population generation when subjectId's are distinct
- Fix bug when population was still generated when provided to runPlp

PatientLevelPrediction 6.3.6
======================
- fix bug with ohdsi shiny modules version check (issue 415)

PatientLevelPrediction 6.3.5
======================
- Fix sklearnToJson to be compatible with scikit-learn>=1.3
- Fix github actions so it's not hardcoded to use python 3.7


PatientLevelPrediction 6.3.4
======================
- added spline feature engineering 
- added age/sex stratified imputation feature engineering
- changed result table execution date types to varchar
- updated covariateSummary to use feature engineering

PatientLevelPrediction 6.3.3
======================
- fixed bug introduced with new reticulate update in model saving to json tests


PatientLevelPrediction 6.3.2
======================
- fixed bug with database insert if result is incomplete
- updated/fixed documentation (Egill)
- added model path to models (Henrik)
- updated hyper-parameter saving to data.frame and made consistent 

PatientLevelPrediction 6.3.1
======================
- fixed bug with multiple covariate settings in diagnose plp
- added min cell count when exporting database results to csv files
- light GBM added (thanks Jin Choi and Chungsoo Kim)
- fixed minor bugs when uploading results to database

PatientLevelPrediction 6.2.1
======================
- added ensure_installed("ResultModelManager") to getDataMigrator()

PatientLevelPrediction 6.1.0
======================
- shiny app is now using ShinyAppBuilder with a config saved in the /inst folder

PatientLevelPrediction 6.0.11
======================
- fixed bugs introduced when sklearn inputs changed
- added sklearn model being saved as jsons
- made changes around the DatabaseConnection get table names function to make it work for the updated DatabaseConnection
- removed check RAM stop (now it just warns)

PatientLevelPrediction 6.0.10
======================
- Updated test to skip test for FE setting if the model does not fit (this was causing occasional test fail)
- replaced .data$ with "" for all dplyr::select to remove warnings

PatientLevelPrediction 6.0.9
======================
- Fix bug with python type being required to be int

PatientLevelPrediction 6.0.8
======================
- Allow priorType to be passed down to getCV function in case prior is not 'laplace'
- Seed specified in Cyclops model wasn't passed to Cyclops

PatientLevelPrediction 6.0.7
======================
- fixed issue with shiny viewer converting connection details to large json

PatientLevelPrediction 6.0.6
======================
- added check for cdmDatabaseId into createDatabaseDetails
- added test for check for cdmDatabaseId into createDatabaseDetails to error when NULL
- removed session$onSessionEnded(shiny::stopApp)  from shiny server

PatientLevelPrediction 6.0.5
======================
- fixing cox predictions

PatientLevelPrediction 6.0.4
======================
- forcing cdmDatabaseId to be a string if integer is input

PatientLevelPrediction 6.0.3
======================
- replaced utils::read.csv with readr::read_csv when inserting results from csv

PatientLevelPrediction 6.0.2
======================
- replaced gsub with sub when inserting csvs to database

PatientLevelPrediction 6.0.1
======================
- saved result specification csv in windows to fix odd formating issue

PatientLevelPrediction 6.0.0
======================
- fixed sample data bugs
- updated to use v1.0.0 of OhdsiShinyModules
- updated plp database result tables to use the same structure for cohort and database as other HADES packages
- added function to insert csv results into plp database result tables
- added input for databaseId (database and version) when extracting data to be consistent with other HADES packages.  This is saved in plp objects.

PatientLevelPrediction 5.4.4
======================
- fixed issue with 'preprocess' vs 'preprocessing' inconsistently used across models
- added metaData tracking for feature engineering or preprocessing when predicting
- fixed issue with FE using trainData$covariateData metaData rather than trainData
- fixed bug when using sameData for FE

PatientLevelPrediction 5.4.3
======================
- pulled in multiple bug fixes and test improvements from Egill
- pulled in fix for learning curves from Henrik
- Pulled in fix for feature engineering from Solomon
- Cleaned check messages about comparing class(x) with a string by changing to inherits()

PatientLevelPrediction 5.4.2
======================
- removed json saving for sklearn models since sklearn-json is no longer working for the latest sklearn


PatientLevelPrediction 5.4.1
======================
- renamed the input corresponding to the string that gets appended to the results table names to tablePrefix
- fixed issues with system.file() from SqlRender code breaking the tests
- added an input fileAppend to the function that exports the database tables to csv files
- moved the plp model (including preprocessing details) outside of the result database (into a specified folder) due to the size of the objects (too large to insert into the database). 

PatientLevelPrediction 5.4.0
======================
- added saving of plp models into the result database 
- added default cohortDefinitions in runMultiplePlp

PatientLevelPrediction 5.3.3
======================
- added modelType to all models for database upload

PatientLevelPrediction 5.3.2
======================
- moved FeatureExtraction to depends 
- fixed using inherits()

PatientLevelPrediction 5.3.1
======================
- moved most of the shiny app code into OhdsiShinyModules
- removed shiny dependencies and added OhdsiShinyModules to suggests
- fixed bug with linux sklearn saving

PatientLevelPrediction 5.1.1
======================
- replaced cohortId to targetId for consistency throughout code

PatientLevelPrediction 5.1.0
======================
- replaced targetId in model design to cohortId for consistency throughout code
- replaced plpDataSettings to restrictPlpDataSettings to improve naming consistency 
- added ability to use initial population in runPlp by adding the population to plpData$population
- added splitSettings into modelDesign
- replaced saving json settings with ParallelLogger function
- updated database result schema (removed researcher_id from tables - if desired a new table with the setting_ids and researcher_id could be added, removed study tables and revised results table to performances table with a reference to model_design_id and development_database_id to enable validation results without a model to be inserted)
- added diagnostic code based on PROBAST
- added diagnostic shiny module
- added code to create sqlite database and populate in uploadToDatabase
- add code to convert runPlp+val to sqlite database when viewing shiny
- added code to extract database results into csv files: extractDatabaseToCsv()


PatientLevelPrediction 5.0.5
======================
- pulled in GBM update (default hyper-parameters and variable importance fix) work done by Egill (egillax)

PatientLevelPrediction 5.0.4
======================
- updated installation documents
- added tryCatch around plots to prevent code stopping

PatientLevelPrediction 5.0.3
======================
- updated result schema (added model_design table with settings and added attrition table)
- updated shiny app for new database result schema
- removed C++ code for AUC and Rcpp dependency, now using pROC instead as faster
- made covariate summary optional when externally validating 

PatientLevelPrediction 5.0.2
======================
- updated json structure for specifying study design (made it friendlier to read)
- includes smooth calibration plot fix - work done by Alex (rekkasa)
- fixed bug with multiple sample methods or feature engineering settings causing invalid error

PatientLevelPrediction 5.0.0
======================
- plpModel now saved as json files when possible
- Updated runPlp to make more modular
- now possible to customise data splitting, feature engineering, sampling (over/under) and learning algorithm
- added function for extracting cohort covariates
- updated evalaution to evaluate per strata (evaluation column)
- updated plpModel structure
- updated runPlp structure
- updated shiny and package to use tidyr and not reshape2
- sklearn learning algorithms share the same fit function
- r learning algorithms share the same fit function
- interface to cyclops code revised 
- ensemble learning removed (will be in separate package)
- deep learning removed (will be in DeepPatientLevelPrediction package)


PatientLevelPrediction 4.4.2
======================
- revised toSparseM() to do conversion in one go but check RAM availablility beforehand.
- removed temporal plpData conversion in toSparseM (this will be done in DeepPatientLevelPrediction)

PatientLevelPrediction 4.4.1
======================
- shiny can now read csv results
- objects loaded via loadPlpFromCsv() can be saved using savePlpResult()

PatientLevelPrediction 4.4.0
======================
- added database result storage 
- added interface to database results in shiny
- merged in shinyRepo that changed the shiny app to make it modular and added new features
- removed deep learning as this is being added into new OHDSI package DeepPatientLevelPrediction

PatientLevelPrediction 4.3.10
======================
- save xgboost model as json file for transparency
- set connectionDetails to NULL in getPlpData


PatientLevelPrediction 4.3.9
======================
- updated andromeda functions - restrict to pop and tidy covs for speed
- quick fix for GBM survival predicting negative values
- fixed occasional demoSum error for survival models
- updated index creation to use Andromeda function


PatientLevelPrediction 4.3.8
======================
- fixed bug when normalize data is false
- fixed bugs when single feature (gbm + python)
- updated GBM 

PatientLevelPrediction 4.3.7
======================
- updated calibration slope
- fixed missing age/gender in prediction
- fixed shiny intercept bug
- fixed diagnostic
- fixed missing covariateSettings in  load cvs plp

PatientLevelPrediction 4.3.6
======================
- Removed plpData from evaluation 
- Added recalibration into externalVal
- Updated shiny app for recalibration
- Added population creation setting to use cohortEndDate as timeAtRisk end 
- fixed tests

PatientLevelPrediction 4.3.3
======================
- Reduced imports by adding code to install some dependencies when used

PatientLevelPrediction 4.3.2
======================
- fixed csv result saving bug when no model param

PatientLevelPrediction 4.3.1
======================
- fixed r check vignette issues 
- added conda install to test 

PatientLevelPrediction 4.3.0
======================
- finalised permutation feature importance

PatientLevelPrediction 4.2.10
======================
- fixed deepNN index issue (reported on github - thanks dapritchard)
- add compression to python pickles
- removed requirement to have outcomeCount for prediction with python models

PatientLevelPrediction 4.2.9
======================
- cleaned all checks 
- fixed bug in python toSparseMatrix
- fixed warning in studyPop

PatientLevelPrediction 4.2.8
======================
- fixed bug (identified by Chungsoo) in covariateSummary
- fixed bug with thresholdSummary
- edited threshold summary function to make it cleaner
- added to ensemble where you can combine multiple models into an ensemble
- cleaned up the notes and tests
- updated simulated data covariateId in tests to use integer64
- fixed description imports (and sorted them)

PatientLevelPrediction 4.2.7
======================
- fixed Cox model calibration plots
- fixed int64 conversion bug

PatientLevelPrediction 4.2.6
======================
- added baseline risk to Cox model 

PatientLevelPrediction 4.2.3
======================
- updated shiny: added attrition and hyper-parameter grid search into settings

PatientLevelPrediction 4.2.2
======================
- updated shiny app added 95% CI to AUC in summary, size is now complete data size and there is a column valPercent that tells what percentage of the data were used for validation 

PatientLevelPrediction 4.2.1
======================
- updated GBMsurvival to use survival metrics and c-stat

PatientLevelPrediction 4.2.0
======================
- added survival metrics 

PatientLevelPrediction 4.1.0
======================
- added updates and fixes into master from development branch

PatientLevelPrediction 4.0.6
======================
- fixed bug with pdw data extraction due to multiple person_id columns
- fixed bug in shiny app converting covariate values due to tibble

PatientLevelPrediction 4.0.5
======================
- added calibration updates: cal-in-large, weak cal 
- updated smooth cal plot (sample for speed in big data)
- defaulted to 100 values in calibrationSummary + updated cal plot

PatientLevelPrediction 4.0.4
======================
- fixed backwards compat with normalization
- fixed python joblib dependancy 


PatientLevelPrediction 4.0.2
======================
- fixed bug in preprocessing 
- added cross validation aucs to LR, GBM, RF and MLP
- added more settings into MLP
- added threads option in LR


PatientLevelPrediction 4.0.1
======================
- fixed minor bug with shiny dependency 
- fixed some tests
- added standardizedMeanDiff to covariatesummary
- updated createStudyPopulation to make it cleaner to read and count outcome per TAR

PatientLevelPrediction 4.0.0
======================
- Andromeda replaced ff data objects
- added age/gender into cohort
- fixed python warnings
- updated shiny plp viewer

PatientLevelPrediction 3.0.16
======================
- Fixed bug when running multiple analyses using a data extraction sample with multiple covariate settings

PatientLevelPrediction 3.0.15
======================
- improved shiny PLP viewer
- added diagnostic shiny viewer

PatientLevelPrediction 3.0.14
======================
- updated external validate code to enable custom covariates using ATLAS cohorts
- fixed issues with startAnchor and endAnchor


PatientLevelPrediction 3.0.13
======================
- Deprecating addExposureDaysToStart and addExposureDaysToEnd arguments in createStudyPopulation, adding new arguments called startAnchor and endAnchor. The hope is this is less confusing.
- fixed transfer learning code (can now transfer or fine-tune model)
- made view plp shiny apps work when some results are missing

PatientLevelPrediction 3.0.12
======================
- set up testing 
- fixed build warnings

PatientLevelPrediction 3.0.11
======================
- added tests to get >70% coverage (keras tests too slow for travis)
- Fixed minor bugs
- Fixed deep learning code and removed pythonInR dependancy
- combined shiny into one file with one interface

PatientLevelPrediction 3.0.10
======================
- added recalibration using 25% sample in existing models
- added option to provide score to probabilities for existing models
- fixed warnings with some plots


PatientLevelPrediction 3.0.9
======================
Small bug fixes:
- added analysisId into model saving/loading
- made external validation saving recursive 
- added removal of patients with negative TAR when creating population 
- added option to apply model without preprocessing settings (make them NULL)
- updated create study population to remove patients with negative time-at-risk

PatientLevelPrediction 3.0.8
======================
Changes:
- merged in bug fix from Martijn - fixed AUC bug causing crash with big data
- update SQL code to be compatible with v6.0 OMOP CDM
- added save option to external validate PLP


PatientLevelPrediction 3.0.7
======================
Changes:
- Updated splitting functions to include a splitby subject and renamed personSplitter to randomSplitter
- Cast indices to integer in python functions to fix bug with non integer sparse matrix indices

PatientLevelPrediction 3.0.5
======================

Changes:
- Added GLM status to log (will now inform about any fitting issue in log)
- Added GBM survival model (still under development)
- Added RF quantile regression (still under development)
- Updated viewMultiplePlp() to match PLP skeleton package app
- Updated single plp vignette with additional example 
- Merge in deep learning updates from Chan

PatientLevelPrediction 3.0.4
======================

Changes:
- Updated website

PatientLevelPrediction 3.0.3
======================

Changes:
- Added more tests
- test files now match R files

PatientLevelPrediction 3.0.2
======================

Changes:
- Fixed ensemble stacker 

PatientLevelPrediction 3.0.1
======================

Changes:
- Using reticulate for python interface 
- Speed improvements
- Bug fixes
