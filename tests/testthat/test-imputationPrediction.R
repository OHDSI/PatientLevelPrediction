test_that("predictPlp imputes the requested population, including patients outside labels", {
  settings <- createSimpleImputer(method = "mean", missingThreshold = 0.5)
  attr(settings, "missingInfo") <- data.frame(covariateId = 10, missing = 1 / 3)
  attr(settings, "imputer") <- data.frame(covariateId = 10, imputedValues = 30)
  featureEngineering <- list(
    list(
      funct = "simpleImpute",
      settings = list(featureEngineeringSettings = settings, done = TRUE)
    )
  )

  model <- createGlmModel(
    coefficients = data.frame(covariateId = 10, coefficient = 1),
    intercept = 0,
    mapping = "linear",
    featureEngineering = featureEngineering
  )
  test <- makeImputationFixture(
    rowIds = 102,
    covariates = rbind(
      data.frame(rowId = 101, covariateId = 10, covariateValue = 5),
      data.frame(rowId = c(101, 102, 103), covariateId = 20, covariateValue = 1)
    ),
    numericIds = 10,
    binaryIds = 20
  )
  withr::defer(Andromeda::close(test$covariateData))
  population <- data.frame(rowId = c(101, 102, 103), outcomeCount = 0)

  prediction <- predictPlp(model, test, population)
  prediction <- prediction[order(prediction$rowId), ]

  expect_equal(prediction$rowId, c(101, 102, 103))
  expect_equal(prediction$value, c(5, 30, 30))
})

test_that("imputers apply to prediction data with more than labels and covariateData", {
  skip_on_cran()
  makePlainTestData <- function() {
    data <- makeImputationFixture(
      rowIds = 1:4,
      covariates = rbind(
        data.frame(rowId = c(1, 3), covariateId = 100, covariateValue = c(10, 30)),
        data.frame(rowId = 1:4, covariateId = 200, covariateValue = c(1, 0, 1, 0))
      ),
      numericIds = 100,
      binaryIds = 200,
      analysisIds = c(10, 20),
      folds = FALSE
    )
    data$cohorts <- data.frame(rowId = data$labels$rowId)
    data$outcomes <- data.frame(rowId = integer(0))
    data$metaData <- list()
    data
  }
  checkSavedStep <- function(funct, settings) {
    test <- makePlainTestData()
    withr::defer(Andromeda::close(test$covariateData))
    applied <- applyFeatureEngineering(
      test,
      list(list(
        funct = funct,
        settings = list(featureEngineeringSettings = settings, done = TRUE)
      ))
    )
    withr::defer(Andromeda::close(applied$covariateData))

    expect_equal(nrow(covariateRowsOf(applied, 100)), 4)
    expect_s3_class(applied, "plpData")
    expect_equal(colnames(applied$cohorts), "rowId")
    # the caller's data is left as it was
    expect_equal(nrow(covariateRowsOf(test, 100)), 2)
  }

  simpleSettings <- createSimpleImputer(method = "mean", missingThreshold = 0.8)
  attr(simpleSettings, "missingInfo") <- data.frame(covariateId = 100, missing = 0.5)
  attr(simpleSettings, "imputer") <- data.frame(covariateId = 100, imputedValues = 20)
  checkSavedStep("simpleImpute", simpleSettings)

  skip_if_not_installed("glmnet")
  checkSavedStep("iterativeImpute", makeSavedPmmSettings())
})

test_that("fitted simpleImpute and iterativeImpute steps replay via applyFeatureEngineering", {
  skip_on_cran()
  # Fit simpleImpute end-to-end and replay recorded step via applyFeatureEngineering
  trainSimple <- makeToyMissingImputationData(n = 20, missingness = 0.25, seed = 21)
  withr::defer(Andromeda::close(trainSimple$covariateData))
  fittedSimple <- simpleImpute(
    trainSimple,
    createSimpleImputer(method = "mean", missingThreshold = 0.5),
    done = FALSE
  )
  testSimple <- makeToyMissingImputationData(n = 12, missingness = 0.5, seed = 22, test = TRUE)
  withr::defer(Andromeda::close(testSimple$covariateData))
  appliedSimple <- applyFeatureEngineering(
    testSimple,
    attr(fittedSimple$covariateData, "metaData")$featureEngineering
  )
  withr::defer(Andromeda::close(appliedSimple$covariateData))
  expect_equal(nrow(covariateRowsOf(appliedSimple, 666)), 12)
  expect_equal(nrow(covariateRowsOf(testSimple, 666)), 6)

  # Fit iterativeImpute end-to-end and replay recorded step via applyFeatureEngineering
  skip_if_not_installed("glmnet")
  trainIter <- makeToyMissingImputationData(n = 30, missingness = 0.2, seed = 23)
  withr::defer(Andromeda::close(trainIter$covariateData))
  fittedIter <- iterativeImpute(
    trainIter,
    createIterativeImputer(
      missingThreshold = 0.5,
      methodSettings = list(pmm = list(k = 3, iterations = 1, seed = 9))
    ),
    done = FALSE
  )
  testIter <- makeToyMissingImputationData(n = 12, missingness = 0.5, seed = 24, test = TRUE)
  withr::defer(Andromeda::close(testIter$covariateData))
  appliedIter <- applyFeatureEngineering(
    testIter,
    attr(fittedIter$covariateData, "metaData")$featureEngineering
  )
  withr::defer(Andromeda::close(appliedIter$covariateData))
  expect_equal(nrow(covariateRowsOf(appliedIter, 666)), 12)
  expect_equal(nrow(covariateRowsOf(testIter, 666)), 6)
})
