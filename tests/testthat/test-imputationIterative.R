test_that("createIterativeImputer works", {
  skip_if_not_installed("glmnet")
  imputer <- createIterativeImputer()

  expect_equal(imputer$method, "pmm")
  expect_false(imputer$addMissingIndicator)
  expect_error(createIterativeImputer(method = "notPmm"), "method has incorrect value")
  expect_equal(attr(imputer, "fun"), "iterativeImpute")
  expect_s3_class(imputer, "featureEngineeringSettings")
  expect_error(createIterativeImputer(method = "pmm", missingThreshold = -1), "missingThreshold needs to be > 0")
  expect_error(createIterativeImputer(method = "pmm", missingThreshold = "0.5"), "missingThreshold is wrong class")
  expect_error(createIterativeImputer(method = "pmm", missingThreshold = 1), "missingThreshold needs to be < 1")

  imputer <- createIterativeImputer(
    method = "pmm",
    missingThreshold = 0.5,
    addMissingIndicator = TRUE
  )
  expect_equal(imputer$missingThreshold, 0.5)
  expect_true(imputer$addMissingIndicator)
  expect_s3_class(imputer, "featureEngineeringSettings")
  expect_error(createIterativeImputer(addMissingIndicator = "true"), "addMissingIndicator is wrong class")
})

test_that("IterativeImputer works", {
  skip_if_not_installed("glmnet")
  missingData <- makeToyMissingImputationData(n = 20, missingness = 0.2, seed = 7)
  withr::defer(Andromeda::close(missingData$covariateData))
  imputer <- createIterativeImputer(
    method = "pmm", missingThreshold = 0.3,
    methodSettings = list(
      pmm = list(
      k = 1,
      iterations = 1
    )),
    addMissingIndicator = TRUE
  )

  testthat::local_mocked_bindings(
    pmmFit = function(data, k = 5, alpha = 1, seed = NULL) {
      rows <- data$xMiss %>%
        dplyr::pull(.data$rowId) %>%
        unique()
      yObs <- data$yObs %>%
        dplyr::collect()
      donorValues <- yObs$y
      intercept <- mean(donorValues, na.rm = TRUE)
      list(
        imputedValues = data.frame(
          rowId = rows,
          imputedValue = rep(intercept, length(rows))
        ),
        model = list(
          intercept = intercept,
          coefficients = data.frame(covariateId = integer(0), values = numeric(0)),
          predictions = data.frame(
            rowId = yObs$rowId,
            prediction = yObs$y,
            observedValue = yObs$y
          )
        )
      )
    },
    .package = "PatientLevelPrediction"
  )

  # the imputer changes its input, so take the snapshot first
  missingCovariates <- missingData$covariateData$covariates %>%
    dplyr::collect()
  imputedData <- iterativeImpute(missingData, imputer, done = FALSE)

  imputedCovariates <- imputedData$covariateData$covariates %>%
    dplyr::collect()

  newFeature <- imputedCovariates %>%
    dplyr::filter(.data$covariateId == 666) %>%
    dplyr::pull(.data$covariateValue)

  originalFeature <- missingCovariates %>%
    dplyr::filter(.data$covariateId == 666)

  imputedFeature <- imputedCovariates %>%
    dplyr::filter(
      .data$covariateId == 666,
      !.data$rowId %in% !!(originalFeature %>%
        dplyr::pull(.data$rowId))
    ) %>%
    dplyr::pull(.data$covariateValue)
  originalFeature <- originalFeature %>%
    dplyr::pull(.data$covariateValue)

  expect_true(length(newFeature) > length(originalFeature))
  expect_equal(length(newFeature), nrow(imputedData$labels))

  testSettings <- fittedFeatureEngineeringSettings(imputedData, "iterativeImpute")
  indicatorInfo <- attr(testSettings, "missingIndicatorInfo")
  expect_true(!is.null(indicatorInfo))
  expect_true(!is.null(indicatorInfo$map))
  expect_true(nrow(indicatorInfo$map) > 0)
  fakeVariableMap <- indicatorInfo$map %>%
    dplyr::filter(.data$sourceCovariateId == 666)
  expect_equal(nrow(fakeVariableMap), 1)

  missingTestData <- makeToyMissingImputationData(n = 20, missingness = 0.4, seed = 8, test = TRUE)
  withr::defer(Andromeda::close(missingTestData$covariateData))
  # the imputer changes its input, so take the snapshot first
  missingTestCovariates <- missingTestData$covariateData$covariates %>%
    dplyr::collect()
  imputedTestData <- iterativeImpute(missingTestData, testSettings, done = TRUE)

  imputedTestCovariates <- imputedTestData$covariateData$covariates %>%
    dplyr::collect()
  newFeatureTest <- imputedTestCovariates %>%
    dplyr::filter(.data$covariateId == 666) %>%
    dplyr::pull(.data$covariateValue)
  originalFeatureTest <- missingTestCovariates %>%
    dplyr::filter(.data$covariateId == 666)
  imputedFeatureTest <- imputedTestCovariates %>%
    dplyr::filter(
      .data$covariateId == 666,
      !.data$rowId %in% !!(originalFeatureTest %>%
        dplyr::pull(.data$rowId))
    ) %>%
    dplyr::pull(.data$covariateValue)
  originalFeatureTest <- originalFeatureTest %>%
    dplyr::pull(.data$covariateValue)

  expect_true(length(newFeatureTest) > length(originalFeatureTest))
  expect_equal(length(newFeatureTest), nrow(imputedTestData$labels))
})

makePmmData <- function(nObs = 6, nMiss = 3, asAndromeda = FALSE) {
  stopifnot(nObs >= 3)
  covariateId <- 101
  xObs <- data.frame(
    rowId = rep(seq_len(nObs), each = 2),
    covariateId = rep(c(covariateId, covariateId + 1), times = nObs),
    covariateValue = as.vector(rbind(
      seq_len(nObs),
      seq(from = 10, by = 2, length.out = nObs)
    ))
  )
  xMiss <- if (nMiss == 0L) {
    data.frame(
      rowId = numeric(0),
      covariateId = numeric(0),
      covariateValue = numeric(0)
    )
  } else {
    data.frame(
      rowId = nObs + seq_len(nMiss),
      covariateId = covariateId,
      covariateValue = seq(from = 2, by = 1, length.out = nMiss)
    )
  }
  yObs <- data.frame(
    rowId = seq_len(nObs),
    y = seq(from = 0.1, by = 0.2, length.out = nObs)
  )
  if (asAndromeda) {
    return(Andromeda::andromeda(xObs = xObs, xMiss = xMiss, yObs = yObs))
  }
  list(xObs = xObs, xMiss = xMiss, yObs = yObs)
}

makeApplyImputeDataForKTest <- function() {
  covariates <- data.frame(
    rowId = c(1, 3, 1, 2, 3, 4),
    covariateId = c(100, 100, 200, 200, 200, 200),
    covariateValue = c(10, 30, 1, 0, 1, 0)
  )
  covariateRef <- data.frame(
    covariateId = c(100, 200),
    covariateName = c("bmi", "binary feature"),
    analysisId = c(10, 20),
    conceptId = c(1, 2)
  )
  analysisRef <- data.frame(
    analysisId = c(10, 20),
    analysisName = c("continuous", "binary"),
    domainId = c("measurement", "feature engineering"),
    startDay = c(NA_real_, NA_real_),
    endDay = c(NA_real_, NA_real_),
    isBinary = c("N", "Y"),
    missingMeansZero = c("N", "Y")
  )
  makePlpData(
    labels = data.frame(rowId = 1:4),
    covariateData = makeCovariateData(covariates, covariateRef, analysisRef),
    metaData = list()
  )
}

makeApplyImputeDataForParityTest <- function() {
  covariates <- data.frame(
    rowId = c(1, 2, 3, 4, 1, 2, 3, 4),
    covariateId = c(300, 300, 300, 300, 200, 200, 200, 200),
    covariateValue = c(10, 20, 30, 40, 1, 0, 1, 0)
  )
  covariateRef <- data.frame(
    covariateId = c(300, 200),
    covariateName = c("continuous missingMeansZero", "binary feature"),
    analysisId = c(30, 20),
    conceptId = c(3, 2)
  )
  analysisRef <- data.frame(
    analysisId = c(30, 20),
    analysisName = c("continuous", "binary"),
    domainId = c("measurement", "feature engineering"),
    startDay = c(NA_real_, NA_real_),
    endDay = c(NA_real_, NA_real_),
    isBinary = c("N", "Y"),
    missingMeansZero = c("Y", "Y")
  )
  makePlpData(
    labels = data.frame(rowId = 1:4),
    covariateData = makeCovariateData(covariates, covariateRef, analysisRef),
    metaData = list()
  )
}

makeApplyImputerSettingsForKTest <- function(k = 3) {
  settings <- createIterativeImputer(
    missingThreshold = 0.8,
    method = "pmm",
    methodSettings = list(
      pmm = list(
        k = k,
        iterations = 1
      )
    )
  )
  attr(settings, "missingInfo") <- data.frame(covariateId = 100, missing = 0.5)
  attr(settings, "imputer") <- list(
    "100" = list(
      intercept = 0,
      coefficients = data.frame(covariateId = 200, values = 1),
      predictions = data.frame(rowId = c(1, 3), prediction = c(0.2, 0.4))
    )
  )
  settings
}

test_that("iterativeImpute apply path preserves non-imputed continuous covariates", {
  skip_if_not_installed("glmnet")
  trainData <- makeApplyImputeDataForParityTest()
  withr::defer(Andromeda::close(trainData$covariateData))
  settings <- createIterativeImputer(
    missingThreshold = 0.3,
    method = "pmm",
    methodSettings = list(
      pmm = list(
        k = 1,
        iterations = 1
      )
    )
  )
  attr(settings, "missingInfo") <- data.frame(
    covariateId = integer(0),
    missing = numeric(0)
  )

  testthat::local_mocked_bindings(
    copyAndromeda = function(x) x,
    .package = "Andromeda"
  )

  out <- PatientLevelPrediction:::iterativeImpute(
    trainData = trainData,
    featureEngineeringSettings = settings,
    done = TRUE
  )
  withr::defer(if (!identical(out$covariateData, trainData$covariateData)) Andromeda::close(out$covariateData))

  preservedRows <- out$covariateData$covariates %>%
    dplyr::filter(.data$covariateId == 300) %>%
    dplyr::select("rowId") %>%
    dplyr::distinct() %>%
    dplyr::collect()
  expect_equal(nrow(preservedRows), nrow(trainData$labels))
})

test_that("iterativeImpute apply path uses configured PMM k and keeps covariateData copyable", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  trainData <- makeApplyImputeDataForKTest()
  withr::defer(Andromeda::close(trainData$covariateData))
  settings <- makeApplyImputerSettingsForKTest(k = 3)

  observed <- new.env(parent = emptyenv())
  observed$k <- NULL
  originalPmmPredict <- PatientLevelPrediction:::pmmPredict

  testthat::local_mocked_bindings(
    pmmPredict = function(data, k = 5, imputer, seed = NULL) {
      observed$k <- k
      originalPmmPredict(data = data, k = k, imputer = imputer)
    },
    .package = "PatientLevelPrediction"
  )

  out <- PatientLevelPrediction:::iterativeImpute(
    trainData = trainData,
    featureEngineeringSettings = settings,
    done = TRUE
  )
  withr::defer(Andromeda::close(out$covariateData))

  expect_equal(observed$k, 3)
  expect_false(any(grepl("^dbplyr_", names(out$covariateData))))
  copied <- expect_no_error(Andromeda::copyAndromeda(out$covariateData))
  withr::defer(Andromeda::close(copied))
})

test_that("findNearestSortedIndices matches full-distance ranking", {
  predsObs <- c(-3.2, -0.6, 0.4, 2.3, 5.9, 8.1)
  targets <- c(-1.7, 0.9, 4.8)
  sortedOrder <- order(predsObs)
  sortedPreds <- predsObs[sortedOrder]

  for (target in targets) {
    for (k in c(1, 2, 3, 4)) {
      nearestSorted <- PatientLevelPrediction:::findNearestSortedIndices(
        sortedPredictions = sortedPreds,
        prediction = target,
        k = k
      )
      nearest <- sortedOrder[nearestSorted]
      baseline <- order(abs(predsObs - target))[seq_len(k)]
      expect_setequal(nearest, baseline)
    }
  }
})

test_that("samplePmmDonors with k=1 matches nearest donor deterministically", {
  predsObs <- c(0.1, 1.4, 2.2, 4.9)
  donorMapping <- c(10, 20, 30, 40)
  predsTarget <- c(0.2, 2.6, 4.2)

  expected <- vapply(predsTarget, function(target) {
    donorMapping[order(abs(predsObs - target))[1]]
  }, numeric(1))

  actual <- PatientLevelPrediction:::samplePmmDonors(
    predsObs = predsObs,
    donorMapping = donorMapping,
    predsTarget = predsTarget,
    k = 1
  )

  expect_equal(actual, expected)
})

test_that("scalePmmCovariates normalizes continuous values", {
  xMiss <- dplyr::tibble(
    rowId = c(1, 2, 3, 4, 5, 6),
    covariateId = c(11, 11, 11, 22, 22, 22),
    covariateValue = c(2, 4, 6, 0, 1, 0)
  )

  scaled <- PatientLevelPrediction:::scalePmmCovariates(xMiss) %>%
    dplyr::collect()

  continuous <- scaled %>%
    dplyr::filter(.data$covariateId == 11) %>%
    dplyr::pull(.data$covariateValue)
  binary <- scaled %>%
    dplyr::filter(.data$covariateId == 22) %>%
    dplyr::pull(.data$covariateValue)

  expect_equal(min(continuous), 0)
  expect_equal(max(continuous), 1)
  expect_equal(binary, c(0, 1, 0))
})

test_that("pmmFit clamps k to available donors", {
  skip_if_not_installed("glmnet")
  pmmData <- makePmmData(nObs = 12, nMiss = 6)

  withr::with_seed(
    42,
    results <- PatientLevelPrediction:::pmmFit(pmmData, k = 50)
  )

  expect_equal(nrow(results$imputedValues), 6)
  expect_false(anyNA(results$imputedValues$imputedValue))
})

test_that("pmmFit handles empty xMiss without failing", {
  skip_if_not_installed("glmnet")
  pmmData <- makePmmData(nObs = 12, nMiss = 0)

  results <- PatientLevelPrediction:::pmmFit(pmmData, k = 1)

  expect_equal(nrow(results$imputedValues), 0)
  expect_true(all(c("intercept", "coefficients", "predictions") %in% names(results$model)))
})

test_that("PMM train/test imputations stay in observed range and preserve variance", {
  skip_if_not_installed("glmnet")
  pmmData <- withr::with_seed(1, {
    nObs <- 120
    nMissTrain <- 50

    x1 <- runif(nObs, min = -2, max = 2)
    x2 <- rnorm(nObs)
    y <- 1 + 2 * x1 - 1.5 * x2 + rnorm(nObs, sd = 0.5)

    xObs <- data.frame(
      rowId = rep(seq_len(nObs), each = 2),
      covariateId = rep(c(101, 102), times = nObs),
      covariateValue = c(x1, x2)
    )
    yObs <- data.frame(rowId = seq_len(nObs), y = y)

    xMissTrain <- data.frame(
      rowId = rep(1000 + seq_len(nMissTrain), each = 2),
      covariateId = rep(c(101, 102), times = nMissTrain),
      covariateValue = c(
        runif(nMissTrain, min = -2, max = 2),
        rnorm(nMissTrain)
      )
    )
    Andromeda::andromeda(xObs = xObs, xMiss = xMissTrain, yObs = yObs)
  })
  withr::defer(Andromeda::close(pmmData))

  fitResults <- withr::with_seed(111, PatientLevelPrediction:::pmmFit(pmmData, k = 5))

  nMissTest <- 60
  testXMiss <- withr::with_seed(222, data.frame(
    rowId = rep(2000 + seq_len(nMissTest), each = 2),
    covariateId = rep(c(101, 102), times = nMissTest),
    covariateValue = c(
      runif(nMissTest, min = -2, max = 2),
      rnorm(nMissTest)
    )
  ))

  testResults <- withr::with_seed(333, {
    PatientLevelPrediction:::pmmPredict(
      data = list(xMiss = testXMiss),
      k = 5,
      imputer = fitResults$model
    )
  })

  observedY <- pmmData$yObs %>% dplyr::pull(.data$y)
  observedRange <- range(observedY)
  trainImputed <- fitResults$imputedValues$imputedValue
  testImputed <- testResults$imputedValues$imputedValue

  # PMM draws donor values from observed y-values.
  expect_true(all(trainImputed %in% observedY))
  expect_true(all(testImputed %in% observedY))

  # Imputed values should remain within plausible observed range.
  expect_gte(min(testImputed), observedRange[1])
  expect_lte(max(testImputed), observedRange[2])

  # Train vs test imputed distributions should both retain non-trivial variance.
  trainVar <- stats::var(trainImputed)
  testVar <- stats::var(testImputed)
  expect_gt(trainVar, 0)
  expect_gt(testVar, 0)

  # Keep a loose variance-ratio bound to catch severe shrinkage/explosion.
  varRatio <- testVar / trainVar
  expect_gt(varRatio, 0.5)
  expect_lt(varRatio, 2)
})

test_that("pmmFit and pmmPredict validate k", {
  skip_if_not_installed("glmnet")

  invalidK <- list(0, -1, 2.5, NA_real_, c(1, 2))
  for (k in invalidK) {
    expect_error(
      PatientLevelPrediction:::pmmFit(list(), k = k),
      "k must be a single positive integer"
    )
  }

  predictData <- list(
    xMiss = dplyr::tibble(
      rowId = c(1001, 1002),
      covariateId = c(11, 11),
      covariateValue = c(0.1, 0.2)
    )
  )
  imputer <- list(
    intercept = 0,
    coefficients = data.frame(covariateId = 11, values = 1),
    predictions = data.frame(rowId = 1:3, prediction = c(0.2, 0.5, 0.8))
  )
  for (k in invalidK) {
    expect_error(
      PatientLevelPrediction:::pmmPredict(predictData, k = k, imputer = imputer),
      "k must be a single positive integer"
    )
  }
})

test_that("iterativeImpute apply path imputes absent PMM features and keeps training mean without a PMM model", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  settings <- makeSavedPmmSettings()
  attr(settings, "missingInfo") <- data.frame(
    covariateId = c(100, 200, 201, 202),
    missing = c(0.25, 0, 0, 0)
  )
  attr(settings, "initialValues") <- data.frame(
    covariateId = c(100, 200, 201, 202),
    initialValue = c(20, 20, 20, 25)
  )
  settings$addMissingIndicator <- TRUE
  attr(settings, "missingIndicatorInfo") <- list(
    map = data.frame(sourceCovariateId = 100, indicatorCovariateId = 1100),
    covariateRef = data.frame(
      covariateId = 1100,
      covariateName = "feature100 missing indicator",
      analysisId = 1100,
      conceptId = 100
    ),
    analysisRef = data.frame(
      analysisId = 1100,
      analysisName = "indicator",
      domainId = "feature engineering",
      startDay = NA_real_,
      endDay = NA_real_,
      isBinary = "Y",
      missingMeansZero = "Y"
    )
  )
  # 100: PMM feature absent from whole batch; 200: fully observed predictor;
  # 201: non-PMM feature partially absent; 202: non-PMM feature completely absent.
  test <- makeImputationFixture(
    rowIds = 1:3,
    covariates = rbind(
      data.frame(rowId = 1:3, covariateId = 200, covariateValue = c(10, 30, 30)),
      data.frame(rowId = 1:2, covariateId = 201, covariateValue = c(10, 30))
    ),
    numericIds = c(100, 200, 201, 202)
  )
  withr::defer(Andromeda::close(test$covariateData))

  applied <- withr::with_seed(42, {
    PatientLevelPrediction:::iterativeImpute(test, settings, done = TRUE)
  })
  withr::defer(Andromeda::close(applied$covariateData))

  imputed <- covariateRowsOf(applied, 100)
  expect_equal(imputed$rowId, 1:3)
  expect_equal(imputed$covariateValue, c(10, 30, 30))
  expect_equal(covariateRowsOf(applied, 1100)$rowId, 1:3)
  expect_equal(covariateRowsOf(applied, 200)$covariateValue, c(10, 30, 30))
  expect_equal(covariateRowsOf(applied, 201)$covariateValue, c(10, 30, 20))
  expect_equal(covariateRowsOf(applied, 202)$covariateValue, c(25, 25, 25))
})

test_that("iterativeImpute apply path leaves untrained sparse numeric covariates alone", {
  skip_if_not_installed("glmnet")
  settings <- makeSavedPmmSettings()
  attr(settings, "imputer")[["100"]]$coefficients <- data.frame(covariateId = 300, values = 1)
  test <- makeImputationFixture(
    rowIds = 1:3,
    covariates = rbind(
      data.frame(rowId = c(1, 3), covariateId = 100, covariateValue = c(10, 30)),
      data.frame(rowId = 1:3, covariateId = 200, covariateValue = 1),
      data.frame(rowId = 2, covariateId = 300, covariateValue = 30)
    ),
    numericIds = c(100, 200, 300),
    zeroMeansMissingIds = 300
  )
  withr::defer(Andromeda::close(test$covariateData))

  applied <- withr::with_seed(42, {
    PatientLevelPrediction:::iterativeImpute(test, settings, done = TRUE)
  })
  withr::defer(Andromeda::close(applied$covariateData))

  expect_equal(covariateRowsOf(applied, 300)$rowId, 2)
  # the sparse covariate still informs the PMM prediction for row 2
  expect_equal(covariateRowsOf(applied, 100)$covariateValue, c(10, 30, 30))
  allValues <- applied$covariateData$covariates %>% dplyr::collect()
  expect_false(anyNA(allValues$covariateValue))
})

test_that("iterativeImpute apply path selects missing rows by rowId, not label order", {
  skip_if_not_installed("glmnet")
  settings <- makeSavedPmmSettings()
  test <- makeImputationFixture(
    rowIds = c(3, 1, 2),
    covariates = data.frame(
      rowId = c(1, 3, 1, 2, 3),
      covariateId = c(100, 100, 200, 200, 200),
      covariateValue = c(10, 30, 10, 30, 30)
    ),
    numericIds = c(100, 200)
  )
  withr::defer(Andromeda::close(test$covariateData))

  applied <- withr::with_seed(42, {
    PatientLevelPrediction:::iterativeImpute(test, settings, done = TRUE)
  })
  withr::defer(Andromeda::close(applied$covariateData))

  permutedRows <- covariateRowsOf(applied, 100)
  expect_equal(permutedRows$rowId, c(1, 2, 3))
  expect_equal(permutedRows$covariateValue, c(10, 30, 30))
})

test_that("iterativeImpute leaves sparse missing-means-zero covariates alone at prediction", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  addSparseCount <- function(data, rowIds) {
    Andromeda::appendToTable(
      data$covariateData$covariates,
      data.frame(rowId = rowIds, covariateId = 30, covariateValue = rep(c(1, 2, 3), length.out = length(rowIds)))
    )
    Andromeda::appendToTable(
      data$covariateData$covariateRef,
      data.frame(covariateId = 30, covariateName = "cohortCount", analysisId = 30, conceptId = -1)
    )
    Andromeda::appendToTable(
      data$covariateData$analysisRef,
      data.frame(
        analysisId = 30, analysisName = "cohort covariate", domainId = "cohort covariate",
        startDay = NA, endDay = NA, isBinary = "N", missingMeansZero = "Y"
      )
    )
    data
  }
  countRows <- function(data) {
    data$covariateData$covariates %>%
      dplyr::filter(.data$covariateId == 30) %>%
      dplyr::arrange(.data$rowId) %>%
      dplyr::collect() %>%
      as.data.frame()
  }

  trainData <- addSparseCount(
    makeToyMissingImputationData(n = 30, missingness = 0.2, seed = 1),
    rowIds = 1:8
  )
  withr::defer(Andromeda::close(trainData$covariateData))
  testData <- addSparseCount(
    makeToyMissingImputationData(n = 30, missingness = 0.2, seed = 2, test = TRUE),
    rowIds = 5:12
  )
  withr::defer(Andromeda::close(testData$covariateData))
  expectedTest <- countRows(testData)

  imputer <- createIterativeImputer(
    missingThreshold = 0.9,
    method = "pmm",
    methodSettings = list(pmm = list(k = 1, iterations = 1))
  )
  imputedTrain <- iterativeImpute(trainData, imputer, done = FALSE)
  expect_equal(nrow(countRows(imputedTrain)), 8)

  fitted <- fittedFeatureEngineeringSettings(imputedTrain, "iterativeImpute")
  imputedTest <- iterativeImpute(testData, fitted, done = TRUE)
  expect_equal(countRows(imputedTest)$rowId, expectedTest$rowId)
  expect_equal(countRows(imputedTest)$covariateValue, expectedTest$covariateValue)

  # Features fitted by the imputer are still imputed at prediction.
  imputedFake <- imputedTest$covariateData$covariates %>%
    dplyr::filter(.data$covariateId == 666) %>%
    dplyr::collect()
  expect_equal(nrow(imputedFake), nrow(testData$labels))
})

test_that("pmmPredict imputes from the intercept when a model has no predictors", {
  data <- list(
    xMiss = data.frame(rowId = c(1, 1, 2), covariateId = c(10, 20, 10), covariateValue = c(0.5, 1, 0.7))
  )
  predictions <- data.frame(rowId = 1:3, prediction = c(0.1, 0.4, 0.9), observedValue = c(10, 40, 90))
  # an empty table as fitted, and the empty list that the four-decimal format of
  # earlier versions loads back for it
  for (coefficients in list(data.frame(covariateId = numeric(0), values = numeric(0)), list())) {
    result <- suppressWarnings(pmmPredict(
      data,
      k = 1,
      imputer = list(intercept = 0.35, coefficients = coefficients, predictions = predictions)
    ))
    imputed <- result$imputedValues[order(result$imputedValues$rowId), ]
    # every prediction is the intercept, so k = 1 takes the donor predicted nearest to 0.35
    expect_equal(imputed$rowId, c(1, 2))
    expect_equal(imputed$imputedValue, c(40, 40))
  }
})

test_that("PMM imputations depend only on the imputer's seed, not on the random stream", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  settings <- createIterativeImputer(
    method = "pmm", missingThreshold = 0.5,
    methodSettings = list(pmm = list(k = 5, iterations = 2, seed = 123))
  )
  expect_equal(settings$methodSettings$seed, 123)
  impute <- function(streamSeed, extraDraws) {
    data <- makeToyMissingImputationData(n = 30, missingness = 0.2, seed = 7)
    withr::defer(Andromeda::close(data$covariateData))
    withr::local_seed(streamSeed)
    # other code using the random stream before and during the step, as
    # Andromeda does for its temporary table names
    stats::runif(extraDraws)
    fitted <- iterativeImpute(data, settings, done = FALSE)
    rows <- as.data.frame(fitted$covariateData$covariates)
    list(rows = rows[order(rows$rowId, rows$covariateId), ])
  }
  first <- impute(streamSeed = 1, extraDraws = 0)
  second <- impute(streamSeed = 2, extraDraws = 17)
  expect_equal(second$rows, first$rows, ignore_attr = TRUE)

  # without a seed in the settings one is drawn
  expect_true(is.numeric(createIterativeImputer()$methodSettings$seed))
})

test_that("pmmFit imputes a patient whose predictors were all unseen in the observed patients", {
  skip_if_not_installed("glmnet")
  data <- withr::with_seed(1, list(
    xObs = data.frame(
      rowId = rep(1:20, 2), covariateId = rep(c(2001, 2002), each = 20),
      covariateValue = c(rep(1, 20), stats::rbinom(20, 1, 0.5))
    ),
    # patient 21 only has covariate 2003, which no observed patient has
    xMiss = data.frame(rowId = c(21, 22), covariateId = c(2003, 2001), covariateValue = 1),
    yObs = data.frame(rowId = 1:20, y = stats::rnorm(20, 10))
  ))
  observed <- data$yObs$y

  results <- suppressWarnings(pmmFit(data, k = 1, seed = 42))

  imputed <- results$imputedValues[order(results$imputedValues$rowId), ]
  expect_equal(imputed$rowId, c(21, 22))
  expect_true(all(imputed$imputedValue %in% observed))
})

test_that("pmmFit handles constant and fold-constant non-zero sparse predictors", {
  skip_if_not_installed("glmnet")
  n <- 30L
  vals <- withr::with_seed(1, list(
    xVar = stats::rbinom(n, 1, 0.5),
    noise = stats::rnorm(n, 0, 0.1)
  ))
  # y depends strongly on xNearConst (mostly 7, a few 0s) and xVar
  xNearConst <- c(rep(7, n - 3L), 0, 0, 0)
  y <- 2 + 1.5 * xNearConst + 3 * vals$xVar + vals$noise

  data <- list(
    xObs = data.frame(
      rowId = rep(seq_len(n), 3),
      covariateId = rep(c(2001, 2002, 2003), each = n),
      covariateValue = c(rep(7, n), xNearConst, vals$xVar)
    ),
    xMiss = data.frame(
      rowId = c(n + 1L, n + 1L, n + 2L, n + 2L),
      covariateId = c(2001, 2002, 2001, 2003),
      covariateValue = c(7, 7, 7, 1)
    ),
    yObs = data.frame(rowId = seq_len(n), y = y)
  )

  fitRes <- suppressWarnings(pmmFit(data, k = 1, seed = 42))
  expect_equal(nrow(fitRes$imputedValues), 2)
  expect_true(all(fitRes$imputedValues$imputedValue %in% y))
  # Constant predictor 2001 must not enter the model
  expect_false(2001 %in% fitRes$model$coefficients$covariateId)
  # Predictions from pmmFit and pmmPredict must match after un-shifting the intercept
  predRes <- suppressWarnings(pmmPredict(data, k = 1, imputer = fitRes$model, seed = 42))
  expect_equal(
    predRes$imputedValues[order(predRes$imputedValues$rowId), ],
    fitRes$imputedValues[order(fitRes$imputedValues$rowId), ],
    ignore_attr = TRUE
  )
  # Fitted predictions on training rows match intercept + X %*% beta
  coefs <- stats::setNames(fitRes$model$coefficients$values, as.character(fitRes$model$coefficients$covariateId))
  expectedObs <- fitRes$model$intercept +
    (if ("2002" %in% names(coefs)) coefs[["2002"]] * xNearConst else 0) +
    (if ("2003" %in% names(coefs)) coefs[["2003"]] * vals$xVar else 0)
  expect_equal(fitRes$model$predictions$prediction, expectedObs, tolerance = 1e-8)
})

test_that("pmmFit falls back to an intercept-only model when all predictors are constant", {
  skip_if_not_installed("glmnet")
  y <- withr::with_seed(1, stats::rnorm(20, 10))
  data <- list(
    xObs = data.frame(
      rowId = rep(1:20, 2),
      covariateId = rep(c(2001, 2002), each = 20),
      covariateValue = c(rep(7, 20), rep(13, 20))
    ),
    xMiss = data.frame(rowId = c(21, 22), covariateId = c(2001, 2002), covariateValue = c(7, 13)),
    yObs = data.frame(rowId = 1:20, y = y)
  )

  results <- suppressWarnings(pmmFit(data, k = 1, seed = 42))
  expect_equal(nrow(results$model$coefficients), 0)
  expect_equal(results$model$intercept, mean(y))
  expect_equal(results$imputedValues$rowId, c(21, 22))
  expect_true(all(results$imputedValues$imputedValue %in% y))
})

test_that("iterativeImpute does not leak missingness indicators into PMM predictors", {
  skip_if_not_installed("glmnet")
  makeTwoMissingData <- function() {
    withr::with_seed(42, {
      n <- 40L
      xBin <- stats::rbinom(n, 1, 0.5)
      v1 <- 2 + 3 * xBin + stats::rnorm(n, 0, 0.2)
      v2 <- 1 + 2 * v1 + stats::rnorm(n, 0, 0.2)
      # Make v2 strongly correlated with v1's missingness pattern so a leak would be selected
      miss1 <- 1:8
      miss2 <- 9:16
      v2[miss1] <- v2[miss1] + 50
      covs <- rbind(
        data.frame(rowId = setdiff(seq_len(n), miss1), covariateId = 100, covariateValue = v1[-miss1]),
        data.frame(rowId = setdiff(seq_len(n), miss2), covariateId = 200, covariateValue = v2[-miss2]),
        data.frame(rowId = which(xBin == 1), covariateId = 300, covariateValue = 1)
      )
      makeImputationFixture(
        rowIds = seq_len(n),
        covariates = covs,
        numericIds = c(100, 200),
        binaryIds = 300,
        folds = TRUE
      )
    })
  }
  dWith <- makeTwoMissingData()
  withr::defer(Andromeda::close(dWith$covariateData))
  dWithout <- makeTwoMissingData()
  withr::defer(Andromeda::close(dWithout$covariateData))

  fitWith <- iterativeImpute(
    dWith,
    createIterativeImputer(
      missingThreshold = 0.5,
      methodSettings = list(pmm = list(k = 3, iterations = 2, seed = 77)),
      addMissingIndicator = TRUE
    ),
    done = FALSE
  )
  fitWithout <- iterativeImpute(
    dWithout,
    createIterativeImputer(
      missingThreshold = 0.5,
      methodSettings = list(pmm = list(k = 3, iterations = 2, seed = 77)),
      addMissingIndicator = FALSE
    ),
    done = FALSE
  )

  sWith <- fittedFeatureEngineeringSettings(fitWith, "iterativeImpute")
  sWithout <- fittedFeatureEngineeringSettings(fitWithout, "iterativeImpute")
  indIds <- attr(sWith, "missingIndicatorInfo")$map$indicatorCovariateId
  imputersWith <- attr(sWith, "imputer")
  imputersWithout <- attr(sWithout, "imputer")

  for (nm in names(imputersWith)) {
    expect_false(any(imputersWith[[nm]]$coefficients$covariateId %in% indIds))
    expect_equal(imputersWith[[nm]]$coefficients, imputersWithout[[nm]]$coefficients)
    expect_equal(imputersWith[[nm]]$intercept, imputersWithout[[nm]]$intercept)
  }
})

test_that("iterativeImpute imputes patients with zero stored predictor rows", {
  skip_on_cran()
  skip_if_not_installed("glmnet")
  train <- withr::with_seed(9, {
    n <- 30L
    # Row 27 (observed y) and rows 28:30 (missing y) have zero stored binary predictors
    xBin1 <- c(stats::rbinom(n - 4L, 1, 0.5), 0, 0, 0, 0)
    xBin2 <- c(stats::rbinom(n - 4L, 1, 0.5), 0, 0, 0, 0)
    y <- 5 + 4 * xBin1 - 2 * xBin2 + stats::rnorm(n, 0, 0.2)
    covs <- rbind(
      data.frame(rowId = seq_len(n - 3L), covariateId = 100, covariateValue = y[seq_len(n - 3L)]),
      data.frame(rowId = which(xBin1 == 1), covariateId = 200, covariateValue = 1),
      data.frame(rowId = which(xBin2 == 1), covariateId = 201, covariateValue = 1)
    )
    makeImputationFixture(
      rowIds = seq_len(n),
      covariates = covs,
      numericIds = 100,
      binaryIds = c(200, 201),
      folds = TRUE
    )
  })
  withr::defer(Andromeda::close(train$covariateData))

  fittedTrain <- iterativeImpute(
    train,
    createIterativeImputer(
      missingThreshold = 0.5,
      methodSettings = list(pmm = list(k = 3, iterations = 1, seed = 11))
    ),
    done = FALSE
  )
  trainRows <- covariateRowsOf(fittedTrain, 100)
  expect_equal(trainRows$rowId, 1:30)
  expect_false(anyNA(trainRows$covariateValue))

  # Test patient 2 has no stored predictor rows at all
  test <- makeImputationFixture(
    rowIds = c(1, 2),
    covariates = data.frame(rowId = c(1, 1), covariateId = c(200, 201), covariateValue = c(1, 1)),
    numericIds = 100,
    binaryIds = c(200, 201)
  )
  withr::defer(Andromeda::close(test$covariateData))
  saved <- fittedFeatureEngineeringSettings(fittedTrain, "iterativeImpute")
  fittedTest <- iterativeImpute(test, saved, done = TRUE)
  testRows <- covariateRowsOf(fittedTest, 100)
  expect_equal(testRows$rowId, c(1, 2))
  expect_false(anyNA(testRows$covariateValue))

  # Empty xMiss with zero missRowIds should not emit an intercept-only warning
  warns <- capturedWarnings(
    PatientLevelPrediction:::pmmPredict(
      list(
        xMiss = data.frame(rowId = numeric(0), covariateId = numeric(0), covariateValue = numeric(0)),
        missRowIds = numeric(0)
      ),
      k = 1,
      imputer = attr(saved, "imputer")[["100"]]
    )
  )
  expect_length(warns, 0L)
})
