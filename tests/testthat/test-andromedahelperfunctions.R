# Copyright 2025 Observational Health Data Sciences and Informatics
#
# This file is part of PatientLevelPrediction
#
# Licensed under the Apache License, Version 2.0 (the "License");
# you may not use this file except in compliance with the License.
# You may obtain a copy of the License at
#
#     http://www.apache.org/licenses/LICENSE-2.0
#
# Unless required by applicable law or agreed to in writing, software
# distributed under the License is distributed on an "AS IS" BASIS,
# WITHOUT WARRANTIES OR CONDITIONS OF ANY KIND, either express or implied.
# See the License for the specific language governing permissions and
# limitations under the License.

# add limitCovariatesToPopulation(covariateData, rowIds) test
test_that("limitCovariatesToPopulation preserves metadata", {
  skip_if_no_eunomia()
  metaData <- attr(plpData$covariateData, "metaData")
  covariateData <-
    PatientLevelPrediction:::limitCovariatesToPopulation(
      plpData$covariateData,
      population$rowId
    )
  expect_s4_class(covariateData, "CovariateData")

  expect_equal(
    names(metaData),
    names(attr(covariateData, "metaData"))
  )
})

test_that("asCovariateData gives an Andromeda FeatureExtraction's CovariateData class", {
  covariateData <- asCovariateData(Andromeda::andromeda(
    covariates = data.frame(rowId = 1, covariateId = 2, covariateValue = 3)
  ))
  withr::defer(Andromeda::close(covariateData))

  expect_s4_class(covariateData, "CovariateData")
  expect_true(methods::is(covariateData, "Andromeda"))
  expect_identical(attr(class(covariateData), "package"), "FeatureExtraction")
  expect_true("FeatureExtraction" %in% loadedNamespaces())
  expect_equal(dplyr::collect(covariateData$covariates)$covariateValue, 3)
})

test_that("limitPop with timeRef", {
  skip_on_cran()
  covs <- Andromeda::andromeda(
    covariates = data.frame(
      covariateId = c(1, 2, 1, 2, 2),
      rowId = c(1, 1, 2, 2, 2),
      value = c(1, 1, 1, 1, 1),
      timeId = c(1, 1, 1, 1, 2)
    ),
    covariateRef = data.frame(
      covariateId = c(1, 2),
      covariateName = c("cov1", "cov2"),
      analysisId = c(1, 2)
    ),
    analysisRef = data.frame(
      analysisId = c(1, 2),
      analysisName = c("analysis1", "analysis2")
    ),
    timeRef = data.frame(
      timePart = "day",
      timeInterval = 1,
      sequenceStartDay = 0,
      sequenceEndDay = 1
    )
  )
  covs <- asCovariateData(covs)
  withr::defer(Andromeda::close(covs))
  rowIds <- c(2)
  limitedCovs <- limitCovariatesToPopulation(covs, rowIds)
  withr::defer(Andromeda::close(limitedCovs))
  expect_equal(
    as.data.frame(limitedCovs$timeRef),
    as.data.frame(covs$timeRef)
  )
})

test_that("closeAndromedas closes each open Andromeda once and skips the rest", {
  first <- Andromeda::andromeda(x = data.frame(a = 1))
  second <- Andromeda::andromeda(x = data.frame(a = 2))
  closedBefore <- Andromeda::andromeda()
  Andromeda::close(closedBefore)

  # the same object twice, a closed one and something that is not an Andromeda
  closeAndromedas(list(first, first, second, closedBefore, data.frame(a = 1)))

  expect_false(Andromeda::isValidAndromeda(first))
  expect_false(Andromeda::isValidAndromeda(second))
  expect_silent(closeAndromedas(list(first)))
})

test_that("withTempAndromedaTable preserves caller tables on inline, fallback, and error paths", {
  sentinel <- data.frame(k = c(101, 202), v = c("keep", "me"))
  a <- Andromeda::andromeda(
    x = data.frame(id = 1:3, val = c(10, 20, 30)),
    pop = sentinel,
    labels = sentinel
  )
  withr::defer(Andromeda::close(a))

  # small inline path (zero temp tables written to a)
  resInline <- PatientLevelPrediction:::withTempAndromedaTable(
    a, "pop", data.frame(id = c(1, 3)),
    function(tbl) {
      expect_setequal(names(a), c("x", "pop", "labels"))
      a$x %>% dplyr::semi_join(tbl, by = "id") %>% dplyr::collect()
    },
    maxInlineRows = 10L
  )
  expect_setequal(resInline$id, c(1, 3))

  # materialized fallback path (unique temp name, dropped on exit, caller tables untouched)
  resFallback <- PatientLevelPrediction:::withTempAndromedaTable(
    a, "labels", data.frame(id = c(2, 3)),
    function(tbl) {
      a$x %>% dplyr::semi_join(tbl, by = "id") %>% dplyr::collect()
    },
    maxInlineRows = 1L
  )
  expect_setequal(resFallback$id, c(2, 3))
  expect_setequal(names(a), c("x", "pop", "labels"))
  expect_equal(as.data.frame(a$pop), sentinel)
  expect_equal(as.data.frame(a$labels), sentinel)

  # materialized fallback cleans up even on error
  expect_error(
    PatientLevelPrediction:::withTempAndromedaTable(
      a, "pop", data.frame(id = c(1, 2)),
      function(tbl) stop("boom"),
      maxInlineRows = 1L
    ),
    "boom"
  )
  expect_setequal(names(a), c("x", "pop", "labels"))
  expect_equal(as.data.frame(a$pop), sentinel)
})

test_that("limitCovariatesToPopulation handles NULL analysisRef and duplicate rowIds", {
  covs <- asCovariateData(Andromeda::andromeda(
    covariates = data.frame(rowId = c(1, 1, 2, 3), covariateId = c(10, 20, 10, 10), covariateValue = c(1, 2, 3, 4)),
    covariateRef = data.frame(covariateId = c(10, 20), covariateName = c("a", "b"), analysisId = c(1, 1)),
    pop = data.frame(sentinel = 999)
  ))
  withr::defer(Andromeda::close(covs))

  limited <- PatientLevelPrediction:::limitCovariatesToPopulation(covs, c(1, 1, 2))
  withr::defer(Andromeda::close(limited))

  out <- dplyr::collect(limited$covariates)
  expect_equal(nrow(out), 3L)
  expect_equal(attr(limited, "metaData")$populationSize, 2L)
  expect_null(limited$analysisRef)
  # caller's pre-existing `pop` table is untouched
  expect_equal(as.data.frame(covs$pop)$sentinel, 999)
})
