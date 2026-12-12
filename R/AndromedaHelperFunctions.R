# @file AndromedaHelperFunctions.R
#
# Copyright 2025 Observational Health Data Sciences and Informatics
#
# This file is part of PatientLevelPrediction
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

# Gives an Andromeda object the CovariateData class of FeatureExtraction, as
# FeatureExtraction's own objects have it: with the package the class is defined
# in. Loading PatientLevelPrediction does not load FeatureExtraction, and until it
# is loaded R does not know the class, so Andromeda's methods ($, close()) do not
# apply to an object that has the class name only.
asCovariateData <- function(covariateData) {
  loadNamespace("FeatureExtraction")
  class(covariateData) <- "CovariateData"
  attr(class(covariateData), "package") <- "FeatureExtraction"
  covariateData
}

.plpTempTableState <- new.env(parent = emptyenv())
.plpTempTableState$counter <- 0

allocateTempAndromedaName <- function(andromeda, prefix = "tmp") {
  existing <- tolower(names(andromeda))
  repeat {
    .plpTempTableState$counter <- .plpTempTableState$counter + 1
    candidate <- sprintf("plp_tmp_%s_%.0f", prefix, .plpTempTableState$counter)
    if (!(tolower(candidate) %in% existing)) {
      return(candidate)
    }
  }
}

canInlineAndromedaTable <- function(value, maxInlineRows = 1000L) {
  if (!is.data.frame(value) || nrow(value) > maxInlineRows || ncol(value) == 0L) {
    return(FALSE)
  }
  all(vapply(value, function(col) {
    if (inherits(col, "integer64")) {
      return(!anyNA(col))
    }
    if (is.object(col)) {
      return(FALSE)
    }
    if (is.double(col)) {
      return(all((is.na(col) & !is.nan(col)) | is.finite(col)))
    }
    is.integer(col) || is.character(col) || is.logical(col)
  }, logical(1)))
}

# Exposes a small lookup data.frame to queries on `andromeda` without mutating
# caller tables: uses dbplyr::copy_inline() for small atomic data.frames and
# falls back to a uniquely named temporary table dropped via on.exit() for
# larger or non-inlineable inputs.
withTempAndromedaTable <- function(andromeda, prefix, value, fun, maxInlineRows = 1000L) {
  if (!Andromeda::isAndromeda(andromeda)) {
    return(fun(as.data.frame(value)))
  }
  if (canInlineAndromedaTable(value, maxInlineRows = maxInlineRows)) {
    return(fun(dbplyr::copy_inline(andromeda, as.data.frame(value))))
  }
  tmpName <- allocateTempAndromedaName(andromeda, prefix)
  andromeda[[tmpName]] <- value
  on.exit(
    if (Andromeda::isValidAndromeda(andromeda)) {
      andromeda[[tmpName]] <- NULL
    },
    add = TRUE
  )
  fun(andromeda[[tmpName]])
}

withTempAndromedaTables <- function(andromeda, tables, fun, maxInlineRows = 1000L) {
  if (!Andromeda::isAndromeda(andromeda)) {
    dfTbls <- lapply(tables, function(val) if (is.null(val)) NULL else as.data.frame(val))
    return(fun(dfTbls))
  }
  tbls <- vector("list", length(tables))
  names(tbls) <- names(tables)
  materialized <- character(0)
  on.exit(
    if (length(materialized) > 0L && Andromeda::isValidAndromeda(andromeda)) {
      for (tmpName in rev(materialized)) {
        andromeda[[tmpName]] <- NULL
      }
    },
    add = TRUE
  )
  for (nm in names(tables)) {
    val <- tables[[nm]]
    if (is.null(val)) {
      next
    }
    if (canInlineAndromedaTable(val, maxInlineRows = maxInlineRows)) {
      tbls[[nm]] <- dbplyr::copy_inline(andromeda, as.data.frame(val))
    } else {
      tmpName <- allocateTempAndromedaName(andromeda, nm)
      andromeda[[tmpName]] <- val
      materialized <- c(materialized, tmpName)
      tbls[[nm]] <- andromeda[[tmpName]]
    }
  }
  fun(tbls)
}

matchIds <- function(x, table) {
  if (inherits(x, "integer64") || inherits(table, "integer64")) {
    return(match(as.character(x), as.character(table)))
  }
  match(as.numeric(x), as.numeric(table))
}

limitCovariatesToPopulation <- function(covariateData, rowIds) {
  ParallelLogger::logTrace(paste0("Starting to limit covariate data to population..."))

  metaData <- attr(covariateData, "metaData")
  rowIds <- unique(rowIds)

  newCovariateData <- Andromeda::andromeda()
  if (!is.null(covariateData$covariateRef)) {
    newCovariateData$covariateRef <- as.data.frame(dplyr::collect(covariateData$covariateRef))
  }
  if (!is.null(covariateData$analysisRef)) {
    newCovariateData$analysisRef <- as.data.frame(dplyr::collect(covariateData$analysisRef))
  }
  if (!is.null(covariateData$timeRef)) {
    newCovariateData$timeRef <- as.data.frame(dplyr::collect(covariateData$timeRef))
  }

  withTempAndromedaTable(
    covariateData,
    "pop",
    data.frame(rowId = rowIds),
    function(popTbl) {
      newCovariateData$covariates <- covariateData$covariates %>%
        dplyr::semi_join(popTbl, by = "rowId")
    }
  )

  metaData$populationSize <- length(rowIds)
  attr(newCovariateData, "metaData") <- metaData
  newCovariateData <- asCovariateData(newCovariateData)
  ParallelLogger::logTrace(paste0("Finished limiting covariate data to population..."))
  return(newCovariateData)
}

# Closes the Andromeda objects in a list that are still open, each once (a step
# can return the object it was given). For the copies a function makes and does
# not return, which otherwise stay on disk until garbage collection.
closeAndromedas <- function(objects) {
  closed <- character(0)
  for (x in objects) {
    if (!Andromeda::isAndromeda(x) || !Andromeda::isValidAndromeda(x) || x@dbname %in% closed) {
      next
    }
    closed <- c(closed, x@dbname)
    Andromeda::close(x)
  }
  invisible(NULL)
}
