# @file CovariateSummary.R
#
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

#' covariateSummary
#'
#' @description
#' Summarises the covariateData to calculate the mean and standard deviation per covariate
#' if the labels are given it also stratifies this by class label and if the trainRowIds and testRowIds
#' specifying the patients in the train/test sets respectively are input, these values are also stratified
#' by train and test set
#' @details
#' The function calculates various metrics to measure the performance of the model
#' @param covariateData                      The covariateData part of the plpData that is
#'                                           extracted using \code{getPlpData}
#' @param cohort                             The patient cohort to calculate the summary
#' @param labels                             A data.frame with the columns rowId and outcomeCount
#' @param strata                             A data.frame containing the columns rowId, strataName
#' @param variableImportance                 A data.frame with the columns covariateId and
#'                                           value (the variable importance value)
#' @param featureEngineering                 (currently not used )
#'                                           A function or list of functions specifying any feature engineering
#'                                           to create covariates before summarising
#' @examples
#' data("simulationProfile")
#' plpData <- simulatePlpData(simulationProfile, n = 100, seed = 42)
#' covariateSummary <- covariateSummary(plpData$covariateData, plpData$cohorts)
#' head(covariateSummary)
#' @return
#' A data.frame containing: CovariateCount, CovariateMean and CovariateStDev
#' for any specified stratification
#' @export
covariateSummary <- function(
    covariateData,
    cohort,
    labels = NULL,
    strata = NULL,
    variableImportance = NULL,
    featureEngineering = NULL) {
  start <- Sys.time()
  ParallelLogger::logInfo(paste0("Calculating covariate summary @ ", start))
  ParallelLogger::logInfo("This can take a while...")

  if (missing(covariateData)) {
    stop("Must enter the covariateData")
  }

  if (missing(cohort)) {
    stop("Must enter the cohort of patients")
  }

  subsetList <- createCovariateSubsets(
    cohort = cohort,
    labels = labels,
    strata = strata
  )

  # apply feature engineering to a copy, as at prediction, where the steps see
  # the population columns and the labels
  if (!is.null(featureEngineering)) {
    replayLabels <- cohort
    if (!is.null(labels)) {
      labelColumns <- c("rowId", setdiff(colnames(labels), colnames(cohort)))
      replayLabels <- dplyr::left_join(cohort, labels[, labelColumns, drop = FALSE], by = "rowId")
    }
    covariateData <- applyFeatureEngineering(
      plpData = list(labels = replayLabels, covariateData = covariateData),
      settings = featureEngineering
    )$covariateData
    on.exit(closeAndromedas(list(covariateData)), add = TRUE)
  }

  # Summarize all subgroups in a single pass over covariateData$covariates
  covariateSummaries <- summarizeCovariateSubsets(
    covariateData = covariateData,
    subsetList = subsetList
  )

  covariateSummary <- aggregateCovariateSummaries(
    covariateSummariesPerStrata = completeCovariateSummaries(
      covariateSummaries = covariateSummaries,
      subsetList = subsetList
    ),
    labels = labels,
    strata = strata
  )

  # add variable importance if input
  if (!is.null(variableImportance)) {
    covariateSummary <- covariateSummary %>%
      dplyr::left_join(variableImportance, by = "covariateId")
  }

  # add covariate names
  covariateSummary <- covariateData$covariateRef %>%
    dplyr::collect() %>%
    dplyr::left_join(covariateSummary, by = "covariateId")

  ParallelLogger::logInfo(paste0("Finished covariate summary @ ", Sys.time()))
  delta <- Sys.time() - start
  ParallelLogger::logInfo(
    "Time to calculate covariate summary: ",
    signif(delta, 3), " ", attr(delta, "units")
  )
  return(covariateSummary)
}


# Covariates are stored sparsely, so a subgroup where a covariate is always zero
# has no row for it. Add those rows so the subgroup still counts in pooled denominators.
completeCovariateSummaries <- function(covariateSummaries, subsetList) {
  subsetSizes <- data.frame(
    group = sapply(subsetList, function(x) x$subsetName),
    N = sapply(subsetList, function(x) nrow(x$subset))
  )
  completeSummaries <- tidyr::crossing(
    covariateId = unique(covariateSummaries$covariateId),
    subsetSizes
  ) %>%
    dplyr::left_join(
      covariateSummaries %>% dplyr::select(-"N"),
      by = c("covariateId", "group")
    ) %>%
    tidyr::replace_na(list(
      CovariateCount = 0,
      sumVal = 0,
      sumSquares = 0,
      CovariateMean = 0,
      CovariateStDev = 0
    ))
  return(completeSummaries)
}


# aggregate the covariateSummaries:
aggregateCovariateSummaries <- function(
    covariateSummariesPerStrata,
    labels,
    strata) {
  # if no labels or strata
  if (is.null(labels) && is.null(strata)) {
    ParallelLogger::logInfo("Aggregating with no labels or strata")
    result <- covariateSummariesPerStrata %>%
      dplyr::select(
        "covariateId",
        "CovariateCount",
        "CovariateMean",
        "CovariateStDev",
      )
  }

  # if labels but no strata or strata and no labels
  if ((!is.null(labels) && is.null(strata)) || (is.null(labels) && !is.null(strata))) {
    ParallelLogger::logInfo("Aggregating with only labels or strata")
    resultLabels <- covariateSummariesPerStrata %>%
      dplyr::select(
        "group",
        "covariateId",
        "CovariateCount",
        "CovariateMean",
        "CovariateStDev",
      )

    resultLabels <- tidyr::pivot_longer(
      data = resultLabels,
      cols = colnames(resultLabels)[!colnames(resultLabels) %in% c("covariateId", "group")],
      names_to = "variable",
      values_to = "value"
    )

    resultLabels <- resultLabels %>%
      dplyr::mutate(group_variable = paste(.data$group, .data$variable, sep = "_")) %>%
      dplyr::select(-"group", -"variable")

    resultLabels <- tidyr::pivot_wider(
      data = resultLabels,
      names_from = "group_variable",
      values_from = "value",
      values_fill = 0
    )

    # the standardized mean difference compares the outcome groups, which only labels define
    if (!is.null(labels)) {
      resultLabels <- resultLabels %>%
        dplyr::mutate(StandardizedMeanDiff = (.data$WithOutcome_CovariateMean - .data$WithNoOutcome_CovariateMean) / sqrt((.data$WithOutcome_CovariateStDev^2 + .data$WithNoOutcome_CovariateStDev^2) / 2))
    }


    resultAll <- covariateSummariesPerStrata %>%
      dplyr::group_by(.data$covariateId) %>%
      dplyr::summarise(
        CovariateCount = sum(.data$CovariateCount),
        CovariateMean = sum(.data$sumVal) / sum(.data$N),
        CovariateStDev = sqrt(sum(.data$sumSquares) / sum(.data$N) - (sum(.data$sumVal) / sum(.data$N))^2)
      )

    result <- resultAll %>% dplyr::left_join(resultLabels, by = "covariateId")
  }

  # if strata and labels
  if (!is.null(labels) && !is.null(strata)) {
    ParallelLogger::logInfo("Aggregating with labels and strata")
    # labels and strata
    resultLabelStratas <- covariateSummariesPerStrata %>%
      dplyr::select(
        "group",
        "covariateId",
        "CovariateCount",
        "CovariateMean",
        "CovariateStDev",
      )

    resultLabelStratas <- tidyr::pivot_longer(
      data = resultLabelStratas,
      cols = colnames(resultLabelStratas)[!colnames(resultLabelStratas) %in% c("covariateId", "group")],
      names_to = "variable",
      values_to = "value"
    )

    resultLabelStratas <- resultLabelStratas %>%
      dplyr::mutate(group_variable = paste(.data$group, .data$variable, sep = "_")) %>%
      dplyr::select(-"group", -"variable")

    resultLabelStratas <- tidyr::pivot_wider(
      data = resultLabelStratas,
      names_from = "group_variable",
      values_from = "value",
      values_fill = 0
    )

    # labels only
    resultLabels <- covariateSummariesPerStrata %>%
      dplyr::mutate(
        groupLabel = sapply(.data$group, function(x) {
          ifelse(
            length(grep("WithNoOutcome", x)) > 0,
            "WithNoOutcome",
            "WithOutcome"
          )
        })
      ) %>%
      dplyr::group_by(.data$covariateId, .data$groupLabel) %>%
      dplyr::summarise(
        CovariateCount = sum(.data$CovariateCount),
        CovariateMean = sum(.data$sumVal) / sum(.data$N),
        CovariateStDev = sqrt(sum(.data$sumSquares) / sum(.data$N) - (sum(.data$sumVal) / sum(.data$N))^2)
      ) %>%
      dplyr::select(
        "groupLabel",
        "covariateId",
        "CovariateCount",
        "CovariateMean",
        "CovariateStDev"
      )

    resultLabels <- tidyr::pivot_longer(
      data = resultLabels,
      cols = colnames(resultLabels)[!colnames(resultLabels) %in% c("covariateId", "groupLabel")],
      names_to = "variable",
      values_to = "value"
    )

    resultLabels <- resultLabels %>%
      dplyr::mutate(group_variable = paste(.data$groupLabel, .data$variable, sep = "_")) %>%
      dplyr::select(-"groupLabel", -"variable")

    resultLabels <- tidyr::pivot_wider(
      data = resultLabels,
      names_from = "group_variable",
      values_from = "value",
      values_fill = 0
    )

    resultLabels <- resultLabels %>%
      dplyr::mutate(StandardizedMeanDiff = (.data$WithOutcome_CovariateMean - .data$WithNoOutcome_CovariateMean) / sqrt((.data$WithOutcome_CovariateStDev^2 + .data$WithNoOutcome_CovariateStDev^2) / 2))


    # all results
    resultAll <- covariateSummariesPerStrata %>%
      dplyr::group_by(.data$covariateId) %>%
      dplyr::summarise(
        CovariateCount = sum(.data$CovariateCount),
        CovariateMean = sum(.data$sumVal) / sum(.data$N),
        CovariateStDev = sqrt(sum(.data$sumSquares) / sum(.data$N) - (sum(.data$sumVal) / sum(.data$N))^2)
      )

    result <- resultAll %>%
      dplyr::left_join(resultLabels, by = "covariateId") %>%
      dplyr::left_join(resultLabelStratas, by = "covariateId")
  }

  return(result)
}


createCovariateSubsets <- function(
    cohort,
    labels = NULL,
    strata = NULL) {
  if (!is.null(labels)) {
    ParallelLogger::logInfo("Creating binary labels")
    cohort <- cohort %>%
      dplyr::inner_join(labels, by = "rowId") %>%
      dplyr::mutate(label = ifelse(.data$outcomeCount == 0, "WithNoOutcome", "WithOutcome"))
  } else {
    cohort$label <- ""
  }

  if (!is.null(strata)) {
    ParallelLogger::logInfo("Joining with strata")
    cohort <- cohort %>% dplyr::inner_join(strata, by = "rowId")
  } else {
    cohort$strataName <- ""
  }

  cohort <- cohort %>%
    dplyr::mutate(finalStrata = paste0(.data$strataName, .data$label))

  finalStratas <- unique(cohort$finalStrata)

  result <- list()
  length(result) <- length(finalStratas)

  for (i in 1:length(finalStratas)) {
    ParallelLogger::logInfo(paste0("calculating subset of strata ", i))
    subset <- cohort %>%
      dplyr::filter(.data$finalStrata == finalStratas[[i]]) %>%
      dplyr::select("rowId")

    result[[i]] <- list(
      subset = subset,
      subsetName = finalStratas[[i]]
    )
  }

  return(result)
}



summarizeCovariateSubsets <- function(covariateData, subsetList) {
  if (length(subsetList) == 0L) {
    return(data.frame(
      covariateId = numeric(0),
      CovariateCount = integer(0),
      sumVal = numeric(0),
      sumSquares = numeric(0),
      CovariateMean = numeric(0),
      CovariateStDev = numeric(0),
      N = integer(0),
      group = character(0),
      stringsAsFactors = FALSE
    ))
  }
  subsetMap <- dplyr::bind_rows(lapply(subsetList, function(x) {
    data.frame(
      rowId = x$subset$rowId,
      group = rep(as.character(x$subsetName), nrow(x$subset)),
      stringsAsFactors = FALSE
    )
  }))
  subsetSizes <- stats::setNames(
    vapply(subsetList, function(x) nrow(x$subset), integer(1)),
    vapply(subsetList, function(x) as.character(x$subsetName), character(1))
  )

  result <- withTempAndromedaTable(
    covariateData,
    "submap",
    subsetMap,
    function(subMapTbl) {
      subsetCovariates <- covariateData$covariates %>%
        dplyr::inner_join(subMapTbl, by = "rowId")
      if ("timeId" %in% colnames(subsetCovariates)) {
        covData <- subsetCovariates %>%
          dplyr::group_by(.data$group, .data$rowId, .data$covariateId) %>%
          dplyr::summarise(
            covariateValue = mean(.data$covariateValue, na.rm = TRUE),
            .groups = "drop"
          )
      } else {
        covData <- subsetCovariates
      }
      covData %>%
        dplyr::group_by(.data$group, .data$covariateId) %>%
        dplyr::summarise(
          CovariateCount = dplyr::n(),
          sumVal = sum(.data$covariateValue, na.rm = TRUE),
          sumSquares = sum(.data$covariateValue^2, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        dplyr::collect()
    }
  )

  nVec <- unname(subsetSizes[match(result$group, names(subsetSizes))])
  result$CovariateMean <- 1.0 * result$sumVal / nVec
  result$CovariateStDev <- sqrt(result$sumSquares / nVec - (result$sumVal / nVec)^2)
  result$N <- nVec
  result[, c(
    "covariateId", "CovariateCount", "sumVal", "sumSquares",
    "CovariateMean", "CovariateStDev", "N", "group"
  ), drop = FALSE]
}

covariateSummarySubset <- function(
    covariateData,
    subset,
    subsetName = "") {
  N <- length(subset)

  ParallelLogger::logInfo("Restricting to subgroup")
  # aggregated where the covariates are, without copying them
  withTempAndromedaTable(
    covariateData,
    "restrict",
    data.frame(rowId = subset),
    function(restrictTbl) {
      subsetCovariates <- covariateData$covariates %>%
        dplyr::inner_join(restrictTbl, by = "rowId")

      if ("timeId" %in% colnames(subsetCovariates)) {
        # For temporal data, aggregate so that each (rowId, covariateId) appears once.
        covData <- subsetCovariates %>%
          dplyr::group_by(.data$rowId, .data$covariateId) %>%
          dplyr::summarise(
            covariateValue = mean(.data$covariateValue, na.rm = TRUE), # or another summary like mean
            .groups = "drop" # ungroup after summarising
          )
      } else {
        # For non-temporal data, use the data as is.
        covData <- subsetCovariates
      }

      ParallelLogger::logInfo(paste0("Calculating summary for subgroup ", subsetName))

      covData %>%
        dplyr::group_by(.data$covariateId) %>%
        dplyr::summarise(
          CovariateCount = dplyr::n(),
          sumVal = sum(.data$covariateValue, na.rm = TRUE),
          sumSquares = sum(.data$covariateValue^2, na.rm = TRUE)
        ) %>%
        dplyr::mutate(
          CovariateMean = 1.0 * .data$sumVal / N,
          CovariateStDev = sqrt(.data$sumSquares / N - (.data$sumVal / N)^2),
          N = N,
          group = subsetName
        ) %>%
        dplyr::collect()
    }
  )
}

