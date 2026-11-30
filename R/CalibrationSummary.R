# @file CalibrationSummary.R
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

#' Get a sparse summary of the calibration
#'
#' @details
#' Generates a sparse summary showing the predicted probabilities and the observed fractions. Predictions are
#' stratified into equally sized bins of predicted probabilities.
#'
#' @param prediction            A prediction object as generated using the
#'                              \code{\link{predict}} functions.
#' @param predictionType        The type of prediction (binary or survival)
#' @param typeColumn            A column that is used to stratify the results
#' @param numberOfStrata        The number of strata in the plot.
#' @param truncateFraction      This fraction of probability values will be ignored when plotting, to
#'                              avoid the x-axis scale being dominated by a few outliers.
#'
#' @return
#' A dataframe with the calibration summary
#' @examples
#' # mock prediction dataframe
#' set.seed(42)
#' predictedRisk <- stats::runif(200)
#' outcomeCount <- stats::rbinom(200, 1, predictedRisk)
#' prediction <- data.frame(
#'   rowId = seq_len(200),
#'   value = predictedRisk,
#'   outcomeCount = outcomeCount,
#'   evaluationType = "Test"
#' )
#' calibrationSummary <- getCalibrationSummary(
#'   prediction,
#'   "binary",
#'   numberOfStrata = 10,
#'   typeColumn = "evaluationType"
#' )
#' calibrationSummary
#' @export
getCalibrationSummary <- function(
    prediction,
    predictionType,
    typeColumn = "evaluation",
    numberOfStrata = 10,
    truncateFraction = 0.05) {
  evaluation <- do.call(
    what = paste0("getCalibrationSummary_", predictionType),
    args = list(
      prediction = prediction,
      evalColumn = typeColumn,
      numberOfStrata = numberOfStrata,
      truncateFraction = truncateFraction,
      timepoint = attr(prediction, "metaData")$timepoint
    )
  )

  return(evaluation)
}


getCalibrationSummary_binary <- function(
    prediction,
    evalColumn,
    numberOfStrata = 10,
    truncateFraction = 0.05,
    ...) {
  result <- c()
  evalTypes <- unique(as.data.frame(prediction)[, evalColumn])

  for (evalType in evalTypes) {
    predictionOfInterest <- prediction %>% dplyr::filter(.data[[evalColumn]] == evalType)


    q <- unique(stats::quantile(predictionOfInterest$value, (1:(numberOfStrata - 1)) / numberOfStrata))
    predictionOfInterest$predictionThresholdId <- cut(predictionOfInterest$value,
      breaks = unique(c(-0.00001, q, max(predictionOfInterest$value))),
      labels = FALSE
    )

    predictionOfInterest <- merge(predictionOfInterest,
      data.frame(predictionThresholdId = 1:(length(q) + 1), predictionThreshold = c(0, q)),
      by = "predictionThresholdId", all.x = TRUE
    )

    # count the number of persons with the age/gender strata
    PersonCountAtRisk <- stats::aggregate(rowId ~ predictionThreshold,
      data = predictionOfInterest, length
    )
    names(PersonCountAtRisk)[2] <- "PersonCountAtRisk"

    # count the number of persons with the age/gender strata in T also in O at time-at-risk
    PersonCountWithOutcome <- stats::aggregate(outcomeCount ~ predictionThreshold,
      data = predictionOfInterest, sum
    )
    names(PersonCountWithOutcome)[2] <- "PersonCountWithOutcome"

    strataData <- merge(
      PersonCountAtRisk,
      PersonCountWithOutcome
    )

    # Select all persons within the predictionThreshold, compute their average predicted probability
    averagePredictedProbability <- stats::aggregate(
      predictionOfInterest$value, list(predictionOfInterest$predictionThreshold),
      mean
    )
    colnames(averagePredictedProbability) <- c("predictionThreshold", "averagePredictedProbability")
    strataData <- merge(strataData, averagePredictedProbability)

    StDevPredictedProbability <- stats::aggregate(
      predictionOfInterest$value, list(predictionOfInterest$predictionThreshold),
      stats::sd
    )
    colnames(StDevPredictedProbability) <- c("predictionThreshold", "StDevPredictedProbability")
    strataData <- merge(strataData, StDevPredictedProbability)

    # MinPredictedProbability, P25PredictedProbability, MedianPredictedProbability,
    # P75PredictedProbability, MaxPredictedProbability
    quantiles <- stats::aggregate(
      predictionOfInterest$value, list(predictionOfInterest$predictionThreshold),
      function(x) stats::quantile(x, probs = c(0, 0.25, 0.5, 0.75, 1))
    )
    quantiles <- as.matrix(quantiles)
    colnames(quantiles) <- c(
      "predictionThreshold", "MinPredictedProbability",
      "P25PredictedProbability", "MedianPredictedProbability",
      "P75PredictedProbability", "MaxPredictedProbability"
    )
    strataData <- merge(strataData, quantiles)

    # From among all persons in T within the age/gender strata, compute the proportion in O during the time-at-risk  (PersonCountWithOutcome / PersonCountAtRisk)
    # TODO: need to make sure PersonCountAtRisk is not zero - how to handle zeros?
    strataData$observedIncidence <- strataData$PersonCountWithOutcome / strataData$PersonCountAtRisk

    strataData$evaluation <- evalType

    # what is this used for?
    attr(strataData, "lims") <- stats::quantile(
      predictionOfInterest$value,
      c(truncateFraction, 1 - truncateFraction)
    )

    result <- rbind(
      result,
      strataData
    )
  }

  return(result)
}



getCalibrationSummary_survival <- function(
    prediction,
    evalColumn,
    numberOfStrata = 10,
    truncateFraction = 0.01,
    timepoint = NULL,
    ...) {
  rlang::check_installed(
    pkg = c("survival"),
    reason = "getCalibrationSummary_survival requires the survival package to be installed"
  )
  result <- c()
  evalTypes <- unique(as.data.frame(prediction)[, evalColumn])

  for (evalType in evalTypes) {
    predictionOfInterest <- prediction %>% dplyr::filter(.data[[evalColumn]] == evalType)

    # add in calibration for  survival
    t <- predictionOfInterest$survivalTime
    y <- ifelse(predictionOfInterest$outcomeCount > 0, 1, 0)

    if (length(unique(predictionOfInterest$value)) <= numberOfStrata) {
      gval <- 10
    } else {
      gval <- numberOfStrata
    }
    groups <- cut2(predictionOfInterest$value, g = gval)
    n.groups <- length(levels(groups))
    # labels are rounded and can repeat, so bins are selected by their integer code
    groupIds <- as.integer(groups)
    groupStat <- function(fun) {
      unname(tapply(
        predictionOfInterest$value, factor(groupIds, levels = seq_len(n.groups)), fun
      ))
    }
    pred <- groupStat(mean)
    sizesN <- groupStat(length)
    riskQuantiles <- do.call(rbind, lapply(seq_len(n.groups), function(q) {
      stats::quantile(predictionOfInterest$value[groupIds == q],
        probs = c(0, 0.25, 0.5, 0.75, 1), names = FALSE
      )
    }))
    obs.q <- NULL
    obs.lower.q <- NULL
    obs.upper.q <- NULL
    avPred <- NULL
    for (q in 1:n.groups) {
      inGroup <- groupIds == q
      horizon <- if (is.null(timepoint)) max(t[inGroup], na.rm = TRUE) else timepoint
      km <- kmIncidenceAtTimepoint(t[inGroup], y[inGroup], horizon)
      obs.q <- c(obs.q, km$incidence)
      obs.lower.q <- c(obs.lower.q, km$lower)
      obs.upper.q <- c(obs.upper.q, km$upper)
    }

    midpoints <- function(x, dp = 6) {
      if (length(grep(",", x)) > 0) {
        lower <- as.double(gsub("\\[", "", gsub("\\(", "", strsplit(x, ",")[[1]][1])))
        upper <- as.double(gsub("\\]", "", gsub("\\)", "", strsplit(x, ",")[[1]][2])))
        return(round(lower + (upper - lower) / 2, dp))
      } else {
        return(as.double(x))
      }
    }

    calibrationSummary <- data.frame(
      evaluation = evalType,
      predictionThreshold = unlist(
        lapply(
          levels(groups),
          midpoints
        )
      ),
      averagePredictedProbability = pred,
      StDevPredictedProbability = groupStat(stats::sd),
      MinPredictedProbability = riskQuantiles[, 1],
      P25PredictedProbability = riskQuantiles[, 2],
      MedianPredictedProbability = riskQuantiles[, 3],
      P75PredictedProbability = riskQuantiles[, 4],
      MaxPredictedProbability = riskQuantiles[, 5],
      observedIncidence = obs.q,
      observedIncidenceLB = obs.lower.q,
      observedIncidenceUB = obs.upper.q,
      PersonCountAtRisk = sizesN
    )

    result <- rbind(
      result,
      calibrationSummary
    )
  }

  return(result)
}
