# @file SklearnToJson.R
#
# Copyright 2023 Observational Health Data Sciences and Informatics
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
# limitatons under the License.
#
#' Saves sklearn python model object to json in path
#' @param     model a fitted sklearn python model object
#' @param     path  path to the saved model file
#' @return    nothing, saves the model to the path as json
#' @examples
#' \dontshow{ # dontrun reason: requires python environment with sklearn }
#' \dontrun{ 
#' sklearn <- reticulate::import("sklearn", convert = FALSE)
#' model <- sklearn$tree$DecisionTreeClassifier()
#' model$fit(sklearn$datasets$load_iris()$data, sklearn$datasets$load_iris()$target)
#' saveLoc <- file.path(tempdir(), "model.json")
#' sklearnToJson(model, saveLoc)
#' # the model.json is saved in the tempdir
#' dir(tempdir())
#' # clean up
#' unlink(saveLoc)
#' }
#' @export
sklearnToJson <- function(model, path) {
  py <- reticulate::import_builtins(convert = FALSE)
  json <- reticulate::import("json", convert = FALSE)
  if (inherits(model, "sklearn.tree._classes.DecisionTreeClassifier")) {
    serializedModel <- serializeDecisionTree(model)
  } else if (inherits(model, "sklearn.ensemble._forest.RandomForestClassifier")) {
    serializedModel <- serializeRandomForest(model)
  } else if (inherits(model, "sklearn.ensemble._weight_boosting.AdaBoostClassifier")) {
    serializedModel <- serializeAdaboost(model)
  } else if (inherits(model, "sklearn.naive_bayes.GaussianNB")) {
    serializedModel <- serializeNaiveBayes(model)
  } else if (inherits(model, "sklearn.neural_network._multilayer_perceptron.MLPClassifier")) {
    serializedModel <- serializeMLP(model)
  } else if (inherits(model, "sklearn.svm._classes.SVC")) {
    serializedModel <- serializeSVM(model)
  } else {
    stop("Unsupported model")
  }

  with(py$open(path, "w"), as = file, {
    json$dump(serializedModel, fp = file)
  })
  return(invisible())
}

#' Loads sklearn python model from json
#' @param     path  path to the model json file
#' @return    a sklearn python model object
#' @export
#' @examples
#' \dontshow{ # dontrun reason: requires python environment with sklearn }
#' \dontrun{ 
#' plpData <- getEunomiaPlpData()
#' modelSettings <- setDecisionTree(maxDepth = list(3), minSamplesSplit = list(2),
#'                                   minSamplesLeaf = list(1), maxFeatures = list(100))
#' saveLocation <- file.path(tempdir(), "sklearnFromJson")
#' results <- runPlp(plpData, modelSettings = modelSettings, saveDirectory = saveLocation)
#' # view save model
#' dir(results$model$model, full.names = TRUE)
#' # load into a sklearn object
#' model <- sklearnFromJson(file.path(results$model$model, "model.json"))
#' # max depth is 3 as we set in beginning
#' model$max_depth
#' # clean up
#' unlink(saveLocation, recursive = TRUE)
#' }
sklearnFromJson <- function(path) {
  py <- reticulate::import_builtins(convert = FALSE)
  json <- reticulate::import("json", convert = FALSE)
  with(py$open(path, "r"), as = file, {
    model <- json$load(fp = file)
  })
  if (reticulate::py_bool(model["meta"] == "decision-tree")) {
    model <- deSerializeDecisionTree(model)
  } else if (reticulate::py_bool(model["meta"] == "rf")) {
    model <- deSerializeRandomForest(model)
  } else if (reticulate::py_bool(model["meta"] == "adaboost")) {
    model <- deSerializeAdaboost(model)
  } else if (reticulate::py_bool(model["meta"] == "naive-bayes")) {
    model <- deSerializeNaiveBayes(model)
  } else if (reticulate::py_bool(model["meta"] == "mlp")) {
    model <- deSerializeMlp(model)
  } else if (reticulate::py_bool(model["meta"] == "svm")) {
    model <- deSerializeSVM(model)
  } else {
    stop("Unsupported model")
  }
  return(model)
}

serializeTree <- function(tree) {
  py <- reticulate::import_builtins(convert = FALSE)
  serializedTree <- tree$`__getstate__`()
  nodes <- serializedTree["nodes"]
  dtypes <- nodes$dtype
  fieldNames <- as.character(unlist(reticulate::py_to_r(dtypes$names)))

  # Structured node arrays in scikit-learn >= 1.10 contain subarray fields
  # (e.g. left_cat_bitset) whose elements stay numpy.ndarrays under nodes.tolist().
  # Converting column-by-column yields plain JSON-serializable nested lists.
  nodeColumns <- lapply(fieldNames, function(name) {
    nodes[name]$tolist()
  })
  serializedTree["nodes"] <- py$list(py$map(py$list, do.call(py$zip, nodeColumns)))
  serializedTree["nodes_names"] <- reticulate::r_to_py(fieldNames)
  serializedTree["values"] <- serializedTree["values"]$tolist()
  if (reticulate::py_has_attr(tree, "_n_categories")) {
    serializedTree["_n_categories"] <- tree$`_n_categories`$tolist()
  }

  return(list(serializedTree, dtypes))
}

getSavedTreeNodeNames <- function(tree_dict) {
  if (pythonDictHasKey(tree_dict, "nodes_names")) {
    return(as.character(unlist(reticulate::py_to_r(tree_dict["nodes_names"]))))
  }
  nCols <- if (length(tree_dict["nodes"]) > 0L) {
    length(tree_dict["nodes"][0])
  } else if (pythonDictHasKey(tree_dict, "nodes_dtype")) {
    length(tree_dict["nodes_dtype"])
  } else {
    7L
  }
  if (nCols == 7L) {
    return(c(
      "left_child", "right_child", "feature", "threshold",
      "impurity", "n_node_samples", "weighted_n_node_samples"
    ))
  }
  if (nCols == 8L) {
    return(c(
      "left_child", "right_child", "feature", "threshold",
      "impurity", "n_node_samples", "weighted_n_node_samples",
      "missing_go_to_left"
    ))
  }
  if (nCols == 10L) {
    return(c(
      "left_child", "right_child", "feature", "threshold",
      "left_cat_bitset", "impurity", "n_node_samples",
      "weighted_n_node_samples", "missing_go_to_left", "split_kind"
    ))
  }
  stop(
    sprintf("Unsupported serialized sklearn tree node structure with %d columns.", nCols),
    call. = FALSE
  )
}

deSerializeTree <- function(tree_dict, nFeatures, nClasses, nOutputs) {
  py <- reticulate::import_builtins(convert = FALSE)
  op <- reticulate::import("operator", convert = FALSE)
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  np <- reticulate::import("numpy", convert = FALSE)
  treeMod <- sklearn$tree$`_tree`

  savedNames <- getSavedTreeNodeNames(tree_dict)
  savedNodes <- tree_dict["nodes"]
  nNodes <- as.integer(length(savedNodes))

  if (reticulate::py_has_attr(treeMod, "NODE_DTYPE")) {
    targetDtype <- treeMod$NODE_DTYPE
  } else {
    targetDtype <- np$dtype(py$dict(
      names = as.list(savedNames),
      formats = tree_dict["nodes_dtype"]
    ))
  }
  targetNames <- as.character(unlist(reticulate::py_to_r(targetDtype$names)))

  nodeArray <- np$zeros(nNodes, dtype = targetDtype)
  if (nNodes > 0L) {
    for (name in targetNames) {
      idx <- match(name, savedNames)
      if (!is.na(idx)) {
        colVals <- py$list(py$map(op$itemgetter(as.integer(idx - 1L)), savedNodes))
        reticulate::py_set_item(
          nodeArray,
          name,
          np$array(colVals, dtype = nodeArray[name]$dtype)
        )
      }
    }
    if ("split_kind" %in% targetNames && !("split_kind" %in% savedNames)) {
      # Legacy trees (< 1.10) only contain numeric splits (0) and leaves (-1).
      splitKind <- np$where(
        np$equal(nodeArray["left_child"], -1L),
        -1L,
        0L
      )$astype(nodeArray["split_kind"]$dtype)
      reticulate::py_set_item(nodeArray, "split_kind", splitKind)
    }
  }

  nodeValues <- normalizeLegacyTreeValues(np$array(tree_dict["values"]))
  state <- py$dict(
    max_depth = tree_dict["max_depth"],
    node_count = tree_dict["node_count"],
    nodes = nodeArray,
    values = nodeValues
  )

  nClassesArr <- np$array(reticulate::tuple(nClasses), dtype = np$intp)
  if (reticulate::py_has_attr(treeMod$Tree, "_n_categories")) {
    if (pythonDictHasKey(tree_dict, "_n_categories")) {
      nCategories <- np$array(tree_dict["_n_categories"], dtype = np$intp)
    } else {
      nCategories <- np$full(as.integer(reticulate::py_to_r(nFeatures)), -1L, dtype = np$intp)
    }
    Tree <- treeMod$Tree(nFeatures, nClassesArr, nOutputs, nCategories)
  } else {
    Tree <- treeMod$Tree(nFeatures, nClassesArr, nOutputs)
  }

  Tree$`__setstate__`(state)

  return(Tree)
}

# Older scikit-learn stored class counts in `values` and normalized them when
# predicting; recent versions return the stored values as probabilities.
normalizeLegacyTreeValues <- function(values) {
  np <- reticulate::import("numpy", convert = FALSE)
  totals <- values$sum(axis = 2L, keepdims = TRUE)
  hasMass <- np$greater(totals, 0)
  isCounts <- np$logical_and(hasMass, np$greater(np$abs(np$subtract(totals, 1)), 1e-8))
  if (!reticulate::py_to_r(np$any(isCounts))) {
    return(values)
  }
  np$divide(values, totals, out = values$copy(), where = hasMass)
}

isPythonNone <- function(x) {
  op <- reticulate::import("operator", convert = FALSE)
  reticulate::py_bool(op$is_(x, reticulate::py_none()))
}

sanitizeSklearnTreeParams <- function(params, acceptsCategoricalFeatures) {
  if (!is.list(params)) {
    return(params)
  }
  if (!is.null(params$categorical_features) && length(params$categorical_features) > 0L) {
    stop(
      "Loading scikit-learn tree models fitted with categorical_features is not supported.",
      call. = FALSE
    )
  }
  if (!acceptsCategoricalFeatures) {
    params$categorical_features <- NULL
  }
  params
}

serializeDecisionTree <- function(model) {
  if (reticulate::py_has_attr(model, "is_categorical_") && !isPythonNone(model$is_categorical_)) {
    stop(
      "Serializing scikit-learn tree models fitted with categorical_features is not supported.",
      call. = FALSE
    )
  }
  nFeaturesIn <- if (reticulate::py_has_attr(model, "n_features_in_")) {
    model$n_features_in_
  } else {
    model$tree_$n_features
  }

  tree <- serializeTree(model$tree_)
  dtypes <- tree[[2]]
  tree <- tree[[1]]
  py <- reticulate::import_builtins(convert = FALSE)
  serialized_model <- reticulate::dict(
    "meta" = "decision-tree",
    "feature_importances_" = model$feature_importances_$tolist(),
    "max_features_" = model$max_features_,
    "n_classes_" = py$int(model$n_classes_),
    "n_features_in_" = nFeaturesIn,
    "n_outputs_" = model$n_outputs_,
    "tree_" = tree,
    "classes_" = model$classes_$tolist(),
    "params" = model$get_params()
  )

  tree_dtypes <- list()
  for (i in 0:(length(dtypes) - 1)) {
    tree_dtypes <- c(tree_dtypes, dtypes[[i]]$str)
  }

  serialized_model["tree_"]["nodes_dtype"] <- tree_dtypes
  return(serialized_model)
}

deSerializeDecisionTree <- function(model_dict) {
  np <- reticulate::import("numpy", convert = FALSE)
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  acceptsCategoricalFeatures <- "categorical_features" %in% names(
    reticulate::py_to_r(sklearn$tree$DecisionTreeClassifier()$get_params())
  )
  params <- sanitizeSklearnTreeParams(
    reticulate::py_to_r(model_dict["params"]),
    acceptsCategoricalFeatures = acceptsCategoricalFeatures
  )
  deserialized_model <- do.call(
    sklearn$tree$DecisionTreeClassifier,
    params
  )

  deserialized_model$classes_ <- np$array(model_dict["classes_"])
  deserialized_model$max_features_ <- model_dict["max_features_"]
  deserialized_model$n_classes_ <- model_dict["n_classes_"]
  deserialized_model$n_features_in_ <- model_dict["n_features_in_"]
  deserialized_model$n_outputs_ <- model_dict["n_outputs_"]
  if (acceptsCategoricalFeatures) {
    deserialized_model$is_categorical_ <- reticulate::py_none()
    deserialized_model$`_categorical_encoder` <- reticulate::py_none()
    deserialized_model$`_categorical_counts` <- reticulate::py_none()
    deserialized_model$`_preprocessor` <- reticulate::py_none()
  }

  tree <- deSerializeTree(
    model_dict["tree_"],
    model_dict["n_features_in_"],
    model_dict["n_classes_"],
    model_dict["n_outputs_"]
  )
  deserialized_model$tree_ <- tree

  return(deserialized_model)
}

serializeRandomForest <- function(model) {
  if (reticulate::py_has_attr(model, "is_categorical_") && !isPythonNone(model$is_categorical_)) {
    stop(
      "Serializing scikit-learn tree models fitted with categorical_features is not supported.",
      call. = FALSE
    )
  }
  estimators <- list()
  for (i in 1:length(model$estimators_)) {
    estimators <- c(estimators, serializeDecisionTree(model$estimators_[i - 1]))
  }

  serialized_model <- reticulate::dict(
    "meta" = "rf",
    "max_depth" = model$max_depth,
    "min_samples_split" = model$min_samples_split,
    "min_samples_leaf" = model$min_samples_leaf,
    "min_weight_fraction_leaf" = model$min_weight_fraction_leaf,
    "max_features" = model$max_features,
    "max_leaf_nodes" = model$max_leaf_nodes,
    "min_impurity_decrease" = model$min_impurity_decrease,
    "min_impurity_split" = model$min_samples_split,
    "n_features_in_" = model$n_features_in_,
    "n_outputs_" = model$n_outputs_,
    "classes_" = model$classes_$tolist(),
    "estimators_" = reticulate::r_to_py(estimators),
    "params" = model$get_params(),
    "n_classes_" = model$n_classes_
  )

  if (reticulate::py_bool(model$`__dict__`["oob_score_"] != reticulate::py_none())) {
    serialized_model["oob_score_"] <- model$oob_score_
    serialized_model["oob_decision_function_"] <- model$oob_decision_function_$tolist()
  }

  return(serialized_model)
}

deSerializeRandomForest <- function(model_dict) {
  np <- reticulate::import("numpy", convert = FALSE)
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  acceptsCategoricalFeatures <- "categorical_features" %in% names(
    reticulate::py_to_r(sklearn$ensemble$RandomForestClassifier()$get_params())
  )
  params <- sanitizeSklearnTreeParams(
    reticulate::py_to_r(model_dict["params"]),
    acceptsCategoricalFeatures = acceptsCategoricalFeatures
  )
  model <- do.call(
    sklearn$ensemble$RandomForestClassifier,
    params
  )

  estimators <- list()
  for (i in 1:length(model_dict$estimators_)) {
    estimators <- c(estimators, deSerializeDecisionTree(model_dict["estimators_"][i - 1]))
  }

  model$estimators_ <- np$array(estimators)

  model$classes_ <- np$array(model_dict["classes_"])
  model$n_features_in_ <- model_dict["n_features_in_"]
  model$n_outputs_ <- model_dict["n_outputs_"]
  model$max_depth <- model_dict["max_depth"]
  model$min_samples_split <- model_dict["min_samples_split"]
  model$min_samples_leaf <- model_dict["min_samples_leaf"]
  model$min_weight_fraction_leaf <- model_dict["min_weight_fraction_leaf"]
  model$max_features <- model_dict["max_features"]
  model$max_leaf_nodes <- model_dict["max_leaf_nodes"]
  model$min_impurity_decrease <- model_dict["min_impurity_decrease"]
  model$min_impurity_split <- model_dict["min_impurity_split"]
  model$n_classes_ <- model_dict["n_classes_"]
  if (acceptsCategoricalFeatures) {
    model$is_categorical_ <- reticulate::py_none()
    model$`_categorical_encoder` <- reticulate::py_none()
    model$`_categorical_counts` <- reticulate::py_none()
    model$`_preprocessor` <- reticulate::py_none()
  }

  if (reticulate::py_bool(model_dict$oob_score_ != reticulate::py_none())) {
    model$oob_score_ <- model_dict["oob_score_"]
    model$oob_decision_function_ <- model_dict["oob_decision_function_"]
  }
  return(model)
}

serializeAdaboost <- function(model) {
  estimators <- list()
  for (i in 1:length(model$estimators_)) {
    estimators <- c(estimators, serializeDecisionTree(model$estimators_[i - 1]))
  }
  serialized_model <- reticulate::dict(
    "meta" = "adaboost",
    "estimators_" = reticulate::r_to_py(estimators),
    "n_features_in_" = model$n_features_in_,
    "n_classes_" = model$n_classes_,
    "params" = model$get_params(),
    "classes_" = model$classes_$tolist(),
    "estimator_weights_" = model$estimator_weights_$tolist()
  )

  return(serialized_model)
}

deSerializeAdaboost <- function(model_dict) {
  np <- reticulate::import("numpy", convert = FALSE)
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  params <- restoreAdaBoostAlgorithm(
    reticulate::py_to_r(model_dict["params"]),
    supportsSammeR = reticulate::py_has_attr(sklearn$ensemble$AdaBoostClassifier, "_boost_real"),
    acceptsAlgorithm = "algorithm" %in% names(reticulate::py_to_r(sklearn$ensemble$AdaBoostClassifier()$get_params()))
  )
  model <- do.call(
    sklearn$ensemble$AdaBoostClassifier,
    params
  )
  estimators <- list()
  for (i in 1:length(model_dict$estimators_)) {
    estimators <- c(estimators, deSerializeDecisionTree(model_dict["estimators_"][i - 1]))
  }

  model$estimators_ <- np$array(estimators)
  model$classes_ <- np$array(model_dict["classes_"])
  model$n_features_in_ <- model_dict["n_features_in_"]
  model$n_classes_ <- model_dict["n_classes_"]
  model$estimator_weights_ <- np$array(model_dict["estimator_weights_"])

  return(model)
}

# The saved algorithm decides how predictions are combined, so it is kept when the
# runtime can use it. Recent scikit-learn only implements SAMME.
restoreAdaBoostAlgorithm <- function(params, supportsSammeR, acceptsAlgorithm) {
  algorithm <- if (is.list(params)) params$algorithm else NULL
  params <- sanitizeSklearnAdaBoostParams(params)
  if (is.null(algorithm)) {
    return(params)
  }
  if (identical(algorithm, "SAMME.R") && !supportsSammeR) {
    stop(
      "This AdaBoost model was fitted with algorithm = 'SAMME.R', which the installed ",
      "scikit-learn no longer supports. Refit the model, or load it with an older ",
      "scikit-learn that still implements SAMME.R.",
      call. = FALSE
    )
  }
  if (acceptsAlgorithm) {
    params$algorithm <- algorithm
  }
  params
}

sanitizeSklearnAdaBoostParams <- function(params) {
  if (!is.list(params)) {
    return(params)
  }

  # scikit-learn 1.8 deprecates `algorithm` for AdaBoostClassifier.
  params$algorithm <- NULL

  # scikit-learn renamed `base_estimator` -> `estimator` (keep backwards compatibility).
  if (!is.null(params$base_estimator) && is.null(params$estimator)) {
    params$estimator <- params$base_estimator
  }
  params$base_estimator <- NULL

  return(params)
}

serializeNaiveBayes <- function(model) {
  serialized_model <- reticulate::dict(
    "meta" = "naive-bayes",
    "classes_" = model$classes_$tolist(),
    "class_count_" = model$class_count_$tolist(),
    "class_prior_" = model$class_prior_$tolist(),
    "theta_" = model$theta_$tolist(),
    "epsilon_" = model$epsilon_,
    "params" = model$get_params(),
    "var_" = model$var_$tolist()
  )
  return(serialized_model)
}

deSerializeNaiveBayes <- function(model_dict) {
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  np <- reticulate::import("numpy", convert = FALSE)
  model <- do.call(
    sklearn$naive_bayes$GaussianNB,
    reticulate::py_to_r(model_dict["params"])
  )

  model$classes_ <- np$array(model_dict["classes_"])
  model$class_count_ <- np$array(model_dict["class_count_"])
  model$class_prior_ <- np$array(model_dict["class_prior_"])
  model$theta_ <- np$array(model_dict["theta_"])
  model$epsilon_ <- model_dict["epsilon_"]
  model$var_ <- np$array(model_dict["var_"])

  return(model)
}

serializeMLP <- function(model) {
  # TODO Check if length(intercepts_) is ever different from length(coefs_)
  for (i in 0:(length(model$coefs_) - 1)) {
    reticulate::py_set_item(
      model$coefs_, i,
      model$coefs_[i]$tolist()
    )
    reticulate::py_set_item(
      model$intercepts_, i,
      model$intercepts_[i]$tolist()
    )
  }
  serialized_model <- reticulate::dict(
    "meta" = "mlp",
    "coefs_" = model$coefs_,
    "loss_" = model$loss_,
    "intercepts_" = model$intercepts_,
    "n_iter_" = model$n_iter_,
    "n_layers_" = model$n_layers_,
    "n_outputs_" = model$n_outputs_,
    "out_activation_" = model$out_activation_,
    "params" = model$get_params(),
    "classes_" = model$classes_$tolist()
  )
  return(serialized_model)
}

deSerializeMlp <- function(model_dict) {
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  np <- reticulate::import("numpy", convert = FALSE)

  model <- do.call(
    sklearn$neural_network$MLPClassifier,
    reticulate::py_to_r(model_dict["params"])
  )
  for (i in 0:(length(model_dict["coefs_"]) - 1)) {
    reticulate::py_set_item(
      model_dict["coefs_"], i,
      np$array(model_dict["coefs_"][i])
    )
    reticulate::py_set_item(
      model_dict["intercepts_"], i,
      np$array(model_dict["intercepts_"][i])
    )
  }
  model$coefs_ <- model_dict["coefs_"]
  model$loss_ <- model_dict["loss_"]
  model$intercepts_ <- model_dict["intercepts_"]
  model$n_iter_ <- model_dict["n_iter_"]
  model$n_layers_ <- model_dict["n_layers_"]
  model$n_outputs_ <- model_dict["n_outputs_"]
  model$out_activation_ <- model_dict["out_activation_"]
  model$classes_ <- np$array(model_dict["classes_"])

  return(model)
}

serializeSVM <- function(model) {
  serialized_model <- reticulate::dict(
    "meta" = "svm",
    "class_weight_" = model$class_weight_$tolist(),
    "classes_" = model$classes_$tolist(),
    "support_" = model$support_$tolist(),
    "n_support_" = model$n_support_$tolist(),
    "intercept_" = model$intercept_$tolist(),
    "probA_" = model$probA_$tolist(),
    "probB_" = model$probB_$tolist(),
    "_intercept_" = model$`_intercept_`$tolist(),
    "shape_fit_" = model$shape_fit_,
    "_gamma" = model$`_gamma`,
    "params" = model$get_params()
  )
  if (reticulate::py_has_attr(model, "n_features_in_")) {
    serialized_model["n_features_in_"] <- model$n_features_in_
  }
  if (reticulate::py_has_attr(model, "_effective_probability")) {
    serialized_model["_effective_probability"] <- model$`_effective_probability`
  }
  if (reticulate::py_has_attr(model, "fit_status_")) {
    serialized_model["fit_status_"] <- model$fit_status_
  }
  if (reticulate::py_has_attr(model, "_num_iter")) {
    serialized_model["_num_iter"] <- model$`_num_iter`$tolist()
  }
  if (reticulate::py_has_attr(model, "n_iter_")) {
    serialized_model["n_iter_"] <- model$n_iter_$tolist()
  }
  if (inherits(model$support_vectors_, "numpy.ndarray")) {
    serialized_model["support_vectors_"] <- model$support_vectors_$tolist()
  } else {
    serialized_model["support_vectors_"] <- serializeCsrMatrix(model$support_vectors_)
  }

  if (inherits(model$dual_coef_, "numpy.ndarray")) {
    serialized_model["dual_coef_"] <- model$dual_coef_$tolist()
  } else {
    serialized_model["dual_coef_"] <- serializeCsrMatrix(model$dual_coef_)
  }

  if (inherits(model$`_dual_coef_`, "numpy.ndarray")) {
    serialized_model["_dual_coef_"] <- model$`_dual_coef_`$tolist()
  } else {
    serialized_model["_dual_coef_"] <- serializeCsrMatrix(model$`_dual_coef_`)
  }
  return(serialized_model)
}

pythonDictHasKey <- function(dict, key) {
  reticulate::py_bool(dict$`__contains__`(key))
}

deSerializeSVM <- function(model_dict) {
  sklearn <- reticulate::import("sklearn", convert = FALSE)
  np <- reticulate::import("numpy", convert = FALSE)
  model <- do.call(
    sklearn$svm$SVC,
    reticulate::py_to_r(model_dict["params"])
  )
  model$shape_fit_ <- model_dict$shape_fit_
  model$`_gamma` <- model_dict["_gamma"]
  model$class_weight_ <- np$array(model_dict$class_weight_)$astype(np$float64)
  model$classes_ <- np$array(model_dict["classes_"])
  model$support_ <- np$array(model_dict["support_"])$astype(np$int32)
  model$`_n_support` <- np$array(model_dict["n_support_"])$astype(np$int32)
  model$intercept_ <- np$array(model_dict["intercept_"])$astype(np$float64)
  model$`_probA` <- np$array(model_dict["probA_"])$astype(np$float64)
  model$`_probB` <- np$array(model_dict["probB_"])$astype(np$float64)
  model$`_intercept_` <- np$array(model_dict["_intercept_"])$astype(np$float64)
  if (pythonDictHasKey(model_dict, "n_features_in_")) {
    model$n_features_in_ <- model_dict["n_features_in_"]
  } else {
    model$n_features_in_ <- as.integer(reticulate::py_to_r(model_dict["shape_fit_"])[[2]])
  }
  if (pythonDictHasKey(model_dict, "_effective_probability")) {
    model$`_effective_probability` <- model_dict["_effective_probability"]
  } else {
    probability <- reticulate::py_to_r(model$probability)
    model$`_effective_probability` <- isTRUE(probability)
  }
  if (pythonDictHasKey(model_dict, "fit_status_")) {
    model$fit_status_ <- model_dict["fit_status_"]
  }
  if (pythonDictHasKey(model_dict, "_num_iter")) {
    model$`_num_iter` <- np$array(model_dict["_num_iter"])$astype(np$int32)
  }
  if (pythonDictHasKey(model_dict, "n_iter_")) {
    model$n_iter_ <- np$array(model_dict["n_iter_"])$astype(np$int32)
  }

  if (inherits(model_dict$support_vectors_, "python.builtin.dict") &&
    reticulate::py_bool(model_dict$support_vectors_["meta"] == "csr")) {
    model$support_vectors_ <- deSerializeCsrMatrix(model_dict$support_vectors_)
    model$`_sparse` <- TRUE
  } else {
    model$support_vectors_ <- np$array(model_dict$support_vectors_)$astype(np$float64)
    model$`_sparse` <- FALSE
  }
  if (inherits(model_dict$dual_coef_, "python.builtin.dict") &&
    reticulate::py_bool(model_dict$dual_coef_["meta"] == "csr")) {
    model$dual_coef_ <- deSerializeCsrMatrix(model_dict$dual_coef_)
  } else {
    model$dual_coef_ <- np$array(model_dict$dual_coef_)$astype(np$float64)
  }

  # Binary SVC uses opposite signs for its public and internal coefficients.
  if (inherits(model_dict$`_dual_coef_`, "python.builtin.dict") &&
    reticulate::py_bool(model_dict$`_dual_coef_`["meta"] == "csr")) {
    model$`_dual_coef_` <- deSerializeCsrMatrix(model_dict$`_dual_coef_`)
  } else {
    model$`_dual_coef_` <- np$array(model_dict$`_dual_coef_`)$astype(np$float64)
  }
  return(model)
}

serializeCsrMatrix <- function(csr_matrix) {
  serialized_csr_matrix <- reticulate::dict(
    "meta" = "csr",
    "indices" = csr_matrix$indices$tolist(),
    "indptr" = csr_matrix$indptr$tolist(),
    "_shape" = csr_matrix$`_shape`
  )
  serialized_csr_matrix["data"] <- csr_matrix$data$tolist()
  return(serialized_csr_matrix)
}

deSerializeCsrMatrix <- function(csr_dict,
                                 data_type = np$float64,
                                 indices_type = np$int32,
                                 indptr_type = np$int32) {
  sp <- reticulate::import("scipy", convert = FALSE)
  np <- reticulate::import("numpy", convert = FALSE)
  csr_matrix <- sp$sparse$csr_matrix(
    reticulate::tuple(list(
      np$array(csr_dict["data"])$astype(data_type),
      np$array(csr_dict["indices"])$astype(indices_type),
      np$array(csr_dict["indptr"])$astype(indptr_type)
    )),
    shape = csr_dict["_shape"]
  )
  return(csr_matrix)
}
