#' @title Calculate variance-covariance matrix for adjusted predictions
#' @name vcov
#'
#' @description Returns the variance-covariance matrix for the predicted values from `object`.
#'
#' @param object An object of class `"ggeffects"`, as returned by `predict_response()`.
#' @param ... Currently not used.
#' @inheritParams predict_response
#'
#' @return The variance-covariance matrix for the predicted values from `object`.
#'
#' @details The returned matrix has as many rows (and columns) as possible combinations
#'   of predicted values from the `predict_response()` call. For example, if there
#'   are two variables in the `terms`-argument of `predict_response()` with 3 and 4
#'   levels each, there will be 3*4 combinations of predicted values, so the returned
#'   matrix has a 12x12 dimension. In short, `nrow(object)` is always equal to
#'   `nrow(vcov(object))`. See also 'Examples'.
#'
#' @examples
#' data(efc)
#' model <- lm(barthtot ~ c12hour + neg_c_7 + c161sex + c172code, data = efc)
#' result <- predict_response(model, c("c12hour [meansd]", "c161sex"))
#'
#' vcov(result)
#'
#' # compare standard errors
#' sqrt(diag(vcov(result)))
#' as.data.frame(result)
#'
#' # only two predicted values, no further terms
#' # vcov() returns a 2x2 matrix
#' result <- predict_response(model, "c161sex")
#' vcov(result)
#'
#' # 2 levels for c161sex multiplied by 3 levels for c172code
#' # result in 6 combinations of predicted values
#' # thus vcov() returns a 6x6 matrix
#' result <- predict_response(model, c("c161sex", "c172code"))
#' vcov(result)
#' @export
vcov.ggeffects <- function(object,
                           vcov = NULL,
                           vcov_args = NULL,
                           verbose = TRUE,
                           ...) {
  model <- .get_model_object(object)

  if (is.null(model)) {
    if (verbose) {
      insight::format_alert(
        "Can't access original model to compute variance-covariance matrix of predictions."
      )
    }
    return(NULL)
  }

  # get model data
  model_frame <- .get_model_data(model)

  # check random effect terms. We can't compute SE if data has
  # factors with only one level, however, if user conditions on
  # random effects and only conditions on one level, it is indeed
  # possible to calculate SE - so, ignore random effects for the
  # check of one-level-factors only

  random_effect_terms <- insight::find_random(model, split_nested = TRUE, flatten = TRUE)


  # we can't condition on categorical variables
  condition <- attr(object, "condition")
  if (!is.null(condition)) {
    cn <- names(condition)
    cn.factors <- vapply(
      cn,
      function(.x) is.factor(model_frame[[.x]]) && !(.x %in% random_effect_terms),
      logical(1)
    )
    condition <- condition[!cn.factors]
    if (.is_empty(condition)) condition <- NULL
  }

  const.values <- attr(object, "constant.values")
  const.values <- c(condition, unlist(const.values[vapply(const.values, is.numeric, logical(1))]))
  original_terms <- attr(object, "original.terms")

  # copy data frame with predictions
  newdata <- .data_grid(
    model,
    model_frame,
    terms = original_terms,
    typical = "mean",
    factor_adjustment = FALSE,
    show_pretty_message = FALSE,
    condition = const.values,
    verbose = FALSE
  )

  # add response to newdata. For models fitted with "glmmPQL",
  # the response variable is renamed internally to "zz".
  if (inherits(model, "glmmPQL")) {
    new_response <- 0
    names(new_response) <- "zz"
  } else {
    fr <- insight::find_response(model, combine = FALSE)
    new_response <- rep_len(0, length(fr))
    names(new_response) <- fr
  }

  new_response <- new_response[setdiff(names(new_response), colnames(newdata))]
  newdata <- cbind(as.list(new_response), newdata)

  # clean terms from brackets
  original_terms <- .clean_terms(original_terms)

  newdata <- .sort_like_predictions(newdata, object, original_terms)
  if (is.null(newdata)) {
    if (verbose) {
      insight::format_alert(
        "Could not match the rows of the variance-covariance matrix with the predictions. Returning `NULL`."
      )
    }
    return(NULL)
  }

  # rownames were resorted as well, which causes troubles in model.matrix
  rownames(newdata) <- NULL
  tryCatch(
    .vcov_helper(
      model, model_frame, newdata, vcov = vcov, vcov_args = vcov_args,
      original_terms = original_terms, full.vcov = TRUE,
      constant_values = c(attr(object, "constant.values"), as.list(attr(object, "condition")))
    ),
    error = function(e) {
      if (verbose) {
        insight::format_alert(
          "Could not compute variance-covariance matrix of predictions. No confidence intervals are returned."
        )
      }
      NULL
    }
  )
}



.vcov_helper <- function(model,
                         model_frame,
                         newdata,
                         vcov,
                         vcov_args,
                         original_terms,
                         full.vcov = FALSE,
                         constant_values = NULL) {
  # get variance-covariance matrix
  vcm <- .get_variance_covariance_matrix(model, vcov, vcov_args)

  # coefficients of the count model of pscl models have a "count_" prefix,
  # columns of the model matrix have not. Remove it, so columns can be matched
  if (inherits(model, c("zeroinfl", "hurdle"))) {
    dimnames(vcm) <- lapply(dimnames(vcm), function(i) sub("^count_", "", i))
  }

  # The data grid has all levels of the factors that are held constant (numeric
  # variables if factor() is used in the formula). Standard errors differ between
  # levels, so only use the rows with the levels that were used for the predictions.
  rows <- seq_len(nrow(newdata))
  for (i in setdiff(intersect(names(constant_values), colnames(newdata)), original_terms)) {
    at_level <- which(as.character(newdata[[i]][rows]) == as.character(constant_values[[i]][1]))
    if (length(at_level)) rows <- rows[at_level]
  }

  # we only need one row for each combination of the focal terms. Else, especially
  # for mixed models, we often run into memory allocation problems.
  focal_terms <- intersect(original_terms, colnames(newdata))
  rows <- rows[!duplicated(newdata[rows, focal_terms, drop = FALSE])]

  # code to compute se of prediction taken from
  # http://bbolker.github.io/mixedmodels-misc/glmmFAQ.html#predictions-andor-confidence-or-prediction-intervals-on-predictions # nolint
  if (inherits(model, "fixest")) {
    mm <- .model_matrix_fixest(model, model_frame, newdata[rows, , drop = FALSE])
    if (!all(setdiff(colnames(vcm), ".theta") %in% colnames(mm))) {
      return(NULL)
    }
  } else {
    mm <- .model_matrix_grid(model, model_frame, newdata[rows, , drop = FALSE])
  }

  # names with special characters have backticks in the model matrix, but not always
  # in the variance-covariance matrix
  colnames(mm) <- gsub("`", "", colnames(mm), fixed = TRUE)
  dimnames(vcm) <- lapply(dimnames(vcm), gsub, pattern = "`", replacement = "", fixed = TRUE)

  # aliased coefficients
  aliased <- is.na(diag(vcm))
  vcm <- vcm[!aliased, !aliased, drop = FALSE]

  # The variance-covariance matrix may have further parameters, e.g. thresholds
  if (ncol(mm) != ncol(vcm) || inherits(model, c("polr", "clm", "clm2", "clmm", "mixor", "multinom", "ordinal_weightit", "brmultinom", "bracl", "fixest", "multinom_weightit"))) { # nolint
    shared_columns <- intersect(colnames(mm), colnames(vcm))
    if (!length(shared_columns)) {
      return(NULL)
    }
    mm <- mm[, shared_columns, drop = FALSE]
    vcm <- vcm[shared_columns, shared_columns, drop = FALSE]
  }

  if (full.vcov) {
    mm %*% vcm %*% t(mm)
  } else {
    rowSums((mm %*% vcm) * mm)
  }
}


# The columns of the model matrix only match the coefficients if factors have the
# levels and contrasts of the fitted model, and if terms like poly() or scale() use
# the basis of the fitted model.
.model_matrix_grid <- function(model, model_frame, newdata) {
  model_terms <- tryCatch(
    stats::terms(model),
    error = function(e) insight::find_formula(model, verbose = FALSE)$conditional
  )

  # exception for gamlss, who may have "random()" function in formula
  # we need to remove this term...
  if (inherits(model, "gamlss") && grepl("random\\((.*\\))", insight::safe_deparse(stats::formula(model)))) {
    model_terms <- insight::find_formula(model, verbose = FALSE)$conditional
  }

  # the basis is saved as "predvars". The terms of some models do not have it, e.g.
  # from "pscl" or "ivreg" (then use the terms of the model frame) or "vgam" (then
  # compute it from the model data)
  source_terms <- model_terms
  if (is.null(attr(source_terms, "predvars"))) {
    source_terms <- .safe(attr(model[["model"]], "terms"))
  }
  if (is.null(attr(source_terms, "predvars"))) {
    source_terms <- .safe(attr(
      stats::model.frame(stats::delete.response(stats::terms(model_terms)), model_frame),
      "terms"
    ))
  }

  # the terms of the count model were created inside of zeroinfl() or hurdle(), where
  # `offset` is an argument without value, so offset() is not found in that environment
  if (inherits(model, c("zeroinfl", "hurdle"))) {
    environment(model_terms) <- environment(model[["terms"]][["full"]])
  }

  model_terms <- .copy_predvars(stats::delete.response(stats::terms(model_terms)), source_terms)

  # not all models save the levels, so we restore those of the model data first
  newdata <- .restore_ordered_factors(.restore_factor_levels(newdata, model_frame), model_frame)
  model_contrasts <- .get_model_contrasts(model)
  model_levels <- .get_model_levels(model, model_contrasts)

  model_variables <- gsub("`", "", .terms_variables(model_terms), fixed = TRUE)
  mf <- stats::model.frame(
    model_terms,
    newdata,
    na.action = stats::na.pass,
    xlev = model_levels[names(model_levels) %in% model_variables]
  )
  stats::model.matrix(
    model_terms,
    mf,
    contrasts.arg = model_contrasts[names(model_contrasts) %in% colnames(mf)]
  )
}


# Sort a data grid like the predictions. The order of the predictions differs between
# functions and models. Predictions can also be a subset, or be sorted by the user, so
# we match the values of all focal terms. Returns NULL if values do not match, e.g. for
# `ggeffect()`, which has no columns for the fourth and fifth focal term.
.sort_like_predictions <- function(newdata, predictions, focal_terms) {
  columns <- c("x", "group", "facet", "panel", "grid")[seq_along(focal_terms)]
  grid_values <- lapply(newdata[focal_terms], function(i) droplevels(as.factor(i)))
  # keep the levels that are not in a subset, else value labels can't be matched
  prediction_values <- lapply(columns, function(i) as.factor(predictions[[i]]))
  for (i in seq_along(focal_terms)) {
    # numeric variables can have value labels instead of values in the predictions
    if (
      !all(levels(prediction_values[[i]]) %in% levels(grid_values[[i]])) &&
        nlevels(prediction_values[[i]]) == nlevels(grid_values[[i]])
    ) {
      levels(prediction_values[[i]]) <- levels(grid_values[[i]])
    }
  }
  combine <- function(i) do.call(paste, c(unname(i), sep = "|"))
  grid_values <- combine(grid_values)
  prediction_values <- combine(prediction_values)

  if (!all(prediction_values %in% grid_values)) {
    return(NULL)
  }
  position <- match(grid_values, prediction_values)
  newdata[order(position, na.last = NA), , drop = FALSE]
}


# contrasts of the factors in the (conditional) model
.get_model_contrasts <- function(model) {
  if (isS4(model) || inherits(model, c("glmmTMB", "gamlss"))) {
    model_contrasts <- .safe(attr(stats::model.matrix(model), "contrasts"))
  } else {
    model_contrasts <- .conditional_part(.safe(model[["contrasts"]]))
  }
  if (is.list(model_contrasts)) model_contrasts else NULL
}


# levels of the factors in the (conditional) model. The model data may have
# further levels that were not used to fit the model.
.get_model_levels <- function(model, model_contrasts = NULL) {
  if (inherits(model, "vlm")) {
    model_levels <- .safe(model@xlevels)
  } else if (isS4(model) || inherits(model, c("glmmTMB", "gamlss"))) {
    model_levels <- .safe(stats::.getXlevels(stats::terms(model), stats::model.frame(model)))
  } else if (inherits(model, c("lme", "gls"))) {
    # the row names of contrast matrices are the levels
    model_levels <- lapply(Filter(is.matrix, model_contrasts), rownames)
  } else {
    model_levels <- .safe(model[["xlevels"]])
    if (is.null(model_levels)) {
      model_levels <- .conditional_part(.safe(model[["levels"]]))
    }
  }
  if (is.list(model_levels)) model_levels else NULL
}


# "fixest" has a method for new data, which considers levels, contrasts and the basis
# of poly() etc.
.model_matrix_fixest <- function(model, model_frame, newdata) {
  # terms like "i(f)" have a column for each level, named "f::a", but only for levels
  # that are in the data. Thus, add rows with all levels from the model data.
  params <- names(stats::coef(model))
  i_variables <- unlist(regmatches(params, gregexpr("[^:]+(?=::)", params, perl = TRUE)))
  all_levels <- !duplicated(model_frame[intersect(i_variables, colnames(model_frame))])
  shared <- intersect(colnames(newdata), colnames(model_frame))
  # the data grid has factors for numeric fixed effects, so restore their type. Fixed
  # effects can also be dates, which we compare as text.
  for (i in shared) {
    if (is.numeric(model_frame[[i]])) {
      newdata[[i]] <- as.numeric(as.character(newdata[[i]]))
    } else if (is.factor(newdata[[i]]) && !is.factor(model_frame[[i]])) {
      model_frame[[i]] <- as.character(model_frame[[i]])
    }
  }
  all_data <- droplevels(rbind(newdata[shared], model_frame[all_levels, shared, drop = FALSE]))
  all_data <- .restore_ordered_factors(.restore_factor_levels(all_data, model_frame), model_frame)

  mm <- stats::model.matrix(model, data = all_data, type = "rhs")
  # endogenous variables of instrumental variable models have a separate matrix
  if (!is.null(model[["iv_endo_names_fit"]])) {
    endogenous <- stats::model.matrix(model, data = all_data, type = "iv.endo")
    colnames(endogenous) <- model[["iv_endo_names_fit"]]
    mm <- cbind(mm, endogenous)
  }
  mm[seq_len(nrow(newdata)), , drop = FALSE]
}


# models with several parts, like "betareg", "zeroinfl" or "ivreg", have a list
# for each part
.conditional_part <- function(x) {
  part <- intersect(c("count", "mean", "regressors"), names(x))
  if (length(part) && is.list(x[[part[1]]])) x[[part[1]]] else x
}


# copy the basis of poly(), scale() etc. for all variables of a model
.copy_predvars <- function(model_terms, source_terms) {
  predvars <- attr(source_terms, "predvars")
  positions <- match(.terms_variables(model_terms), .terms_variables(source_terms))
  if (is.null(attr(model_terms, "predvars")) && !is.null(predvars) && !anyNA(positions)) {
    attr(model_terms, "predvars") <- predvars[c(1, positions + 1)]
  }
  model_terms
}


.terms_variables <- function(model_terms) {
  vapply(as.list(attr(model_terms, "variables"))[-1], insight::safe_deparse, character(1))
}


.get_variance_covariance_matrix <- function(model,
                                            vcov,
                                            vcov_args,
                                            skip_if_null = FALSE,
                                            verbose = TRUE,
                                            component = "conditional") {
  # check if robust vcov-matrix is requested
  if (is.null(vcov) && skip_if_null) {
    vcm <- NULL
  } else if (!is.null(vcov)) {
    if (isTRUE(vcov)) {
      # vcov = TRUE - this is the case for `test_prediction()`, to set the
      # vcov-argument for *marginaleffects*
      vcm <- TRUE
    } else if (is.function(vcov)) {
      # user provided a function? then prepare arguments and call function
      # to return a vcov-matrix
      if (is.null(vcov_args) || !is.list(vcov_args)) {
        arguments <- list(model)
      } else {
        arguments <- c(list(model), vcov_args)
      }
      vcm <- as.matrix(do.call("vcov", arguments))
    } else if (is.matrix(vcov)) {
      # user provided a vcov-matrix? directly return in
      vcm <- as.matrix(vcov)
    } else {
      # user provided string? get the related covariance matrix estimation
      # from the *sandwich* or *clubSandwich* packages
      vcm <- as.matrix(suppressMessages(insight::get_varcov(
        model,
        vcov = vcov,
        vcov_args = vcov_args,
        component = component
      )))
    }
    # for zero-inflated models, remove zero-inflation part from vcov
    if (component == "conditional" && inherits(model, c("zeroinfl", "hurdle", "zerotrunc"))) {
      vcm <- vcm[!startsWith(rownames(vcm), "zero_"), !startsWith(rownames(vcm), "zero_"), drop = FALSE]
    }
  } else {
    # get variance-covariance-matrix, depending on model type
    vcm <- suppressMessages(insight::get_varcov(model, component = component))
  }
  vcm
}
