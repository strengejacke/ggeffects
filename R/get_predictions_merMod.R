#' @export
get_predictions.merMod <- function(model,
                                   data_grid = NULL,
                                   terms = NULL,
                                   ci_level = 0.95,
                                   type = NULL,
                                   typical = NULL,
                                   vcov = NULL,
                                   vcov_args = NULL,
                                   condition = NULL,
                                   interval = "confidence",
                                   bias_correction = FALSE,
                                   link_inverse = insight::link_inverse(model),
                                   model_info = NULL,
                                   verbose = TRUE,
                                   ...) {
  # does user want standard errors?
  se <- !is.null(ci_level) && !is.na(ci_level)

  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level)) {
    ci <- (1 + ci_level) / 2
  } else {
    ci <- 0.975
  }

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  # check whether predictions should be conditioned
  # on random effects (grouping level) or not.
  if (type == "fixed") {
    ref <- NA
    se_fit <- !identical(interval, "prediction")
  } else {
    # se.fit = TRUE currently doesn't work when re.form = NULL
    ref <- NULL
    se_fit <- FALSE
  }

  if (type %in% c("simulate", "simulate_random")) {
    # simulate predictions
    data_grid <- .do_simulate(model, terms, ci, type, interval = interval, ...)
  } else {
    # regular predictions. When we request standard errors, we predict on the
    # link scale: since lme4 1.1-38, `se.fit` is returned on the scale given
    # in `type`, but the confidence intervals below need link-scale SEs
    predict_type <- if (se_fit) "link" else "response"
    # for fixed effects only, we compute the link-scale SEs from vcov(model)
    # (p x p). `predict(se.fit = TRUE)` builds the dense (q + p)^2 matrix of
    # all random effects and parameters, which needs gigabytes for models with
    # thousands of groups (#636)
    fixed_se <- .fixed_effects_se(model, data_grid, se_fit && se)
    # let lme4 return SEs only if requested and not computed above
    se_fit <- se_fit && se && is.null(fixed_se)
    lme4_predictions <- suppressWarnings(stats::predict(
      model,
      newdata = data_grid,
      type = predict_type,
      re.form = ref,
      allow.new.levels = TRUE,
      se.fit = se_fit,
      ...
    ))
    # do we have standard errors returned by 'predict()'?
    if (is.list(lme4_predictions)) {
      # if yes, copy predictions and standard errors
      data_grid$predicted <- as.vector(lme4_predictions$fit)
      standard_errors <- as.vector(lme4_predictions$se.fit)
    } else {
      # else, use SEs computed from vcov(model), or NULL to compute them below
      data_grid$predicted <- as.vector(lme4_predictions)
      standard_errors <- fixed_se
    }
    # back-transform link-scale predictions to the response scale
    if (predict_type == "link") {
      model_link_inverse <- insight::link_inverse(model)
      if (!is.null(model_link_inverse)) {
        data_grid$predicted <- model_link_inverse(data_grid$predicted)
      }
    }

    # user wants standard errors?
    if (se) {
      # do we have regular standard errors, returned by 'predict()'?
      if (is.null(standard_errors)) {
        # if not, get standard errors from variance-covariance matrix
        vcov_predictions <- .standard_error_predictions(
          model = model,
          prediction_data = data_grid,
          typical = typical,
          terms = terms,
          type = type,
          condition = condition,
          interval = interval
        )
        # make sure own computed SE match length of predictions
        if (.check_returned_se(vcov_predictions)) {
          standard_errors <- vcov_predictions$se.fit
          data_grid <- vcov_predictions$prediction_data
        }
      } else {
        vcov_predictions <- NULL
      }
      # if we successfully retrieved standard errors, calculate CI
      if (!is.null(standard_errors)) {
        if (is.null(link_inverse)) {
          # calculate CI for linear mixed models
          data_grid$conf.low <- data_grid$predicted - tcrit * standard_errors
          data_grid$conf.high <- data_grid$predicted + tcrit * standard_errors
        } else {
          # Form the interval around the original link-scale prediction.
          link <- insight::link_function(model)
          eta <- link(data_grid$predicted)
          data_grid$conf.low <- link_inverse(eta - tcrit * standard_errors)
          data_grid$conf.high <- link_inverse(eta + tcrit * standard_errors)
        }
        # copy standard errors
        attr(data_grid, "std.error") <- standard_errors
        if (!is.null(vcov_predictions)) {
          attr(data_grid, "prediction.interval") <- attr(vcov_predictions, "prediction_interval")
        }
      } else {
        data_grid$conf.low <- NA
        data_grid$conf.high <- NA
      }
    } else {
      data_grid$conf.low <- NA
      data_grid$conf.high <- NA
    }

    if (isTRUE(bias_correction) && !is.null(link_inverse)) {
      link <- insight::link_function(model)
      data_grid$predicted <- link_inverse(link(data_grid$predicted))
    }
  }

  data_grid
}

# Link-scale standard errors of fixed-effects predictions, computed as
# sqrt(diag(X V X')) with V = vcov(model, use.hessian = FALSE). The model
# matrix is built like in lme4's `predict.merMod()` for `newdata`, so SEs equal
# `se.fit = TRUE` (with `re.form = NA`) without forming the dense (q + p)^2
# covariance matrix of random effects and fixed effects. Returns `NULL` if SEs
# cannot be computed this way or `compute = FALSE`, so the caller can fall back
# to `predict(se.fit = TRUE)`.
.fixed_effects_se <- function(model, data_grid, compute = TRUE) {
  if (!compute || !inherits(model, "merMod") || inherits(model, "nlmerMod")) {
    return(NULL)
  }
  tryCatch(
    {
      beta_names <- names(lme4::fixef(model))
      model_terms <- stats::delete.response(stats::terms(model, fixed.only = TRUE))
      model_frame <- stats::model.frame(model)
      xlev <- lapply(model_frame[vapply(model_frame, is.factor, logical(1))], levels)
      new_frame <- suppressWarnings(stats::model.frame(
        model_terms,
        data_grid,
        na.action = stats::na.pass,
        xlev = xlev
      ))
      X <- stats::model.matrix(
        model_terms,
        new_frame,
        contrasts.arg = attr(lme4::getME(model, "X"), "contrasts")
      )
      # rank-deficient fits: lme4 drops columns, so do we
      if (!all(beta_names %in% colnames(X))) {
        return(NULL)
      }
      X <- X[, beta_names, drop = FALSE]
      # lme4 uses the covariance matrix from the final PIRLS step (no Hessian)
      V <- as.matrix(suppressWarnings(stats::vcov(model, use.hessian = FALSE)))
      if (!all(beta_names %in% rownames(V)) || nrow(X) != nrow(data_grid)) {
        return(NULL)
      }
      V <- V[beta_names, beta_names, drop = FALSE]
      sqrt(as.vector(rowSums((X %*% V) * X)))
    },
    error = function(e) NULL
  )
}

#' @export
get_predictions.lmerMod <- get_predictions.merMod

#' @export
get_predictions.glmerMod <- get_predictions.merMod

#' @export
get_predictions.nlmerMod <- get_predictions.merMod

#' @export
get_predictions.merModLmerTest <- get_predictions.merMod

#' @export
get_predictions.rlmerMod <- get_predictions.merMod
