#' @export
get_predictions.mlogit <- function(model,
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
  # bind IDX to new data
  dat <- insight::get_data(model, source = "frame", verbose = FALSE)
  data_grid <- do.call(rbind, lapply(seq_along(levels(dat$idx$id2)), function(i) {
    data_grid$idx <- sprintf("%g:%s", i, levels(dat$idx$id2)[i])
    data_grid
  }))

  prdat <- stats::predict(
    model,
    newdata = data_grid,
    ...
  )

  # stack columns
  prdat <- utils::stack(as.data.frame(prdat))
  colnames(prdat) <- c("predicted", "response.level")
  cbind(data_grid, prdat)
}


#' @export
get_predictions.mblogit <- function(model,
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
  se <- (!is.null(ci_level) && !is.na(ci_level))

  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level))
    ci <- (1 + ci_level) / 2
  else
    ci <- 0.975

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  pr <- .predict_mclogit(model, data_grid, type, se, vcov, vcov_args, verbose, ...)

  if (se) {
    prdat <- as.data.frame(pr$fit)
    sedat <- as.data.frame(pr$se.fit)
  } else {
    prdat <- as.data.frame(pr)
    sedat <- NULL
  }

  # bind predictions to model frame
  data_grid <- cbind(prdat, data_grid)

  # for proportional ordinal logistic regression (see MASS::polr),
  # we have predicted values for each response category. Hence,
  # gather columns

  data_grid <- .gather(data_grid, names_to = "response.level", values_to = "predicted", colnames(prdat))

  if (se && !is.null(sedat)) {
    sefram <- .gather(sedat, names_to = "response.level", values_to = "se", colnames(sedat))
    # CI
    data_grid <- .ci_logit_scale(data_grid, data_grid$predicted, sefram$se, tcrit)
  } else {
    # CI
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  }
  data_grid
}


#' @export
get_predictions.mclogit <- function(model,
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

  # add response to new data
  resp <- insight::find_response(model, combine = FALSE)
  cn <- c(colnames(data_grid), resp)
  for (r in resp) {
    data_grid <- cbind(data_grid, 1)
  }
  colnames(data_grid) <- cn

  prdat <- .predict_mclogit(model, data_grid, type, se, vcov, vcov_args, verbose, ...)

  # did user request standard errors? if yes, compute CI
  if (se) {
    # copy predictions
    data_grid$predicted <- prdat$fit

    # calculate CI
    data_grid <- .ci_logit_scale(data_grid, prdat$fit, prdat$se.fit, tcrit)
  } else {
    # copy predictions
    data_grid$predicted <- as.vector(prdat)

    # no CI
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  }

  data_grid
}


# predictions of mclogit and mblogit models. `predict()` of mclogit models with
# random effects adds the random effects of the group levels in the data grid
# (`conditional = TRUE`). Population-level predictions (`type = "fixed"`) need
# `conditional = FALSE`, which sets the random effects to zero.
.predict_mclogit <- function(model,
                             data_grid,
                             type,
                             se,
                             vcov = NULL,
                             vcov_args = NULL,
                             verbose = TRUE,
                             ...) {
  dots <- list(...)
  # `predict()` fails if factors do not have all levels, e.g. when they are held
  # constant, and it uses the contrasts of the new data
  model_data <- insight::get_data(model, source = "frame", verbose = FALSE)
  data_grid <- .restore_ordered_factors(.restore_factor_levels(data_grid, model_data), model_data)
  predict_args <- list(model, newdata = data_grid, type = "response", se.fit = se)
  if (inherits(model, "mmclogit") && is.null(dots$conditional)) {
    predict_args$conditional <- !identical(type, "fixed")
  }
  if (se && !is.null(vcov)) {
    conditional <- isTRUE(predict_args$conditional) || isTRUE(dots$conditional)
    if (conditional && identical(model$method, "PQL")) {
      # these standard errors are not based on `vcov()`
      if (verbose) {
        insight::format_alert("The `vcov` argument is ignored for predictions with random effects.")
      }
    } else {
      # `predict()` calls `vcov()`, so we need a method that returns the requested matrix
      model$ggeffects_vcov <- .get_variance_covariance_matrix(model, vcov, vcov_args)
      class(model) <- c("ggeffects_vcov", class(model))
      predict_args[[1]] <- model
    }
  }
  do.call(stats::predict, c(predict_args, dots))
}

#' @export
vcov.ggeffects_vcov <- function(object, ...) {
  object$ggeffects_vcov
}


# confidence intervals for predicted probabilities, computed on the logit scale
# so that they stay between 0 and 1. By the delta method, the standard error of
# qlogis(p) is se / (p * (1 - p)), where se is the standard error of p.
.ci_logit_scale <- function(data_grid, predicted, se, tcrit) {
  se_logit <- se / (predicted * (1 - predicted))
  data_grid$conf.low <- stats::plogis(stats::qlogis(predicted) - tcrit * se_logit)
  data_grid$conf.high <- stats::plogis(stats::qlogis(predicted) + tcrit * se_logit)
  attr(data_grid, "std.error") <- se_logit
  data_grid
}
