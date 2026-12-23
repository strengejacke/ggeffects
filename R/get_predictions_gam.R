#' @export
get_predictions.gam <- function(model,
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
  se <- !is.null(ci_level) && !is.na(ci_level)

  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level))
    ci <- (1 + ci_level) / 2
  else
    ci <- 0.975

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  model <- .add_gam_levels(model)

  if (.is_zero_inflated_gam(model)) {
    return(.get_predictions_zero_inflated_gam(model, data_grid, type, tcrit, se, verbose, ...))
  }

  if (type %in% c("zero_inflated", "zero_inflated_random")) {
    type <- "fixed"
    insight::format_alert("Model has no zero-inflation part. Changing prediction-type to \"fixed\".")
  }

  # gam returns 1d-array, which are still arrays after "as.vector()". Thus, we
  # additionally want to convert them to numeric vectors.

  prdat <- .predict_gam(
    model,
    newdata = data_grid,
    type = "link",
    se.fit = se,
    ...
  )

  # location-scale models have one linear predictor for the mean and one for the
  # standard deviation
  if (identical(model$family$family, "gaulss")) {
    prdat <- if (se) lapply(prdat, function(i) i[, 1]) else prdat[, 1]
  }

  # did user request standard errors? if yes, compute CI
  if (se) {
    # copy predictions
    data_grid$predicted <- link_inverse(as.numeric(as.vector(prdat$fit)))

    # calculate CI
    data_grid$conf.low <- link_inverse(prdat$fit - tcrit * prdat$se.fit)
    data_grid$conf.high <- link_inverse(prdat$fit + tcrit * prdat$se.fit)

    # copy standard errors
    attr(data_grid, "std.error") <- prdat$se.fit

  } else {
    # copy predictions
    data_grid$predicted <- link_inverse(as.numeric(as.vector(prdat)))

    # no CI
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  }

  data_grid
}


# "gamlss" models also have class "gam", but no family object
.is_mgcv_gam <- function(model) {
  inherits(model, "gam") && inherits(model$family, "family")
}


# Families "ziplss" and "ziP" from package "mgcv"
.is_zero_inflated_gam <- function(model) {
  .is_mgcv_gam(model) && isTRUE(grepl("^(ziplss|Zero inflated Poisson)", model$family$family))
}


# Predictions of both families are not on the scale of the link function from "mgcv",
# which is always the identity link.
.link_zero_inflated_gam <- function(type) {
  if (!identical(type, "zi_prob")) {
    return(stats::make.link("log"))
  }
  # log-log link for the probability of zero counts, which is the complementary
  # log-log link for the probability of counts above zero with opposite sign
  list(
    linkfun = function(mu) -log(-log(mu)),
    linkinv = function(eta) exp(-exp(-eta))
  )
}


# For models with several formulas, `gam()` saves the levels of factors in a nested
# list, which `predict()` ignores. The levels are required to predict from character
# variables and from `factor()` in the formula.
.add_gam_levels <- function(model) {
  if (is.list(model$formula) && is.null(names(model$xlevels))) {
    factor_levels <- do.call(c, as.list(model$xlevels))
    model$xlevels <- factor_levels[!duplicated(names(factor_levels))]
  }
  model
}


# `predict()` warns about each factor that is not in all formulas of a gam-model
.muffle_factor_warnings <- function(expr, model) {
  if (!.is_mgcv_gam(model)) {
    return(expr)
  }
  factor_warnings <- gettextf("variable '%s' is not a factor", names(model$xlevels), domain = "R-stats")
  withCallingHandlers(expr, warning = function(w) {
    if (is.list(model$formula) && conditionMessage(w) %in% factor_warnings) {
      invokeRestart("muffleWarning")
    }
  })
}


.predict_gam <- function(model, ...) {
  .muffle_factor_warnings(stats::predict(model, ...), model)
}


# Coefficients of all linear predictors except the first one, which is the location
.other_gam_coefficients <- function(model) {
  if (.is_mgcv_gam(model) && isTRUE(model$family$family %in% c("gaulss", "ziplss"))) {
    setdiff(seq_along(model$coefficients), attr(model$formula, "lpi")[[1]])
  }
}


# "emmeans" (version 2.0.6 and earlier) adds up all linear predictors and all offsets of a
# gam-model. Set all linear predictors except the first one to zero, and remove the offsets
# of the other formulas. It also does not know that predictions of "ziP" are on the log-scale.
.prepare_gam_for_emmeans <- function(model) {
  if (!.is_mgcv_gam(model)) {
    return(model)
  }
  model <- .add_gam_levels(model)
  others <- .other_gam_coefficients(model)
  if (length(others)) {
    model$coefficients[others] <- 0
    model$Vp[others, ] <- 0
    model$Vp[, others] <- 0
    term_names <- function(i) as.character(attr(i, "variables"))[-1]
    location <- model$pterms[[1]]
    offsets <- which(term_names(model$terms) %in% term_names(location)[attr(location, "offset")])
    attr(model$terms, "offset") <- if (length(offsets)) offsets
  } else if (.is_zero_inflated_gam(model)) {
    model$family$link <- "log"
  }
  model
}


# The first linear predictor is the logarithm of the Poisson parameter. The second
# one is the complementary log-log of the probability of a count above zero. See
# `?mgcv::ziplss` and `?mgcv::ziP`.
.get_predictions_zero_inflated_gam <- function(model,
                                               data_grid,
                                               type,
                                               tcrit,
                                               se,
                                               verbose = TRUE,
                                               ...) {
  prdat <- .predict_gam(model, newdata = data_grid, type = "link", se.fit = TRUE, ...)
  eta <- as.matrix(prdat$fit)
  std_error <- as.matrix(prdat$se.fit)

  # in "ziP" models, the second predictor is a linear function of the first one
  is_zip <- ncol(eta) == 1
  if (is_zip) {
    theta <- model$family$getTheta(TRUE)
    eta <- cbind(eta, theta[1] + theta[2] * eta)
    std_error <- cbind(std_error, theta[2] * std_error)
  }

  if (type %in% c("zero_inflated", "zero_inflated_random")) {
    # probability of a count above zero, times mean of the zero-truncated Poisson
    lambda <- pmax(exp(eta[, 1]), .Machine$double.eps)
    truncated_mean <- lambda / -expm1(-lambda)
    predicted <- -expm1(-exp(eta[, 2])) * truncated_mean
    # delta method, with the derivatives for both linear predictors
    slopes <- cbind(
      predicted * (1 - truncated_mean * exp(-lambda)),
      truncated_mean * exp(eta[, 2] - exp(eta[, 2]))
    )
    mm <- .predict_gam(model, newdata = data_grid, type = "lpmatrix", ...)
    if (is_zip) {
      jacobian <- mm * (slopes[, 1] + theta[2] * slopes[, 2])
    } else {
      jacobian <- 0 * mm
      columns <- attr(mm, "lpi", exact = TRUE)
      for (i in 1:2) {
        jacobian[, columns[[i]]] <- jacobian[, columns[[i]]] + mm[, columns[[i]]] * slopes[, i]
      }
    }
    vcm <- stats::vcov(model, unconditional = isTRUE(list(...)$unconditional))
    std_error <- sqrt(rowSums((jacobian %*% vcm) * jacobian))
    conf_low <- pmax(predicted - tcrit * std_error, 0)
    conf_high <- predicted + tcrit * std_error
    attr(data_grid, "standard_error_scale") <- "response"
  } else {
    if (type == "zi_prob") {
      linear_predictor <- -eta[, 2]
      std_error <- std_error[, 2]
    } else {
      linear_predictor <- eta[, 1]
      std_error <- std_error[, 1]
    }
    link_inverse <- .link_zero_inflated_gam(type)$linkinv
    predicted <- link_inverse(linear_predictor)
    conf_low <- link_inverse(linear_predictor - tcrit * std_error)
    conf_high <- link_inverse(linear_predictor + tcrit * std_error)
    # `vcov()` does not include the estimated parameters theta
    if (se && type == "zi_prob" && is_zip && model$family$n.theta > 0) {
      se <- FALSE
      if (verbose) {
        insight::format_alert(
          "Confidence intervals for zero-inflation probabilities are not available for family `ziP()`."
        )
      }
    }
  }

  data_grid$predicted <- as.vector(predicted)
  if (se) {
    data_grid$conf.low <- as.vector(conf_low)
    data_grid$conf.high <- as.vector(conf_high)
    # copy standard errors
    attr(data_grid, "std.error") <- as.vector(std_error)
  } else {
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  }

  data_grid
}
