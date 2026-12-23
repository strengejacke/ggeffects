# Adds confidence intervals to the predictions, which are based on quantiles of simulated
# expected values. "sims" has one row for each prediction. The intervals are centered at
# the predictions.
.add_simulated_intervals <- function(prediction_data, predicted, sims, ci) {
  conf_limits <- apply(sims, 1, stats::quantile, probs = c(1 - ci, ci), na.rm = TRUE)
  half_width <- (conf_limits[2, ] - conf_limits[1, ]) / 2

  prediction_data$predicted <- as.vector(predicted)
  prediction_data$conf.low <- prediction_data$predicted - half_width
  prediction_data$conf.high <- prediction_data$predicted + half_width
  # limits of counts can not be negative, limits of proportions can not exceed one
  if (all(sims >= 0, na.rm = TRUE)) {
    prediction_data$conf.low <- pmax(prediction_data$conf.low, 0)
  }
  if (all(sims <= 1, na.rm = TRUE)) {
    prediction_data$conf.high <- pmin(prediction_data$conf.high, 1)
  }
  # Standard errors are based on the same quantiles as the confidence intervals. The standard
  # deviation depends on a few extreme draws, e.g. when a level has no excess zeros and its
  # zero-inflation coefficient has a very large standard error.
  prediction_data$std.error <- half_width / stats::qnorm(ci)

  prediction_data
}


# Prediction intervals combine the uncertainty of the expected value and of the residuals, on
# the scale of the linear predictor
.add_residual_variance <- function(prediction_data, model, tcrit) {
  # the link of hurdle.lognormal() is "identity", but its residuals are on the log scale
  log_residuals <- inherits(model, "MixMod") && identical(model$family$family, "hurdle log-normal")
  residual_variance <- if (log_residuals) exp(model$phis)^2 else .get_residual_variance(model)
  if (is.null(residual_variance)) {
    return(prediction_data)
  }
  link <- insight::link_function(model)
  link_inverse <- insight::link_inverse(model)
  # Limits can be outside the range of these links, and the inverse link is decreasing. The
  # residual standard deviation of Gamma models is the coefficient of variation, which
  # approximates the standard deviation of the logarithm of the response.
  link_name <- insight::model_info(model, verbose = FALSE)$link_function
  if (log_residuals || isTRUE(link_name %in% c("inverse", "sqrt", "1/mu^2"))) {
    link <- function(x) log(pmax(x, 0))
    link_inverse <- exp
  }

  # The distances between the prediction and its confidence limits differ for the lower and the
  # upper limit, especially if the lower limit is zero. A linear approximation based on the
  # standard error would not cover this.
  eta <- link(prediction_data$predicted)
  distance_low <- eta - link(prediction_data$conf.low)
  distance_high <- link(prediction_data$conf.high) - eta
  prediction_data$conf.low <- link_inverse(eta - sqrt(distance_low^2 + tcrit^2 * residual_variance))
  prediction_data$conf.high <- link_inverse(eta + sqrt(distance_high^2 + tcrit^2 * residual_variance))

  # all standard errors of zero-inflated predictions are on the response scale
  h <- 1e-6 * pmax(1, abs(eta))
  slope <- (link_inverse(eta + h) - link_inverse(eta - h)) / (2 * h)
  prediction_data$std.error <- sqrt(prediction_data$std.error^2 + slope^2 * residual_variance)

  prediction_data
}


# Simulated expected values, with one row for each row of `newdata`. Since the zero
# inflation and the conditional model are working in "opposite directions", confidence
# intervals can not be derived directly from the "predict()"-function. Thus, confidence
# intervals for type = "zero_inflated" are based on quantiles of simulated draws from a
# multivariate normal distribution (see also _Brooks et al. 2017, pp.391-392_ for details).
.simulate_zi_predictions <- function(model, newdata, nsim = 1000, vcov = NULL, vcov_args = NULL) {
  if (!inherits(model, c("glmmTMB", "MixMod"))) {
    # Warnings are no failures. They can come from the function in `vcov`, or from `coef()`
    # for "pscl" models, which uses a deprecated argument in R 4.7.
    return(tryCatch(
      .simulate_predictions_pscl(model, newdata, nsim, vcov, vcov_args),
      error = function(x) x
    ))
  }
  tryCatch(
    .simulate_predictions_zi_mixed(model, newdata, nsim),
    error = function(x) x,
    warning = function(x) x
  )
}


.simulate_predictions_zi_mixed <- function(model, newdata, nsim) {
  if (inherits(model, "MixMod")) {
    model_terms <- list(cond = model$Terms$termsX, zi = model$Terms$termsX_zi)
    model_frames <- list(cond = model$model_frames$mfX, zi = model$model_frames$mfX_zi)
    model_contrasts <- list()
    params <- list(cond = model$coefficients, zi = model$gammas)
  } else {
    model_terms <- lapply(model$modelInfo$terms, function(i) i$fixed)
    model_frames <- list(cond = stats::model.frame(model), zi = stats::model.frame(model))
    model_contrasts <- lapply(c(cond = "cond", zi = "zi"), function(i) {
      attr(stats::model.matrix(model, component = i), "contrasts")
    })
    params <- lme4::fixef(model)
  }

  # factors that are held constant (e.g. via `condition`) have only one
  # level in the data grid, which breaks `model.matrix()`. Character
  # predictors keep their order of appearance in the data grid, which gives
  # columns that do not match the coefficients. Ordered factors must keep their
  # (polynomial) contrasts. Restore the model's levels.
  model_data <- insight::get_data(model, source = "frame", verbose = FALSE)
  newdata <- .restore_ordered_factors(.restore_factor_levels(newdata, model_data), model_data)

  simulate_linear_predictor <- function(part, component) {
    # Terms of the fitted model store the data-derived parts of terms like `ns()`,
    # `bs()`, `poly()` or `scale()`. `bs()` warns for values beyond the boundary knots
    # of the fitted model, which `predict()` already reports for the same data grid.
    # Terms like `factor(x)` need the levels of the model frame.
    part_terms <- stats::delete.response(model_terms[[part]])
    mf <- suppressWarnings(stats::model.frame(
      part_terms,
      newdata,
      na.action = stats::na.pass,
      xlev = stats::.getXlevels(part_terms, model_frames[[part]])
    ))
    mm <- stats::model.matrix(part_terms, mf, contrasts.arg = model_contrasts[[part]])
    if (anyNA(mm)) {
      insight::format_error("The model matrix for the data grid contains missing values.")
    }
    # columns without coefficient, if the model matrix is rank deficient
    estimates <- params[[part]][!is.na(params[[part]])]
    vcm <- insight::get_varcov(model, component = component, verbose = FALSE)
    draws <- .mvrnorm(n = nsim, mu = estimates, Sigma = vcm)
    offset <- stats::model.offset(mf)
    if (is.null(offset)) offset <- 0
    mm[, names(estimates), drop = FALSE] %*% t(draws) + offset
  }

  conditional <- simulate_linear_predictor("cond", "conditional")
  .zi_expected_value(model, conditional, simulate_linear_predictor("zi", "zero_inflated"))
}


# Expected value from the linear predictors of both parts of a mixed model
.zi_expected_value <- function(model, conditional, zero_inflation) {
  mu <- insight::link_inverse(model)(conditional)
  # the conditional part refers to the logarithm of the response
  if (inherits(model, "MixMod") && identical(model$family$family, "hurdle log-normal")) {
    mu <- exp(mu + 0.5 * exp(model$phis)^2)
  }
  mu * (1 - stats::plogis(zero_inflation))
}


# Both parts of "pscl" models are drawn from one distribution
.simulate_predictions_pscl <- function(model, newdata, nsim, vcov = NULL, vcov_args = NULL) {
  params <- .pscl_parameters(model, vcov, vcov_args)
  draws <- .mvrnorm(nsim, mu = params$estimates, Sigma = params$vcov)
  sims <- apply(draws, 1, function(i) .predict_pscl(model, newdata, i, type = "response"))
  matrix(sims, nrow = nrow(newdata))
}


# Coefficients of both parts of "pscl" models and their covariance matrix. Predictions of
# negative binomial hurdle models also depend on theta, which is not part of `vcov()`. So
# log(theta) is added to the parameters, unless another covariance matrix is requested.
.pscl_parameters <- function(model, vcov = NULL, vcov_args = NULL) {
  estimates <- stats::coef(model)
  if (!is.null(vcov) || !inherits(model, "hurdle") || is.null(model$theta)) {
    vcm <- .get_variance_covariance_matrix(model, vcov, vcov_args, component = "all")
    return(list(estimates = estimates, vcov = vcm[names(estimates), names(estimates)]))
  }

  # each part has its coefficients, followed by log(theta)
  model_parts <- lapply(c("count", "zero"), function(i) {
    c(
      names(estimates)[startsWith(names(estimates), paste0(i, "_"))],
      if (i %in% names(model$theta)) paste0("theta_", i)
    )
  })
  if (model$separate) {
    hessians <- lapply(model$optim, function(i) i$hessian)
  } else {
    model_parts <- list(unlist(model_parts))
    hessians <- list(model$optim$hessian)
  }
  log_theta <- log(model$theta)
  names(log_theta) <- paste0("theta_", names(model$theta))
  estimates <- c(estimates, log_theta)

  vcm <- matrix(0, length(estimates), length(estimates), dimnames = list(names(estimates), names(estimates)))
  for (i in seq_along(model_parts)) {
    vcm[model_parts[[i]], model_parts[[i]]] <- solve(-hessians[[i]])
  }
  list(estimates = estimates, vcov = vcm)
}


# Predictions of "pscl" models for other parameters than the estimated ones. `predict()`
# considers the link functions, offsets, distributions of hurdle models, and the basis of
# terms like `poly()`.
.predict_pscl <- function(model, newdata, params, type) {
  is_theta <- startsWith(names(params), "theta_")
  model$coefficients <- utils::relist(params[!is_theta], model$coefficients)
  model$theta[sub("^theta_", "", names(params)[is_theta])] <- exp(params[is_theta])
  as.vector(suppressWarnings(stats::predict(model, newdata = newdata, type = type)))
}


# Levels of the model data for the factors in the data grid. Models drop unused levels.
.restore_factor_levels <- function(newdata, model_frame) {
  for (i in intersect(colnames(newdata), colnames(model_frame))) {
    # `model.matrix()` converts character vectors into factors
    if (is.factor(model_frame[[i]]) || is.character(model_frame[[i]])) {
      model_levels <- levels(droplevels(as.factor(model_frame[[i]])))
      grid_levels <- levels(as.factor(newdata[[i]]))
      # restore if levels are missing or in a different order than in the model
      if (all(grid_levels %in% model_levels) && !identical(grid_levels, model_levels)) {
        newdata[[i]] <- factor(
          as.character(newdata[[i]]),
          levels = model_levels,
          ordered = is.ordered(model_frame[[i]])
        )
      }
    }
  }
  newdata
}


.restore_ordered_factors <- function(newdata, model_frame) {
  for (i in intersect(colnames(newdata), colnames(model_frame))) {
    if (is.ordered(model_frame[[i]]) && !is.ordered(newdata[[i]])) {
      newdata[[i]] <- factor(
        as.character(newdata[[i]]),
        levels = levels(droplevels(model_frame[[i]])),
        ordered = TRUE
      )
    }
  }
  newdata
}


.get_zeroinfl_gam_predictions <- function(model, newdata, nsim = 1000) {
  tryCatch(
    {
      mm <- stats::model.matrix(model, data = newdata)

      linpred <- attr(mm, "lpi", exact = TRUE)
      cond <- linpred[[1]]
      zi <- linpred[[2]]

      x.cond <- mm[, cond]
      x.zi <- mm[, zi]

      beta.cond <- stats::coef(model)[cond]
      beta.zi <- stats::coef(model)[zi]

      varcov.cond <- stats::vcov(model)[cond, cond]
      varcov.zi <- stats::vcov(model)[zi, zi]

      psim.cond <- .mvrnorm(nsim, mu = beta.cond, Sigma = varcov.cond)
      pred.cond <- x.cond %*% t(psim.cond)

      psim.zi <- .mvrnorm(nsim, mu = beta.zi, Sigma = varcov.zi)
      pred.zi <- x.zi %*% t(psim.zi)

      list(cond = pred.cond, zi = pred.zi)
    },
    error = function(x) x,
    warning = function(x) NULL,
    finally = function(x) NULL
  )
}
