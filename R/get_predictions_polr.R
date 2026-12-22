#' @export
get_predictions.polr <- function(model,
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
  se <- (!is.null(ci_level) && !is.na(ci_level)) || !is.null(vcov)

  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level)) {
    ci <- (1 + ci_level) / 2
  } else {
    ci <- 0.975
  }

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  prdat <- stats::predict(
    model,
    newdata = data_grid,
    type = "probs",
    ...
  )

  # `predict()` returns a vector instead of a matrix for a single row
  if (is.null(dim(prdat))) {
    prdat <- t(prdat)
  }
  prdat <- as.data.frame(prdat)

  link_function <- switch(model$method,
    logistic = stats::qlogis,
    probit = stats::qnorm,
    cloglog = function(p) log(-log1p(-p)),
    loglog = function(p) -log(-log(p)),
    cauchit = stats::qcauchy
  )

  se.fit <- NULL
  if (se) {
    se.fit <- .safe(.standard_error_polr(model, data_grid, prdat, link_function, vcov, vcov_args))
    if (is.null(se.fit) && verbose) {
      insight::format_alert("Could not compute variance-covariance matrix of predictions. No confidence intervals are returned.") # nolint
    }
  }

  # bind predictions to model frame
  data_grid <- cbind(prdat, data_grid)

  # for proportional ordinal logistic regression (see MASS::polr),
  # we have predicted values for each response category. Hence,
  # gather columns

  data_grid <- .gather(data_grid, names_to = "response.level", values_to = "predicted", colnames(prdat))

  if (is.null(se.fit)) {
    # no CI
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  } else {
    # CI
    link_predicted <- link_function(data_grid$predicted)
    data_grid$conf.low <- link_inverse(link_predicted - tcrit * se.fit)
    data_grid$conf.high <- link_inverse(link_predicted + tcrit * se.fit)

    # probabilities of zero or one have no finite value on the link-scale
    is_certain <- data_grid$predicted %in% c(0, 1)
    data_grid$conf.low[is_certain] <- data_grid$predicted[is_certain]
    data_grid$conf.high[is_certain] <- data_grid$predicted[is_certain]

    # copy standard errors, and sort rows by focal terms
    data_grid$std.error <- se.fit
    if (!is.null(terms)) {
      data_grid <- data_grid[do.call(order, unname(data_grid[.clean_terms(terms)])), ]
    }
    attr(data_grid, "prediction.interval") <- FALSE
  }

  data_grid
}


# Standard errors of the predicted probabilities on the link-scale, based on the delta
# method. Probabilities depend on the coefficients and on the thresholds:
# P(y = k) = F(threshold[k] - eta) - F(threshold[k - 1] - eta)
.standard_error_polr <- function(model, data_grid, prdat, link_function, vcov = NULL, vcov_args = NULL) {
  density_function <- switch(model$method,
    logistic = stats::dlogis,
    probit = stats::dnorm,
    cloglog = function(x) exp(x - exp(x)),
    loglog = function(x) exp(-x - exp(-x)),
    cauchit = stats::dcauchy
  )

  # model matrix, see `MASS:::predict.polr()`
  model_terms <- stats::delete.response(stats::terms(model))
  model_frame <- stats::model.frame(model_terms, data_grid, na.action = stats::na.pass, xlev = model$xlevels)
  mm <- stats::model.matrix(model_terms, model_frame, contrasts.arg = model$contrasts)
  mm <- mm[, names(model$coefficients), drop = FALSE]
  eta <- drop(mm %*% model$coefficients)

  # variance-covariance matrix of coefficients and thresholds. Names of variables
  # with special characters do not always have backticks
  vcm <- .get_variance_covariance_matrix(model, vcov, vcov_args)
  dimnames(vcm) <- lapply(dimnames(vcm), insight::text_remove_backticks)
  params <- insight::text_remove_backticks(names(c(model$coefficients, model$zeta)))
  vcm <- vcm[params, params]

  # density at the thresholds. The first and last level have only one threshold
  dens <- cbind(0, density_function(outer(-eta, model$zeta, "+")), 0)
  thresholds <- seq_along(model$zeta)

  se <- lapply(seq_along(model$lev), function(k) {
    gradient <- cbind(
      (dens[, k] - dens[, k + 1]) * mm,
      outer(dens[, k + 1], thresholds == k) - outer(dens[, k], thresholds == k - 1)
    )
    sqrt(rowSums((gradient %*% vcm) * gradient)) / density_function(link_function(prdat[[k]]))
  })
  unlist(se, use.names = FALSE)
}
