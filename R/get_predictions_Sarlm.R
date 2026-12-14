#' @export
get_predictions.Sarlm <- function(model,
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
                                  link_inverse = NULL,
                                  model_info = NULL,
                                  verbose = TRUE,
                                  ...) {
  # The prediction grid applies one covariate profile to all spatial units.
  # With row-standardised weights `W`, `W x = x` for such a profile, so the
  # expected response of the reduced form
  #   y = (I - rho W)^-1 (X beta + W X theta) + error
  # is `x'(beta + theta) / (1 - rho)`. `rho` is zero for error models, `theta`
  # is zero unless the model is a Durbin model.
  mm <- stats::model.matrix(
    stats::delete.response(stats::terms(insight::find_formula(model, verbose = FALSE)$conditional)),
    data = data_grid
  )
  coefs <- stats::coef(model)
  rho <- if (is.null(model[["rho"]])) 0 else unname(model[["rho"]])
  is_durbin <- any(startsWith(names(coefs), "lag."))

  if ((rho != 0 || is_durbin) && !identical(.sarlm_weights_style(model), "W")) {
    insight::format_error(
      paste(
        "Predictions for `Sarlm` models with a spatial lag of the response or lagged predictors",
        "require row-standardised spatial weights (`style = \"W\"`)."
      )
    )
  }

  # design matrix over all coefficients: `lag.<x>` uses the column of `<x>`,
  # `rho` and `lambda` get zeros
  x_all <- matrix(0, nrow = nrow(mm), ncol = length(coefs), dimnames = list(NULL, names(coefs)))
  for (i in names(coefs)) {
    base_name <- sub("^lag\\.", "", i)
    if (i %in% colnames(mm)) {
      x_all[, i] <- mm[, i]
    } else if (startsWith(i, "lag.") && base_name %in% colnames(mm)) {
      x_all[, i] <- mm[, base_name]
    }
  }
  eta <- as.vector(x_all %*% coefs)
  data_grid$predicted <- eta / (1 - rho)

  if (is.null(ci_level) || is.na(ci_level)) {
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  } else {
    # delta method: gradient is x / (1 - rho) for the coefficients and
    # eta / (1 - rho)^2 for rho
    grad <- x_all / (1 - rho)
    if ("rho" %in% colnames(grad)) {
      grad[, "rho"] <- eta / (1 - rho)^2
    }
    vc <- as.matrix(stats::vcov(model))[colnames(grad), colnames(grad), drop = FALSE]
    se.fit <- sqrt(rowSums((grad %*% vc) * grad))
    crit <- stats::qnorm((1 + ci_level) / 2)
    data_grid$conf.low <- data_grid$predicted - crit * se.fit
    data_grid$conf.high <- data_grid$predicted + crit * se.fit
    attr(data_grid, "std.error") <- se.fit
  }

  data_grid
}

.sarlm_weights_style <- function(model) {
  if (!is.null(model$listw_style)) {
    return(model$listw_style)
  }
  # error models do not store the weights style, so evaluate the `listw`
  # argument of the original call in the calling frames
  for (env in c(rev(sys.frames()), list(globalenv()))) {
    listw <- tryCatch(eval(model$call$listw, envir = env), error = function(e) NULL)
    if (inherits(listw, "listw")) {
      return(listw$style)
    }
  }
  NULL
}
