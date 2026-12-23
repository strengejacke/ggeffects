.ggemmeans_add_confint <- function(model, tmp, ci_level, pmode = NULL, interval = NULL) {
  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level)) {
    ci <- (1 + ci_level) / 2
  } else {
    ci <- 0.975
  }

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  fitfram <- suppressWarnings(
    .var_rename(
      as.data.frame(stats::confint(tmp, level = ci_level)),
      SE = "std.error",
      emmean = "predicted",
      lower.CL = "conf.low",
      upper.CL = "conf.high",
      prob = "predicted",
      asymp.LCL = "conf.low",
      asymp.UCL = "conf.high",
      lower.HPD = "conf.low",
      upper.HPD = "conf.high"
    )
  )
  # name of the estimates for some models with transformed response
  if (!"predicted" %in% colnames(fitfram)) {
    fitfram <- .var_rename(fitfram, response = "predicted")
  }

  # emmeans only returns probabilities for these models from package "rms"
  if (inherits(model, "rms") && !inherits(model, c("lrm", "orm"))) {
    pmode <- "link"
  }
  # emmeans returns standard errors on the scale of the predictions
  response_scale <- isTRUE(pmode %in% c("response", "prob", "count", "prob0"))
  # probabilities of single response levels or of zero counts
  is_probability <- isTRUE(pmode %in% c("prob", "prob0"))
  if (!response_scale) {
    lf <- li <- identity
  } else if (is_probability) {
    lf <- stats::qlogis
    li <- stats::plogis
  } else {
    lf <- insight::link_function(model)
    li <- insight::link_inverse(model)
  }

  # there are no prediction intervals for these probabilities, and for hazard ratios
  prediction_interval <- identical(interval, "prediction") && !is_probability && !inherits(model, "coxph")
  has_ci <- !is.null(ci_level) && !is.na(ci_level)
  if (prediction_interval || (has_ci && inherits(model, "multinom"))) {
    # compute intervals on the link-scale
    std_error <- fitfram$std.error
    if (response_scale) {
      std_error <- .link_scale_std_error(std_error, fitfram$predicted, lf, li)
    }
    if (prediction_interval) {
      # residual variance refers to the link-scale
      std_error <- sqrt(std_error^2 + .get_residual_variance(model))
      fitfram$std.error <- std_error
      response_scale <- FALSE
    }
    if (has_ci) {
      fitfram$conf.low <- li(lf(fitfram$predicted) - tcrit * std_error)
      fitfram$conf.high <- li(lf(fitfram$predicted) + tcrit * std_error)
    }
  }

  attr(fitfram, "standard_error_scale") <- if (response_scale) "response" else "link"
  fitfram
}
