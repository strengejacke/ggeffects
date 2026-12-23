.ggemmeans_zi_predictions <- function(model,
                                      preds,
                                      ci_level,
                                      interval,
                                      nsim = 1000) {
  # predictions are based on the marginal means of the linear predictors
  predicted <- .zi_expected_value(
    model,
    preds$conditional$emmean,
    preds$zero_inflated$emmean
  )

  # no confidence intervals requested
  if (is.null(ci_level) || is.na(ci_level)) {
    return(cbind(preds$focal_terms, predicted = predicted, conf.low = NA, conf.high = NA))
  }
  ci <- (1 + ci_level) / 2

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  # Since the zero inflation and the conditional model are working in "opposite
  # directions", confidence intervals are based on quantiles of simulated draws from a
  # multivariate normal distribution (see also _Brooks et al. 2017, pp.391-392_ for details).
  sims <- lapply(preds[c("conditional", "zero_inflated")], function(part) {
    draws <- .mvrnorm(nsim, mu = numeric(ncol(part$linfct)), Sigma = part$V)
    part$emmean + part$linfct %*% t(draws)
  })
  sims <- .zi_expected_value(model, sims$conditional, sims$zero_inflated)
  prediction_data <- .add_simulated_intervals(preds$focal_terms, predicted, sims, ci)

  if (identical(interval, "prediction")) {
    prediction_data <- .add_residual_variance(prediction_data, model, tcrit)
  }

  prediction_data
}
