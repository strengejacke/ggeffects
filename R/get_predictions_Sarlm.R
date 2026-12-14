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
  # Predictions are the linear predictor `X %*% beta` (the "trend" of
  # `spatialreg::predict.Sarlm()`). They exclude spatial spillover effects.
  # `lagsarlm()` models cannot be predicted for a prediction grid, because
  # `predict.Sarlm()` needs the observed response and spatial weights.
  mm <- stats::model.matrix(
    stats::delete.response(stats::terms(insight::find_formula(model, verbose = FALSE)$conditional)),
    data = data_grid
  )
  beta <- stats::coef(model)
  beta <- beta[colnames(mm)]
  data_grid$predicted <- as.vector(mm %*% beta)

  if (is.null(ci_level) || is.na(ci_level)) {
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  } else {
    vc <- as.matrix(stats::vcov(model))[colnames(mm), colnames(mm), drop = FALSE]
    se.fit <- sqrt(rowSums((mm %*% vc) * mm))
    crit <- stats::qnorm((1 + ci_level) / 2)
    data_grid$conf.low <- data_grid$predicted - crit * se.fit
    data_grid$conf.high <- data_grid$predicted + crit * se.fit
    attr(data_grid, "std.error") <- se.fit
  }

  data_grid
}
