#' @export
get_predictions.rma <- function(model,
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
  # prediction intervals include the heterogeneity between studies
  predict_type <- if (identical(interval, "prediction")) "prediction" else "expectation"
  ci <- if (is.null(ci_level) || is.na(ci_level)) NULL else ci_level

  prdat <- as.data.frame(insight::get_predicted(
    model,
    data = data_grid,
    predict = predict_type,
    ci = ci,
    verbose = FALSE,
    ...
  ))

  data_grid$predicted <- prdat$Predicted
  data_grid$std.error <- prdat$SE
  data_grid$conf.low <- if (is.null(ci)) NA else prdat$CI_low
  data_grid$conf.high <- if (is.null(ci)) NA else prdat$CI_high

  attr(data_grid, "prediction.interval") <- identical(interval, "prediction")
  data_grid
}
