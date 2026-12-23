#' @export
get_predictions.clm2 <- function(model,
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
  # `predict()` returns the probability of the response level in each row. Thus, we
  # need one row for each combination of the data grid and the response levels
  model_data <- insight::get_data(model, source = "frame", verbose = FALSE)
  model_data <- .restore_model_factors(model_data, c(model$location, model$scale))
  response <- insight::find_response(model)
  response_levels <- sort(unique(model_data[[response]]))
  data_grid <- do.call(rbind, lapply(seq_along(response_levels), function(i) {
    data_grid[[response]] <- response_levels[i]
    data_grid
  }))

  # factors need all levels of the model data
  newdata <- .restore_factor_levels(data_grid, model_data, restore_contrasts = TRUE)
  newdata <- .restore_ordered_factors(newdata, model_data)
  prdat <- stats::predict(model, newdata = .append_factor_levels(newdata))
  data_grid$predicted <- prdat[seq_len(nrow(data_grid))]

  colnames(data_grid)[colnames(data_grid) == response] <- "response.level"

  # No CI
  data_grid$conf.low <- NA
  data_grid$conf.high <- NA

  data_grid
}
