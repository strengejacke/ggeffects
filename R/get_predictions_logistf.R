#' @export
get_predictions.logistf <- function(model,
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

  # `predict()` fails if a factor that is held constant has only one level, and it
  # uses the wrong contrasts if ordered factors are not ordered in the data grid
  model_data <- .restore_as_factor(.get_model_data(model), model$model)

  prdat <- stats::predict(
    model,
    newdata = .restore_ordered_factors(.restore_factor_levels(data_grid, model_data), model_data),
    type = "link",
    se.fit = se,
    ...
  )

  # compute ci, two-ways
  if (!is.null(ci_level) && !is.na(ci_level)) {
    ci <- (1 + ci_level) / 2
  } else {
    ci <- 0.975
  }

  # get predicted values, on link-scale
  data_grid$predicted <- if (se) prdat$fit else as.vector(prdat)

  # did user request standard errors? if yes, compute CI
  if (se) {
    tcrit <- stats::qnorm(ci)
    data_grid$conf.low <- link_inverse(data_grid$predicted - tcrit * prdat$se.fit)
    data_grid$conf.high <- link_inverse(data_grid$predicted + tcrit * prdat$se.fit)
    # copy standard errors
    attr(data_grid, "std.error") <- prdat$se.fit
  } else {
    # No CI
    data_grid$conf.low <- NA
    data_grid$conf.high <- NA
  }

  # transform predicted values
  data_grid$predicted <- link_inverse(data_grid$predicted)

  data_grid
}

#' @export
get_predictions.flic <- get_predictions.logistf

#' @export
get_predictions.flac <- get_predictions.logistf
