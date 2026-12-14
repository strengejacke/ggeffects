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
  insight::check_if_installed("metafor", "to compute predictions for `rma` models")
  # registers the `predict()` methods of **metafor**
  loadNamespace("metafor")
  ci <- if (is.null(ci_level) || is.na(ci_level)) NULL else ci_level
  level <- 95
  if (!is.null(ci)) level <- 100 * ci

  # moderator matrix for the data grid, without the intercept
  newmods <- .rma_model_matrix(model, data_grid)
  prdat <- if (ncol(newmods) == 0L) {
    as.data.frame(stats::predict(model, level = level))
  } else {
    as.data.frame(stats::predict(
      model,
      newmods = newmods,
      level = level
    ))
  }

  # prediction intervals include the heterogeneity between studies
  use_pi <- identical(interval, "prediction")
  if (use_pi && !is.null(ci) && (is.null(prdat$pi.lb) || all(is.na(prdat$pi.lb))) && verbose) {
    insight::format_alert(
      "`predict()` returned no prediction intervals for this model.",
      "For `rma.mv` models with an `inner | outer` structure, `tau2.levels` or `gamma2.levels` is required."
    )
  }
  data_grid$predicted <- prdat$pred
  data_grid$std.error <- prdat$se
  data_grid$conf.low <- if (is.null(ci)) NA else if (use_pi) prdat$pi.lb else prdat$ci.lb
  data_grid$conf.high <- if (is.null(ci)) NA else if (use_pi) prdat$pi.ub else prdat$ci.ub

  attr(data_grid, "prediction.interval") <- use_pi
  data_grid
}


# `rma()` and `rma.mv()`: matrix of moderators (`newmods` in `predict()`)
.rma_model_matrix <- function(model, data_grid) {
  mods_formula <- model$formula.mods
  if (is.null(mods_formula)) {
    return(matrix(numeric(0), nrow = nrow(data_grid), ncol = 0))
  }
  # terms are built from the fitting data, so that data-dependent terms like
  # `poly()`, `scale()`, `ns()` or `bs()` use the attributes of the fitted model
  original <- as.data.frame(model$data)
  if (!is.null(model$not.na) && length(model$not.na) == nrow(original)) {
    original <- original[model$not.na, , drop = FALSE]
  }
  fit_frame <- stats::model.frame(mods_formula, data = original, na.action = stats::na.pass)
  tt <- stats::delete.response(stats::terms(fit_frame))
  grid_data <- as.data.frame(data_grid)
  # factor levels of the fitting data
  xlev <- stats::.getXlevels(tt, fit_frame)
  for (i in intersect(names(xlev), colnames(grid_data))) {
    grid_data[[i]] <- factor(as.character(grid_data[[i]]), levels = xlev[[i]])
  }
  mm <- stats::model.matrix(tt, stats::model.frame(tt, data = grid_data, na.action = stats::na.pass, xlev = xlev))
  mm[, colnames(mm) != "(Intercept)", drop = FALSE]
}
