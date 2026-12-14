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
  ci <- if (is.null(ci_level) || is.na(ci_level)) NULL else ci_level

  # moderator matrix for the data grid, without the intercept
  newmods <- .rma_model_matrix(model, data_grid)
  prdat <- if (ncol(newmods) == 0L) {
    as.data.frame(metafor::predict.rma(model, level = (if (is.null(ci)) 0.95 else ci) * 100))
  } else {
    as.data.frame(metafor::predict.rma(
      model,
      newmods = newmods,
      level = (if (is.null(ci)) 0.95 else ci) * 100
    ))
  }

  # prediction intervals include the heterogeneity between studies
  use_pi <- identical(interval, "prediction")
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
  # use the factor levels of the original data
  original <- model$data
  grid <- as.data.frame(data_grid)
  for (i in intersect(colnames(grid), colnames(original))) {
    if (is.factor(original[[i]]) || is.character(original[[i]])) {
      grid[[i]] <- factor(as.character(grid[[i]]), levels = levels(as.factor(original[[i]])))
    }
  }
  # `model.matrix()` needs a (dummy) response only for formulas with one
  mm <- stats::model.matrix(mods_formula, data = stats::model.frame(mods_formula, data = grid, na.action = stats::na.pass))
  mm[, colnames(mm) != "(Intercept)", drop = FALSE]
}
