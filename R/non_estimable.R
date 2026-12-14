# Finds rows of `data_grid` for which the linear predictor of a rank-deficient
# model is not estimable. This happens for cells without observations in
# designs where some coefficients are `NA`: the prediction would extrapolate
# from the remaining coefficients. Returns `NULL` if the check does not apply.
.non_estimable_rows <- function(model, data_grid) {
  if (!inherits(model, "lm") || !anyNA(stats::coef(model))) {
    return(NULL)
  }
  model_terms <- stats::delete.response(stats::terms(model))
  model_x <- tryCatch(
    {
      mf <- stats::model.frame(
        model_terms,
        data_grid,
        xlev = model$xlevels,
        na.action = stats::na.pass
      )
      stats::model.matrix(model_terms, mf, contrasts.arg = model$contrasts)
    },
    error = function(e) NULL
  )
  if (is.null(model_x) || nrow(model_x) != nrow(data_grid)) {
    return(NULL)
  }
  nbasis <- estimability::nonest.basis(model)
  !estimability::is.estble(model_x, nbasis)
}


# Applies the `non_estimable` argument of `ggpredict()` to the predictions
.handle_non_estimable <- function(model, prediction_data, data_grid, non_estimable, verbose = TRUE) {
  if (non_estimable == "keep") {
    return(prediction_data)
  }
  if (!inherits(model, "lm")) {
    if (verbose) {
      insight::format_alert(sprintf(
        "`non_estimable = \"%s\"` is only supported for models of class `lm` and `glm`, and was ignored.",
        non_estimable
      ))
    }
    return(prediction_data)
  }
  if (nrow(prediction_data) != nrow(data_grid)) {
    return(prediction_data)
  }
  rows <- .non_estimable_rows(model, data_grid)
  if (is.null(rows) || !any(rows)) {
    return(prediction_data)
  }
  if (verbose) {
    insight::format_alert(sprintf(
      "%i prediction(s) are non-estimable because of `NA` coefficients (cells without data) and were %s.",
      sum(rows),
      if (non_estimable == "na") "set to `NA`" else "dropped"
    ))
  }
  std_error <- attr(prediction_data, "std.error", exact = TRUE)
  if (non_estimable == "drop") {
    prediction_data <- prediction_data[!rows, , drop = FALSE]
    if (!is.null(std_error) && length(std_error) == length(rows)) {
      attr(prediction_data, "std.error") <- std_error[!rows]
    }
  } else {
    cols <- intersect(c("predicted", "conf.low", "conf.high"), names(prediction_data))
    prediction_data[rows, cols] <- NA_real_
    if (!is.null(std_error) && length(std_error) == length(rows)) {
      std_error[rows] <- NA_real_
      attr(prediction_data, "std.error") <- std_error
    }
  }
  prediction_data
}
