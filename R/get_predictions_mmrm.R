#' @export
get_predictions.mmrm <- function(model,
                                 data_grid = NULL,
                                 ci_level = 0.95,
                                 interval = "confidence",
                                 ...) {
  if (identical(interval, "prediction")) {
    return(NextMethod())
  }

  data_grid$predicted <- unname(stats::predict(model, newdata = data_grid))
  data_grid$conf.low <- data_grid$conf.high <- NA_real_
  if (is.null(ci_level) || is.na(ci_level)) {
    return(data_grid)
  }

  coefficients <- names(stats::coef(model, complete = FALSE))
  design <- stats::model.matrix(model, data = data_grid, use_response = FALSE)
  design <- design[match(rownames(data_grid), rownames(design)), coefficients, drop = FALSE]
  rows <- which(stats::complete.cases(design))
  zero <- rows[rowSums(design[rows, , drop = FALSE] != 0) == 0]

  # Each grid row defines a contrast with its own degrees of freedom.
  se <- rep(NA_real_, nrow(data_grid))
  df <- se
  se[zero] <- 0
  for (row in setdiff(rows, zero)) {
    contrast <- mmrm::df_1d(model, design[row, ])
    se[row] <- contrast$se
    df[row] <- contrast$df
  }

  half_width <- stats::qt((1 + ci_level) / 2, df = df) * se
  half_width[zero] <- 0
  data_grid$conf.low <- data_grid$predicted - half_width
  data_grid$conf.high <- data_grid$predicted + half_width
  attr(data_grid, "std.error") <- se
  data_grid
}
