#' @export
get_predictions.clmm <- function(model,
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
                                 response_levels = c("index", "label", "all"),
                                 ...) {
  response_levels <- match.arg(response_levels)
  insight::check_if_installed("emmeans", "to compute estimated marginal means for clmm-models")

  values.at <- .data_grid(
    model = model,
    model_frame = insight::get_data(model, source = "frame", verbose = FALSE),
    terms = terms,
    typical = typical,
    condition = condition,
    show_pretty_message = FALSE,
    emmeans_only = TRUE
  )

  # no predicted values at random terms allowed
  re.terms <- insight::find_random(model, split_nested = TRUE, flatten = TRUE)
  fe.terms <- insight::find_predictors(model, flatten = TRUE, verbose = FALSE)

  if (any(re.terms %in% names(values.at)) && !any(re.terms %in% fe.terms)) {
    insight::format_alert(
      "Predicted values can't be computed for levels of random effects from 'clmm' models.",
      sprintf(
        "Please remove following variables from 'terms': %s",
        toString(re.terms[which(re.terms %in% names(values.at))])
      )
    )
    return(NULL)
  }

  emmpred <- emmeans::emmeans(
    object = model,
    spec = c(insight::find_response(model, combine = FALSE), .clean_terms(terms)),
    at = values.at,
    mode = "prob"
  )
  data_grid <- as.data.frame(stats::confint(emmpred, level = ci_level))
  data_grid <- .var_rename(
    data_grid,
    prob = "predicted",
    SE = "std.error",
    asymp.LCL = "conf.low",
    asymp.UCL = "conf.high"
  )

  colnames(data_grid)[1] <- "response.level"
  data_grid <- .ordinal_response_levels(model, data_grid, response_levels)

  # copy standard errors
  attr(data_grid, "std.error") <- data_grid$std.error

  data_grid
}


# `clm()` and `clmm()` drop unused response levels. The predictions label the
# remaining levels with their positions. "label" uses the level names, "all" also returns the
# dropped levels with predicted probability 0 and no standard error or interval.
.ordinal_response_levels <- function(model, data_grid, response_levels) {
  fitted_levels <- model$y.levels
  if (response_levels == "index" || is.null(fitted_levels)) {
    return(data_grid)
  }
  position <- suppressWarnings(as.integer(as.character(data_grid$response.level)))
  if (anyNA(position)) {
    return(data_grid)
  }
  data_grid$response.level <- fitted_levels[position]
  if (response_levels == "all") {
    all_levels <- levels(insight::get_response(model, verbose = FALSE))
    dropped <- setdiff(all_levels, fitted_levels)
    if (length(dropped) > 0L) {
      template <- data_grid[data_grid$response.level == fitted_levels[1], , drop = FALSE]
      zero_rows <- lapply(dropped, function(i) {
        template$response.level <- i
        template$predicted <- 0
        if ("std.error" %in% colnames(template)) template$std.error <- NA_real_
        # probabilities of dropped levels are not estimable, so no interval
        template$conf.low <- NA_real_
        template$conf.high <- NA_real_
        template
      })
      data_grid <- do.call(rbind, c(list(data_grid), zero_rows))
    }
    data_grid$response.level <- factor(data_grid$response.level, levels = all_levels)
    data_grid <- data_grid[order(data_grid$response.level), , drop = FALSE]
    rownames(data_grid) <- NULL
  } else {
    data_grid$response.level <- factor(data_grid$response.level, levels = fitted_levels)
  }
  data_grid
}
