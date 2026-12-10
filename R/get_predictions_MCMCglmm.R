#' @export
get_predictions.MCMCglmm <- function(model,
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
  if (!(interval %in% c("confidence", "prediction"))) {
    interval <- "confidence"
  }

  # `predict.MCMCglmm()` refits the model with `MCMCglmm()`, which sets
  # `options(na.action = "na.pass")` and only restores the old value if the
  # refit succeeds. Restore the user's option in any case.
  na_action <- getOption("na.action")
  on.exit(options(na.action = na_action), add = TRUE)

  model_frame <- insight::get_data(model, source = "frame", verbose = FALSE)
  new_grid <- .data_grid(
    model,
    model_frame = model_frame,
    terms = terms,
    typical = typical,
    factor_adjustment = FALSE,
    show_pretty_message = FALSE,
    condition = condition,
    emmeans_only = FALSE
  )

  predict_args <- list(
    model,
    newdata = new_grid,
    type = "response",
    interval = interval,
    level = ci_level,
    ...
  )

  # `predict.MCMCglmm()` refits the model with the model matrix of `newdata`
  # and fails when columns are constant (and thus collinear with the intercept),
  # as it happens for predictors that are held constant. In this case, we
  # retry with an augmented data grid and keep the original rows only.
  prdat <- tryCatch(
    do.call(stats::predict, predict_args),
    error = function(e) {
      augmented_grid <- .augment_grid_MCMCglmm(new_grid, model, model_frame)
      if (is.null(augmented_grid)) {
        stop(e)
      }
      predict_args$newdata <- augmented_grid
      do.call(stats::predict, predict_args)[seq_len(nrow(new_grid)), , drop = FALSE]
    }
  )

  new_grid$predicted <- prdat[, 1]
  new_grid$conf.low <- prdat[, 2]
  new_grid$conf.high <- prdat[, 3]
  data_grid <- merge(new_grid, data_grid, sort = FALSE)

  # copy standard errors
  attr(data_grid, "std.error") <- NULL
  attr(data_grid, "prediction.interval") <- interval == "prediction"

  data_grid
}


# Appends copies of the data grid in which one constant variable at a time is
# set to other values. The original rows come first. Returns `NULL` if no
# variable is constant.
.augment_grid_MCMCglmm <- function(new_grid, model, model_frame) {
  response <- insight::find_response(model, combine = FALSE)
  if (length(response) != 1L || insight::n_unique(model_frame[[response]]) != 2L) {
    response <- NULL
  }
  vars <- c(insight::find_predictors(model, effects = "fixed", flatten = TRUE), response)
  vars <- intersect(vars, intersect(colnames(new_grid), colnames(model_frame)))
  vars <- vars[vapply(vars, function(i) insight::n_unique(new_grid[[i]]) == 1L, logical(1))]
  if (!length(vars)) {
    return(NULL)
  }

  # factors need all levels of the model data in the grid
  for (i in vars[vapply(vars, function(v) is.factor(model_frame[[v]]), logical(1))]) {
    new_grid[[i]] <- factor(as.character(new_grid[[i]]), levels = levels(model_frame[[i]]))
  }
  # one copy of the grid per alternative value of each constant variable
  out <- new_grid
  for (i in vars) {
    values <- model_frame[[i]]
    current <- new_grid[[i]][1]
    if (is.factor(values) || is.character(values) || i %in% response) {
      alternatives <- setdiff(unique(as.vector(values)), as.vector(current))
    } else {
      alternatives <- current + 1
    }
    for (value in alternatives) {
      copy <- new_grid
      copy[[i]] <- if (is.factor(values)) factor(value, levels = levels(values)) else value
      out <- rbind(out, copy)
    }
  }
  out
}
