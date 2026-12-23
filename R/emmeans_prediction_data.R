# Estimated marginal means for the conditional and the zero-inflation part of mixed models,
# with one row for each combination of the focal terms.
.emmeans_mixed_zi <- function(
  model,
  data_grid,
  cleaned_terms,
  weights = NULL,
  components = c("conditional", "zero_inflated"),
  ...
) {
  insight::check_if_installed(
    "emmeans",
    "to compute estimated marginal means for zero-inflated models"
  )
  if (inherits(model, "glmmTMB")) {
    part_args <- list(
      conditional = list(component = "cond"),
      zero_inflated = list(component = "zi")
    )
  } else {
    part_args <- list(
      conditional = list(),
      zero_inflated = list(mode = "zero_part")
    )
  }
  model_terms <- insight::find_predictors(
    model,
    effects = "fixed",
    component = "all",
    verbose = FALSE
  )
  focal_terms <- expand.grid(
    data_grid[cleaned_terms],
    KEEP.OUT.ATTRS = FALSE,
    stringsAsFactors = TRUE
  )
  row_id <- function(x) {
    do.call(paste, c(lapply(x, as.character), sep = "\r"))
  }

  parts <- lapply(components, function(part) {
    vcm <- insight::get_varcov(model, component = part, verbose = FALSE)
    # `emmeans()` fails for zero-inflation parts of "glmmTMB" models without predictors
    if (is.null(model_terms[[part]])) {
      params <- insight::get_parameters(model, effects = "fixed", component = part)
      return(list(
        emmean = rep(params$Estimate, nrow(focal_terms)),
        SE = rep(sqrt(vcm[1, 1]), nrow(focal_terms)),
        linfct = matrix(1, nrow(focal_terms), 1),
        V = vcm
      ))
    }
    # "1" returns the overall mean for parts without focal terms
    specs <- intersect(cleaned_terms, model_terms[[part]])
    emmeans_args <- c(
      list(
        model,
        specs = if (length(specs)) specs else "1",
        at = data_grid,
        weights = weights
      ),
      part_args[[part]],
      list(...)
    )
    emm <- suppressWarnings(do.call(emmeans::emmeans, emmeans_args))
    estimates <- as.data.frame(emm)
    if (length(specs)) {
      emm_rows <- row_id(estimates[specs])
      if (anyDuplicated(emm_rows)) {
        insight::format_error(
          "Focal terms are nested in other predictors of the model. Please add these predictors to `terms`."
        )
      }
      rows <- match(row_id(focal_terms[specs]), emm_rows)
    } else {
      rows <- rep(1, nrow(focal_terms))
    }
    # combinations that do not exist for nested terms are not part of `estimates`
    displayed <- emm@misc$display
    if (is.null(displayed)) {
      displayed <- rep(TRUE, nrow(emm@linfct))
    }
    list(
      emmean = estimates$emmean[rows],
      SE = estimates$SE[rows],
      linfct = emm@linfct[which(displayed)[rows], !is.na(emm@bhat), drop = FALSE],
      # `vcm` has no rows for coefficients that were fixed with the `map` argument
      V = if (identical(dim(vcm), dim(emm@V))) vcm else emm@V
    )
  })
  names(parts) <- components
  c(list(focal_terms = focal_terms), parts)
}


.emmeans_prediction_data <- function(
  model,
  data_grid,
  cleaned_terms,
  ci_level,
  pmode,
  model_info,
  interval = NULL,
  model_data = NULL,
  vcov_info = NULL,
  bias_correction = FALSE,
  residual_variance = NULL,
  weights = NULL,
  verbose = TRUE,
  ...
) {
  if (inherits(model, "MCMCglmm")) {
    .ggemmeans_predict_MCMCglmm(
      model,
      data_grid,
      cleaned_terms,
      ci_level,
      pmode = pmode,
      interval = interval,
      model_data = model_data,
      weights = weights,
      ...
    )
  } else if (
    !is.null(model_info) &&
      (model_info$is_ordinal ||
        model_info$is_multinomial ||
        model_info$is_categorical)
  ) {
    # nolint
    .ggemmeans_predict_ordinal(
      model,
      data_grid,
      cleaned_terms,
      ci_level,
      pmode = pmode,
      interval = interval,
      model_data = model_data,
      bias_correction = bias_correction,
      residual_variance = residual_variance,
      weights = weights,
      ...
    )
  } else if (inherits(model, c("gls", "lme"))) {
    .ggemmeans_predict_nlme(
      model,
      data_grid,
      cleaned_terms,
      ci_level,
      interval = interval,
      model_data = model_data,
      bias_correction = bias_correction,
      residual_variance = residual_variance,
      weights = weights,
      ...
    )
  } else {
    .ggemmeans_predict_generic(
      model,
      data_grid,
      cleaned_terms,
      ci_level,
      pmode = pmode,
      interval = interval,
      model_data = model_data,
      vcov_info = vcov_info,
      verbose = verbose,
      bias_correction = bias_correction,
      residual_variance = residual_variance,
      weights = weights,
      ...
    )
  }
}


.ggemmeans_predict_ordinal <- function(
  model,
  data_grid,
  cleaned_terms,
  ci_level,
  pmode = NULL,
  interval = NULL,
  model_data = NULL,
  bias_correction = FALSE,
  residual_variance = NULL,
  weights = NULL,
  ...
) {
  dots <- list(...)
  # modify sigma, if necessary
  if (!is.null(residual_variance)) {
    dots$sigma <- sqrt(residual_variance)
  }
  # only probability predictions are returned per response level, so only
  # then the response is part of the reference grid
  if (identical(pmode, "prob")) {
    specs <- c(insight::find_response(model, combine = FALSE), cleaned_terms)
  } else {
    specs <- cleaned_terms
  }
  emmeans_args <- list(
    model,
    specs = specs,
    at = data_grid,
    mode = pmode,
    bias.adjust = bias_correction,
    weights = weights,
    data = model_data
  )

  dots[names(emmeans_args)] <- NULL
  emmeans_args <- insight::compact_list(c(emmeans_args, dots))
  tmp <- suppressMessages(do.call(emmeans::emmeans, emmeans_args))

  .ggemmeans_add_confint(model, tmp, ci_level, pmode = pmode, interval)
}


.ggemmeans_predict_MCMCglmm <- function(
  model,
  data_grid,
  cleaned_terms,
  ci_level,
  pmode,
  interval = NULL,
  model_data = NULL,
  weights = NULL,
  ...
) {
  tmp <- emmeans::emmeans(
    model,
    specs = cleaned_terms,
    at = data_grid,
    pmode = pmode,
    weights = weights,
    data = insight::get_data(model, source = "frame", verbose = FALSE),
    ...
  )

  .ggemmeans_add_confint(model, tmp, ci_level, pmode, interval)
}


.ggemmeans_predict_generic <- function(
  model,
  data_grid,
  cleaned_terms,
  ci_level,
  pmode,
  interval = NULL,
  model_data = NULL,
  vcov_info = NULL,
  bias_correction = FALSE,
  residual_variance = NULL,
  weights = NULL,
  verbose = TRUE,
  ...
) {
  # get additional arguments
  dot_args <- list(...)
  # modify sigma, if necessary
  if (!is.null(residual_variance)) {
    dot_args$sigma <- sqrt(residual_variance)
  }

  # setup arguments
  emmeans_args <- list(
    model,
    specs = cleaned_terms,
    at = data_grid,
    mode = pmode,
    bias.adjust = bias_correction,
    weights = weights
  )
  # add vcov-information if available
  if (!is.null(vcov_info)) {
    emmeans_args <- insight::compact_list(
      c(emmeans_args, list(vcov = vcov_info$vcov), vcov_info$vcov_args)
    )
  }
  emmeans_args <- c(emmeans_args, dot_args)

  # first attempt
  tmp <- .safe(suppressWarnings(do.call(emmeans::emmeans, emmeans_args)))

  # if data could not be recovered, tmp is NULL. Try again, this time
  # providing the data directly
  if (is.null(tmp)) {
    emmeans_args$data <- insight::get_data(
      model,
      source = "frame",
      verbose = FALSE
    )
    tmp <- tryCatch(
      suppressWarnings(do.call(emmeans::emmeans, emmeans_args)),
      error = function(e) {
        if (verbose) {
          insight::print_color(
            "Can't compute estimated marginal means, 'emmeans::emmeans()' returned an error.\n\n",
            "red"
          ) # nolint
          cat(sprintf("Reason: %s\n", e$message))
          cat("You may try 'ggpredict()' or 'ggeffect()'.\n\n")
        }
        NULL
      }
    )
  }

  # if we succeded, add confidence intervals
  if (!is.null(tmp)) {
    .ggemmeans_add_confint(model, tmp, ci_level, pmode, interval)
  } else {
    NULL
  }
}


.ggemmeans_predict_nlme <- function(
  model,
  data_grid,
  cleaned_terms,
  ci_level,
  interval = NULL,
  model_data = NULL,
  bias_correction = FALSE,
  residual_variance = NULL,
  weights = NULL,
  ...
) {
  # get additional arguments
  dot_args <- list(...)
  # modify sigma, if necessary
  if (!is.null(residual_variance)) {
    dot_args$sigma <- sqrt(residual_variance)
  }

  # setup arguments
  emmeans_args <- list(
    model,
    specs = cleaned_terms,
    at = data_grid,
    bias.adjust = bias_correction,
    weights = weights
  )

  tmp <- tryCatch(
    suppressWarnings(do.call(emmeans::emmeans, c(emmeans_args, dot_args))),
    error = function(e) {
      insight::print_color(
        "Can't compute estimated marginal means, 'emmeans::emmeans()' returned an error.\n\n",
        "red"
      )
      cat(sprintf("Reason: %s\n", e$message))
      cat("You may try 'ggpredict()' or 'ggeffect()'.\n\n")
      NULL
    }
  )

  if (!is.null(tmp)) {
    .ggemmeans_add_confint(model, tmp, ci_level)
  } else {
    NULL
  }
}
