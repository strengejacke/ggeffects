#' @export
get_predictions.zeroinfl <- function(model,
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
  # get prediction type.
  if (type == "fixed") {
    pred_type <- "count"
  } else if (type == "zi_prob") {
    pred_type <- "zero"
  } else {
    pred_type <- "response"
  }

  # does user want standard errors?
  se <- !is.null(ci_level) && !is.na(ci_level)

  # compute ci, two-ways
  if (se) {
    ci <- (1 + ci_level) / 2
  } else {
    ci <- 0.975
  }

  # degrees of freedom
  dof <- .get_df(model)
  tcrit <- stats::qt(ci, df = dof)

  # copy object
  predicted_data <- data_grid

  # check dot-arguments
  add.args <- match.call(expand.dots = FALSE)[["..."]]
  if ("nsim" %in% names(add.args)) {
    nsim <- eval(add.args[["nsim"]])
  } else {
    nsim <- 1000
  }

  # get predictions
  prdat <- stats::predict(
    model,
    newdata = data_grid,
    type = pred_type,
    ...
  )

  # link function for the scale of the standard errors. For hurdle models, the
  # prediction for `type = "zi_prob"` is a ratio that can be larger than one.
  if (type == "zi_prob" && inherits(model, "zeroinfl")) {
    link <- stats::make.link(model$link)
  } else {
    link <- stats::make.link("log")
  }
  link_inverse <- link$linkinv
  # need back-transformation
  predicted_data$predicted <- link$linkfun(as.vector(prdat))

  if (se && type != "fixed" && identical(interval, "prediction") && verbose) {
    insight::format_alert(
      "Prediction intervals are only available for `type = \"fixed\"`. Returning confidence intervals."
    )
  }

  if (!se) {
    predicted_data$predicted <- as.vector(prdat)
    predicted_data$conf.low <- NA
    predicted_data$conf.high <- NA
  } else if (type == "zero_inflated") {
    # Since the zero inflation and the conditional model are working in "opposite
    # directions", confidence intervals can not be derived directly  from the
    # "predict()"-function. Thus, confidence intervals for type = "zero_inflated" are
    # based on quantiles of simulated draws from a multivariate normal distribution
    # (see also _Brooks et al. 2017, pp.391-392_ for details).

    prdat.sim <- .simulate_zi_predictions(model, data_grid, nsim, vcov, vcov_args)

    if (is.null(prdat.sim) || inherits(prdat.sim, c("error", "warning"))) {
      insight::print_color("Error: Confidence intervals could not be computed.\n", "red")
      if (!is.null(prdat.sim)) {
        cat(sprintf("* Reason: %s\n", conditionMessage(prdat.sim)))
      }

      predicted_data$predicted <- as.vector(prdat)
      predicted_data$conf.low <- NA
      predicted_data$conf.high <- NA
    } else {
      predicted_data <- .add_simulated_intervals(data_grid, prdat, prdat.sim, ci)
      # copy standard errors
      attr(predicted_data, "std.error") <- predicted_data$std.error
      predicted_data <- .remove_column(predicted_data, "std.error")
    }
  } else {
    if (type == "zi_prob") {
      se.pred <- list(
        prediction_data = predicted_data,
        se.fit = .safe(.standard_error_zi_prob(model, data_grid, vcov, vcov_args))
      )
    } else {
      # get standard errors from variance-covariance matrix
      se.pred <- .standard_error_predictions(
        model = model,
        prediction_data = predicted_data,
        typical = typical,
        type = type,
        terms = terms,
        vcov = vcov,
        vcov_args = vcov_args,
        condition = condition,
        interval = interval,
        verbose = verbose
      )
    }

    if (.check_returned_se(se.pred)) {
      se.fit <- se.pred$se.fit
      predicted_data <- se.pred$prediction_data

      # CI
      predicted_data$conf.low <- link_inverse(predicted_data$predicted - tcrit * se.fit)
      predicted_data$conf.high <- link_inverse(predicted_data$predicted + tcrit * se.fit)

      # copy standard errors and attributes
      attr(predicted_data, "std.error") <- se.fit
      attr(predicted_data, "prediction.interval") <- attr(se.pred, "prediction_interval")
    } else {
      # CI
      predicted_data$conf.low <- NA
      predicted_data$conf.high <- NA
    }

    predicted_data$predicted <- link_inverse(predicted_data$predicted)
  }

  predicted_data
}


# Standard errors for `type = "zi_prob"` on the link scale
.standard_error_zi_prob <- function(model, data_grid, vcov = NULL, vcov_args = NULL) {
  params <- .pscl_parameters(model, vcov, vcov_args)
  estimates <- params$estimates
  vcm <- params$vcov
  if (inherits(model, "hurdle")) {
    # the prediction is a ratio of probabilities from both parts of the model, so we
    # need the delta method (with central differences)
    log_ratio <- function(x) log(.predict_pscl(model, data_grid, x, type = "zero"))
    gradient <- lapply(names(estimates), function(i) {
      step <- 1e-4 * sqrt(vcm[i, i])
      difference <- log_ratio(replace(estimates, i, estimates[i] + step)) -
        log_ratio(replace(estimates, i, estimates[i] - step))
      difference / (2 * step)
    })
    gradient <- do.call(cbind, gradient)
  } else {
    # model matrix of the zero part, see `pscl:::predict.zeroinfl()`
    model_frame <- stats::model.frame(
      stats::delete.response(model$terms$full),
      data_grid,
      na.action = stats::na.pass,
      xlev = model$levels
    )
    gradient <- stats::model.matrix(
      stats::delete.response(model$terms$zero),
      model_frame,
      contrasts.arg = model$contrasts$zero
    )
    zero_part <- startsWith(names(estimates), "zero_")
    vcm <- vcm[zero_part, zero_part]
  }
  sqrt(rowSums((gradient %*% vcm) * gradient))
}


#' @export
get_predictions.hurdle <- get_predictions.zeroinfl

#' @export
get_predictions.zerotrunc <- get_predictions.zeroinfl
