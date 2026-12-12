#' @export
get_predictions.DirichletRegModel <- function(model,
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
  dots <- list(...)
  nsim <- dots$nsim
  if (is.null(nsim)) {
    nsim <- 1000
  }
  response_levels <- model$varnames

  # expected proportions of each response category
  predict_mu <- function(m) {
    out <- stats::predict(m, newdata = data_grid)
    colnames(out) <- response_levels
    out
  }
  prdat <- predict_mu(model)

  # the proportions are non-linear functions of the coefficients, so we
  # simulate the sampling distribution of the coefficients
  if (!is.null(ci_level) && !is.na(ci_level)) {
    vc <- insight::get_varcov(model, vcov = vcov, vcov_args = vcov_args, component = "all")
    draws <- .mvrnorm(nsim, mu = model$coefficients, Sigma = as.matrix(vc))
    sims <- vapply(seq_len(nsim), function(i) {
      m <- model
      m$coefficients[] <- draws[i, ]
      predict_mu(m)
    }, prdat)
    probs <- c((1 - ci_level) / 2, (1 + ci_level) / 2)
    ci <- apply(sims, c(1, 2), stats::quantile, probs = probs, names = FALSE)
    se <- apply(sims, c(1, 2), stats::sd)
  } else {
    ci <- array(NA_real_, dim = c(2, dim(prdat)))
    se <- matrix(NA_real_, nrow = nrow(prdat), ncol = ncol(prdat))
  }

  # one row per combination of data grid row and response level
  out <- data_grid[rep(seq_len(nrow(data_grid)), times = length(response_levels)), , drop = FALSE]
  out$response.level <- rep(response_levels, each = nrow(data_grid))
  out$predicted <- as.vector(prdat)
  out$std.error <- as.vector(se)
  out$conf.low <- as.vector(ci[1, , ])
  out$conf.high <- as.vector(ci[2, , ])
  rownames(out) <- NULL
  out
}
