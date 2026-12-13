#' @export
get_predictions.multinom <- function(model,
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
  if (inherits(model, c("multinom_weightit", "ordinal_weightit"))) {
    # we need the name of the response in the data
    data_grid[[insight::find_response(model)]] <- insight::get_response(model)[1]
  }

  prdat <- stats::predict(
    model,
    newdata = data_grid,
    type = "probs",
    ...
  )

  if (is.data.frame(prdat) || is.matrix(prdat))
    nc <- seq_len(ncol(prdat))
  else
    nc <- 1

  # Matrix to vector
  tmp <- cbind(as.data.frame(prdat), data_grid)
  data_grid <- .gather(tmp, names_to = "response.level", values_to = "predicted", colnames(tmp)[nc])


  data_grid$conf.low <- NA
  data_grid$conf.high <- NA

  if (
    identical(class(model)[1L], "multinom") &&
      length(model$lev) == 2L &&
      !is.null(ci_level) &&
      !is.na(ci_level) &&
      identical(interval, "confidence")
  ) {
    fit <- .safe({
      beta <- stats::coef(model)
      model_terms <- stats::delete.response(stats::terms(model))
      # Native newdata predictions omit offsets. Aliased coefficients need
      # an estimability check before constructing an interval.
      if (is.null(attr(model_terms, "offset", exact = TRUE)) && isTRUE(model$rank == length(beta))) {
        mf <- stats::model.frame(
          model_terms, data = data_grid, na.action = stats::na.pass, xlev = model$xlevels
        )
        mm <- stats::model.matrix(model_terms, mf, contrasts.arg = model$contrasts)
        mm <- mm[, names(beta), drop = FALSE]
        covariance <- .get_variance_covariance_matrix(model, vcov, vcov_args)
        if (!is.null(colnames(covariance))) {
          covariance <- covariance[names(beta), names(beta), drop = FALSE]
        }
        list(eta = drop(mm %*% beta), se = sqrt(rowSums((mm %*% covariance) * mm)))
      }
    })
    if (!is.null(fit)) {
      critical <- stats::qnorm((1 + ci_level) / 2)
      data_grid$conf.low <- stats::plogis(fit$eta - critical * fit$se)
      data_grid$conf.high <- stats::plogis(fit$eta + critical * fit$se)
      attr(data_grid, "std.error") <- fit$se
    }
  }

  data_grid
}

#' @export
get_predictions.multinom_weightit <- get_predictions.multinom

#' @export
get_predictions.ordinal_weightit <- get_predictions.multinom

#' @export
get_predictions.bracl <- get_predictions.multinom

#' @export
get_predictions.brmultinom <- get_predictions.multinom
