#' @rdname ggpredict
#' @param x An object of class `ggeffects`, as returned by `predict_response()`,
#' `ggpredict()`, `ggeffect()`, `ggaverage()` or `ggemmeans()`.
#' @param terms_to_colnames Logical. Supply this argument to `as.data.frame()`
#' after computing predictions. When `TRUE`, standardized column names such as
#' `"x"`, `"group"`, and `"facet"` use the focal predictor names from `terms`.
#' @param se_scale Scale of the column `std.error` in the data frame returned
#' by `as.data.frame()`. `"link"` (default) returns the standard errors as
#' stored. These are on the link scale for non-Gaussian models, except for
#' averaged or simulated predictions, e.g. with `margin = "empirical"` or
#' `type = "zero_inflated"`. `"response"` returns standard errors on the
#' response scale. Link-scale standard errors are transformed with the delta
#' method, i.e. the standard error is multiplied by the derivative of the
#' inverse link function at the predicted value (for a logit link,
#' `se * p * (1 - p)`). If the response was transformed (e.g. `log(y)`) and
#' predictions were back-transformed (`back_transform = TRUE`), the derivative
#' of the back-transformation is applied as well, using the same delta method
#' as in [test_predictions()]. Standard errors are returned unchanged, with a
#' warning, if they cannot be transformed (e.g. for bias-corrected marginal
#' predictions). Averaged predictions of some models, e.g. `glm()`, have no
#' standard errors. Confidence intervals are not changed.
#' @inheritParams base::as.data.frame
#' @examplesIf requireNamespace("emmeans", quietly = TRUE)
#' fit <- lm(mpg ~ wt + hp, data = mtcars)
#' predictions <- ggemmeans(fit, terms = list(wt = c(2, 3), hp = c(100, 150)))
#' as.data.frame(predictions, terms_to_colnames = TRUE)
#' @export
as.data.frame.ggeffects <- function(x,
                                    row.names = NULL,
                                    optional = FALSE,
                                    ...,
                                    stringsAsFactors = FALSE,
                                    terms_to_colnames = FALSE,
                                    se_scale = c("link", "response")) {
  se_scale <- match.arg(se_scale)
  # get variables names
  focal <- attributes(x)$terms
  resp <- attributes(x)$response.name
  link_inverse <- attributes(x)$link_inverse
  link_function <- attributes(x)$link_function
  untransformed <- attributes(x)$untransformed_predictions
  back_transform <- isTRUE(attributes(x)$back_transform)
  response_transform <- attributes(x)$response_transform
  is_response_scale <- identical(attributes(x)$standard_error_scale, "response")

  # coerce to data frame, remove attributes
  x <- as.data.frame.data.frame(x, row.names = row.names, stringsAsFactors = stringsAsFactors, ...)

  # delta-method standard errors on the response scale
  if (se_scale == "response") {
    x$std.error <- .se_response_scale(
      x$std.error,
      x$predicted,
      link_inverse,
      link_function,
      untransformed = if (back_transform) untransformed,
      response_transform = response_transform,
      is_response_scale = is_response_scale
    )
  }

  # rename columns
  if (terms_to_colnames) {
    colnames(x)[colnames(x) == "x"] <- focal[1]
    if ("group" %in% colnames(x) && length(focal) >= 2) {
      colnames(x)[colnames(x) == "group"] <- focal[2]
    }
    if ("facet" %in% colnames(x) && length(focal) >= 3) {
      colnames(x)[colnames(x) == "facet"] <- focal[3]
    }
    if ("response.level" %in% colnames(x) && !is.null(resp)) {
      colnames(x)[colnames(x) == "response.level"] <- resp
    }
  }
  x
}


# subsetting
#' @export
`[.ggeffects` <- function(x, i, j, drop = FALSE, ...) {
  att <- attributes(x)
  cl <- class(x)
  out <- as.data.frame(x)
  if (!missing(i)) {
    out <- out[i, , drop = FALSE]
  }
  if (!missing(j)) {
    out <- out[, j, drop = FALSE]
  }
  attributes(out) <- utils::modifyList(att, attributes(out))
  attr(out, "is_subset") <- TRUE
  # attributes with one value for each row
  if (!missing(i)) {
    rows <- stats::setNames(seq_len(nrow(x)), row.names(x))[i]
    for (a in c("standard_error", "untransformed_predictions")) {
      if (length(att[[a]]) == nrow(x)) {
        attr(out, a) <- unname(att[[a]][rows])
      }
    }
  }
  class(out) <- cl
  out
}


# delta method: se(mu) = |d linkinv / d eta| * se(eta), at eta = link(predicted).
# This step is skipped if standard errors are already on the response scale. If
# the response was back-transformed, the link-scale step is evaluated at the
# untransformed predictions, and the derivative of the back-transformation is
# applied afterwards.
.se_response_scale <- function(std_error,
                               predicted,
                               link_inverse,
                               link_function,
                               untransformed = NULL,
                               response_transform = NULL,
                               is_response_scale = FALSE) {
  if (is.null(std_error) || !is.function(link_inverse) || !is.function(link_function)) {
    return(std_error)
  }
  back_transformed <- !is.null(untransformed) && length(untransformed) == length(predicted) &&
    !isTRUE(all.equal(as.vector(untransformed), as.vector(predicted)))
  mu <- if (back_transformed) untransformed else predicted
  if (!is_response_scale) {
    eta <- .safe(link_function(mu))
    round_trip <- !is.null(eta) && length(eta) == length(mu) &&
      isTRUE(all.equal(as.vector(link_inverse(eta)), as.vector(mu), tolerance = 1e-6))
    if (!round_trip) {
      insight::format_warning("Could not transform standard errors to the response scale. They are returned unchanged.")
      return(std_error)
    }
    std_error <- std_error * .inverse_link_slope(mu, link_function, link_inverse)
  }
  if (back_transformed) {
    se_back <- .se_back_transformed(
      NULL,
      predicted,
      mu,
      std_error,
      response.name = response_transform
    )
    if (identical(se_back, std_error)) {
      insight::format_warning(
        "Could not apply the derivative of the response transformation. Standard errors are on the transformed scale."
      )
    }
    std_error <- se_back
  }
  std_error
}
