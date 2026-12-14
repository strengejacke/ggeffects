#' @rdname ggpredict
#' @param x An object of class `ggeffects`, as returned by `predict_response()`,
#' `ggpredict()`, `ggeffect()`, `ggaverage()` or `ggemmeans()`.
#' @param terms_to_colnames Logical. Supply this argument to `as.data.frame()`
#' after computing predictions. When `TRUE`, standardized column names such as
#' `"x"`, `"group"`, and `"facet"` use the focal predictor names from `terms`.
#' @param se_scale Scale of the column `std.error` in the data frame returned
#' by `as.data.frame()`. `"link"` (default) returns the standard errors as
#' stored, which are on the link scale for non-Gaussian models. `"response"`
#' transforms them to the response scale with the delta method, i.e. the
#' standard error is multiplied by the derivative of the inverse link function
#' at the predicted value (for a logit link, `se * p * (1 - p)`). Confidence
#' intervals are not changed. This applies to predictions of the conditional
#' mean (and is skipped with a warning if the stored predictions are not the
#' inverse link of themselves, e.g. for back-transformed or marginal
#' predictions).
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

  # coerce to data frame, remove attributes
  x <- as.data.frame.data.frame(x, row.names = row.names, stringsAsFactors = stringsAsFactors, ...)

  # delta-method standard errors on the response scale
  if (se_scale == "response") {
    x$std.error <- .se_response_scale(
      x$std.error,
      x$predicted,
      link_inverse,
      link_function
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
  class(out) <- cl
  out
}


# delta method: se(mu) = |d linkinv / d eta| * se(eta), at eta = link(predicted)
.se_response_scale <- function(std_error, predicted, link_inverse, link_function) {
  if (is.null(std_error) || !is.function(link_inverse) || !is.function(link_function)) {
    return(std_error)
  }
  eta <- .safe(link_function(predicted))
  if (is.null(eta) || length(eta) != length(predicted) ||
    !isTRUE(all.equal(as.vector(link_inverse(eta)), as.vector(predicted), tolerance = 1e-6))) {
    insight::format_warning("Could not transform standard errors to the response scale. They are returned unchanged.")
    return(std_error)
  }
  h <- 1e-6 * pmax(1, abs(eta))
  derivative <- (link_inverse(eta + h) - link_inverse(eta - h)) / (2 * h)
  as.vector(abs(derivative)) * std_error
}
