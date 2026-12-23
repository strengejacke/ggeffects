#' @rdname ggpredict
#' @param x An object of class `ggeffects`, as returned by `predict_response()`,
#' `ggpredict()`, `ggeffect()`, `ggaverage()` or `ggemmeans()`.
#' @param terms_to_colnames Logical. Supply this argument to `as.data.frame()`
#' after computing predictions. When `TRUE`, standardized column names such as
#' `"x"`, `"group"`, and `"facet"` use the focal predictor names from `terms`.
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
                                    terms_to_colnames = FALSE) {
  # get variables names
  focal <- attributes(x)$terms
  resp <- attributes(x)$response.name

  # coerce to data frame, remove attributes
  x <- as.data.frame.data.frame(x, row.names = row.names, stringsAsFactors = stringsAsFactors, ...)

  # rename columns
  if (terms_to_colnames) {
    # "x", "group", "facet", "panel" and "grid" hold the first to fifth focal term.
    # Rename all columns at once, because a focal term can be named "group" or "facet"
    position <- match(colnames(x), c("x", "group", "facet", "panel", "grid"))
    is_focal <- !is.na(position) & position <= length(focal)
    colnames(x)[is_focal] <- focal[position[is_focal]]
    # the column "group" is not used if there is only one focal term
    x <- x[is_focal | !colnames(x) %in% focal]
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
