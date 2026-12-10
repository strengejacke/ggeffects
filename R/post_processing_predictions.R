.post_processing_predictions <- function(model,
                                         prediction_data,
                                         original_model_frame,
                                         cleaned_terms,
                                         averaged_predictions = FALSE,
                                         value_names = NULL) {
  # check for correct terms specification
  if (!all(cleaned_terms %in% colnames(prediction_data))) {
    insight::format_error("At least one focal term specified in `terms` is no valid model term.")
  }

  # copy standard errors
  if (.obj_has_name(prediction_data, "std.error")) {
    attr(prediction_data, "std.error") <- prediction_data$std.error
  } else {
    prediction_data$std.error <- attr(prediction_data, "std.error")
  }

  # edge case: for models with inverse-link, we need to "switch" CIs
  if (all(prediction_data$conf.low > prediction_data$conf.high, na.rm = TRUE)) {
    tmp <- prediction_data$conf.low
    prediction_data$conf.low <- prediction_data$conf.high
    prediction_data$conf.high <- tmp
  }

  # now select only relevant variables: the predictors on the x-axis,
  # the predictions and the original response vector (needed for scatter plot)
  columns_to_keep <- c(cleaned_terms, "predicted", "std.error", "conf.low", "conf.high", "response.level")
  result <- prediction_data[, intersect(columns_to_keep, colnames(prediction_data))]

  # name and sort columns, depending on groups, facet and panel
  result <- .prepare_columns(result, cleaned_terms)

  # use names of named values (e.g. `c(low = 3, high = 4)`) as labels of the
  # grouping variables
  result <- .value_names_to_labels(result, value_names, cleaned_terms)

  # grouping variable may not be labelled
  # do this here, so we convert to labelled factor later
  result <- .add_labels_to_groupvariable(result, original_model_frame, cleaned_terms)

  # convert grouping variable to factor, for proper legend
  result <- .groupvariable_to_labelled_factor(result)

  # check if we have legend labels
  legend.labels <- .get_labels(result$group)

  # if we had numeric variable w/o labels, these still might be numeric
  # make sure we have factors here for our grouping and facet variables
  if (is.numeric(result$group)) {
    result$group <- as.factor(result$group)
  }

  # remember if x was a factor - we also need to check for factors
  # that were converted on the fly inside formulas
  on_the_fly_factors <- attributes(original_model_frame)$factors
  if ((!is.null(on_the_fly_factors) && cleaned_terms[1] %in% on_the_fly_factors) || is.factor(result$x)) {
    x.is.factor <- "1"
  } else {
    x.is.factor <- "0"
  }

  # sort values
  result <- result[order(result$x, result$group), , drop = FALSE]
  empty_columns <- which(colSums(is.na(result)) == nrow(result))
  if (length(empty_columns)) result <- result[, -empty_columns]

  if (.obj_has_name(result, "facet") && is.numeric(result$facet)) {
    result$facet <- as.factor(result$facet)
    attr(result, "numeric.facet") <- TRUE
  }

  if (.obj_has_name(result, "panel") && is.numeric(result$panel)) {
    result$panel <- as.factor(result$panel)
    attr(result, "numeric.panel") <- TRUE
  }

  attr(result, "legend.labels") <- legend.labels
  attr(result, "x.is.factor") <- x.is.factor
  attr(result, "averaged_predictions") <- averaged_predictions
  attr(result, "continuous.group") <- attr(prediction_data, "continuous.group") & is.null(attr(original_model_frame[[cleaned_terms[2]]], "labels"))

  result
}


# convert numeric grouping variables to factors, using the names of the values
# as labels. `value_names` is a named list, with the focal terms as names and
# the named values as elements.
.value_names_to_labels <- function(result, value_names, cleaned_terms) {
  if (is.null(value_names)) {
    return(result)
  }
  # columns that can be used for grouping: second to fifth focal term
  columns <- c("group", "facet", "panel", "grid")
  for (i in seq_along(columns)) {
    column <- columns[i]
    values <- value_names[[cleaned_terms[i + 1]]]
    if (!column %in% colnames(result) || !is.numeric(result[[column]]) || !is.numeric(values)) {
      next
    }
    # match values, allow for small numerical differences
    position <- match(result[[column]], values)
    if (anyNA(position)) {
      position <- match(round(result[[column]], 8), round(values, 8))
    }
    value_labels <- names(values)
    # use value as label if no name is available
    no_name <- !nzchar(value_labels)
    value_labels[no_name] <- as.character(values[no_name])
    if (anyNA(position) || anyDuplicated(value_labels)) {
      next
    }
    result[[column]] <- factor(
      value_labels[position],
      levels = intersect(value_labels[order(values)], value_labels[position])
    )
  }
  result
}


# name and sort columns, depending on groups, facet and panel
.prepare_columns <- function(result, cleaned_terms) {
  columns <- c("x", "predicted", "std.error", "conf.low", "conf.high", "response.level", "group", "facet", "panel", "grid")

  # with or w/o grouping factor?
  if (length(cleaned_terms) == 1) {
    colnames(result)[1] <- "x"
    # convert to factor for proper legend
    result$group <- as.factor(1)
  } else if (length(cleaned_terms) == 2) {
    colnames(result)[1:2] <- c("x", "group")
  } else if (length(cleaned_terms) == 3) {
    colnames(result)[1:3] <- c("x", "group", "facet")
  } else if (length(cleaned_terms) == 4) {
    colnames(result)[1:4] <- c("x", "group", "facet", "panel")
  } else if (length(cleaned_terms) == 5) {
    colnames(result)[1:5] <- c("x", "group", "facet", "panel", "grid")
  }

  # sort columns
  result[, columns[columns %in% colnames(result)]]
}


# restores the numeric values of a grouping variable that was converted to a
# factor by `.value_names_to_labels()`. `x` is the vector of labels, `object`
# the `ggeffects` object and `position` the position of the focal term, i.e. 2
# for the grouping variable. Other vectors are returned unchanged.
.restore_named_values <- function(x, object, position) {
  at_list <- attr(object, "at.list", exact = TRUE)
  values <- at_list[[attr(object, "terms", exact = TRUE)[position]]]
  has_names <- is.numeric(values) && !is.null(names(values))
  if (is.factor(x) && has_names && all(as.character(x) %in% names(values))) {
    x <- unname(values[as.character(x)])
  }
  x
}
