.has_splines <- function(model, form = NULL) {
  if (is.null(form)) {
    form <- .get_pasted_formula(model)
  }
  if (is.null(form)) return(FALSE)
  any(
    grepl("s\\(([^,)]*)", form) | grepl("bs\\(([^,)]*)", form) |
      grepl("ns\\(([^,)]*)", form) | grepl("pspline\\(([^,)]*)", form) |
      grepl("poly\\(([^,)]*)", form)
  )
}


.has_poly <- function(model, form = NULL) {
  if (is.null(form)) {
    form <- .get_pasted_formula(model)
  }
  if (is.null(form)) return(FALSE)
  any(grepl("I\\(.*?\\^.*?\\)", form) | grepl("poly\\(([^,)]*)", form))
}


.has_trigonometry <- function(model, form = NULL) {
  if (is.null(form)) {
    form <- .get_pasted_formula(model)
  }
  if (is.null(form)) return(FALSE)
  any(grepl("(sin|cos|tan)\\(([^,)]*)", form))
}


.has_spline_or_poly <- function(model) {
  form <- .get_pasted_formula(model)
  .has_splines(model, form) || .has_poly(model, form) || .has_trigonometry(model, form)
}


.has_log <- function(model) {
  any(.get_log_terms(model))
}



.has_poly_term <- function(x) {
  any(grepl("poly\\(([^,)]*)", x))
}


.get_poly_term <- function(x) {
  p <- "(.*)poly\\(([^,]*)[^)]*\\)(.*)"
  sub(p, "\\2", x)
}


.get_poly_degree <- function(x) {
  p <- "(.*)poly\\(([^,]*)([^)])*\\)(.*)"
  tryCatch(as.numeric(sub(p, "\\3", x)), error = function(x) 1)
}


.get_log_terms <- function(model) {
  form <- .get_pasted_formula(model)
  if (is.null(form)) return(FALSE)
  grepl("(log|log1|log10|log1p|log2)\\(([^,)]*).*", form)
}


.get_offset_log_terms <- function(model) {
  form <- .get_pasted_formula(model)
  if (is.null(form)) return(FALSE)
  grepl("offset\\((log|log1|log10|log1p|log2)\\(([^,)]*).*", form)
}


.get_offset_transformation <- function(model) {
  form <- .get_pasted_formula(model)
  log_offset <- .get_offset_log_terms(model)
  unname(gsub("offset\\((log|log1|log10|log1p|log2)\\(([^,)]*).*", "\\1", form[log_offset]))
}


# model frames store an offset that is passed as `offset = log(x)` argument
# on the transformed scale, while `offset(log(x))` in the formula gives `x`.
# We return `x` in both cases, because raw data are rescaled by the exposure.
.offset_values_exposure <- function(model, values) {
  if (is.null(values)) {
    return(NULL)
  }
  off_call <- .safe(insight::get_call(model)$offset)
  if (!is.call(off_call) || !is.numeric(values)) {
    return(values)
  }
  inverse <- switch(as.character(off_call[[1]]),
    log = exp,
    log1p = expm1,
    log2 = function(i) 2^i,
    log10 = function(i) 10^i,
    NULL
  )
  if (is.null(inverse)) values else inverse(values)
}


# offset on the scale of the linear predictor, as used to fit the model
.model_offset <- function(model) {
  if (inherits(model, "glmmTMB")) {
    return(.safe(model$obj$env$data$offset))
  }
  if (inherits(model, "merMod")) {
    return(.safe(lme4::getME(model, "offset")))
  }
  .safe(stats::model.offset(stats::model.frame(model)))
}


# name of the function that transforms the offset variable
.offset_function_name <- function(model) {
  off_call <- .safe(insight::get_call(model)$offset)
  if (is.call(off_call)) {
    return(as.character(off_call[[1]]))
  }
  off_transform <- .get_offset_transformation(model)
  if (length(off_transform) > 0) off_transform[1] else "identity"
}


.get_pasted_formula <- function(model) {
  tryCatch(
    {
      model_terms <- unlist(.compact_list(insight::find_terms(model, verbose = FALSE)[c("conditional", "random", "instruments")])) # nolint
      if (model_terms[1] %in% c("0", "1")) {
        model_terms <- model_terms[-1]
      }
      model_terms
    },
    error = function(x) NULL
  )
}


.which_log_terms <- function(model) {
  form <- .get_pasted_formula(model)
  if (is.null(form)) return(NULL)
  log_terms <- form[grepl("(log|log1|log10|log1p|log2)\\(([^,)]*).*", form)]
  if (length(log_terms) > 0) {
    log_terms <- insight::clean_names(log_terms)
  } else {
    log_terms <- NULL
  }
  log_terms
}


.uses_all_tag <- function(terms) {
  tags <- unlist(regmatches(
    terms,
    gregexpr(
      pattern = "\\[(.*)\\]",
      text = terms,
      perl = TRUE
    )
  ), use.names = FALSE)

  "[all]" %in% tags
}
