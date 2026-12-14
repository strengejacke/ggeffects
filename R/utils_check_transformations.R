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


# offset as written in the call (`offset = `) or in the formula (`offset()`)
.offset_expression <- function(model) {
  off_call <- .safe(insight::get_call(model)$offset)
  if (!is.null(off_call)) {
    return(off_call)
  }
  f <- .safe(insight::find_formula(model, verbose = FALSE)$conditional)
  tt <- .safe(stats::terms(f))
  i <- attr(tt, "offset")
  if (length(i) == 1) attr(tt, "variables")[[i + 1]][[2]] else NULL
}


# offset passed as `offset` argument of lme4::lmer() and glmer(), evaluated in
# the data grid. `predict()` ignores it for new data with lme4 2.1-0 and
# earlier (lme4/lme4#447). Only offsets whose variables are columns of the data
# grid or single values are used, because a vector of the same length as the
# grid is not aligned with its rows.
.call_offset_values <- function(model, data_grid) {
  # lme4 >= 2.1-1 includes the offset argument in predict(newdata =) itself
  # (lme4/lme4#447, lme4/lme4#1022)
  if (utils::packageVersion("lme4") >= "2.1.1") {
    return(NULL)
  }
  off_call <- .safe(insight::get_call(model)$offset)
  if (is.null(off_call) || is.null(data_grid)) {
    return(NULL)
  }
  # variables outside the data grid must be single values, such as constants
  env <- environment(stats::formula(model))
  off_vars <- setdiff(all.vars(off_call), colnames(data_grid))
  if (!all(vapply(off_vars, function(v) length(get0(v, envir = env)) == 1L, logical(1)))) {
    return(NULL)
  }
  values <- .safe(eval(off_call, data_grid, env))
  if (is.numeric(values) && length(values) == nrow(data_grid)) values else NULL
}
