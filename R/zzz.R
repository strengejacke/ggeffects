.onLoad <- function(libname, pkgname) {
  # session warnings
  options("ggeffects_warning_bias_correction" = TRUE)
}

.onUnload <- function(libpath) {
  options("ggeffects_warning_bias_correction" = NULL)
}

# `insight::find_random()` needs this package for models with random effects, but "insight"
# only suggests it
#' @importFrom reformulas nobars
NULL
