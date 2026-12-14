#' @title Plot ggeffects-objects
#' @name plot
#'
#' @description `plot` is a generic plot-method for `ggeffects`-objects.
#' `ggeffects_palette()` returns `show_palettes()`
#'
#' @param x An object of class `ggeffects`, as returned by the functions
#'   from this package.
#' @param show_ci Logical, if `TRUE`, confidence bands (for continuous variables
#'   at x-axis) resp. error bars (for factors at x-axis) are plotted.
#' @param ci_style Character vector, indicating the style of the confidence
#'   bands. May be either `"ribbon"`, `"errorbar"`, `"dash"` or `"dot"`, to plot
#'   a ribbon, error bars, or dashed or dotted lines as confidence bands.
#' @param facets,grid Logical, defaults to `TRUE` if `x` has a column named
#'   `facet`, and defaults to `FALSE` if `x` has no such column. Set
#'   `facets = TRUE` to wrap the plot into facets even for grouping variables
#'   (see 'Examples'). `grid` is an alias for `facets`.
#' @param n_rows Number of rows to align plots. By default, all plots are aligned
#'   in one row. For facets, or multiple panels, plots can also be aligned in
#'   multiiple rows, to avoid that plots are too small.
#' @param show_data Logical, if `TRUE`, a layer with raw data from response
#'   by predictor on the x-axis, plotted as point-geoms, is added to the plot.
#'   Note that if the model has a transformed response variable, and the
#'   predicted values are *not* back-transformed (i.e. if `back_transform = FALSE`),
#'   the raw data points are plotted on the transformed scale, i.e. same scale
#'   as the predictions.
#' @param show_x_distribution Logical or character. If `TRUE` or `"histogram"`,
#'   the distribution of the (numeric) predictor on the x-axis is shown as a
#'   histogram in a band below the plotted range of the y-values, to show where
#'   the model has support in the data (Hainmueller et al. 2019). If `"density"`,
#'   a kernel density estimate (see [`stats::density()`]) is shown instead. The
#'   y-axis is extended downwards to make room for the band. The distribution
#'   is computed from the raw data of the model that lie inside the plotted
#'   x-range. If there is a grouping variable, one histogram or density is drawn
#'   per group, and per facet or panel. Histogram bars of groups are drawn side
#'   by side within each bin, or with full bin width if the groups are shown as
#'   facets. Heights are the counts per bin (or the density multiplied by the
#'   number of observations), scaled such that the highest bar or peak over all
#'   groups fills the band. For a continuous grouping variable (e.g. mean +/- 1
#'   SD), the raw data are not split by group. With `colors = "bw"`, groups get
#'   different grey levels. Requires a numeric x-axis variable and raw data, and
#'   is not available if `log_y = TRUE`; otherwise a message is shown and
#'   nothing is added.
#' @param x_distribution_args A named list with options for
#'   `show_x_distribution`. `bins` is the number of bins of the histogram
#'   (default 20). `height` is the height of the band, as proportion of the
#'   range of the plotted y-values (between 0 and 1, default 0.15).
#' @param data_labels Logical, if `TRUE` and row names in data are available,
#'   data points will be labelled by their related row name.
#' @param limit_range Logical, if `TRUE`, limits the range of the prediction
#'   bands to the range of the data.
#' @param show_residuals Logical, if `TRUE`, a layer with partial residuals is
#'   added to the plot. See vignette
#'   [Effect Displays with Partial Residuals](https://cran.r-project.org/package=effects).
#'   from **effects** for more details on partial residual plots.
#' @param show_residuals_line Logical, if `TRUE`, a loess-fit line is added to the
#'   partial residuals plot. Only applies if `residuals` is `TRUE`.
#' @param collapse_group For mixed effects models, name of the grouping variable
#'   of random effects. If `collapse_group = TRUE`, data points "collapsed"
#'   by the first random effect groups are added to the plot. Else, if
#'   `collapse_group` is a name of a group factor, data is collapsed by
#'   that specific random effect. See [`collapse_by_group()`] for further
#'   details.
#' @param colors Character vector with color values in hex-format, valid
#'   color value names (see `demo("colors")`) or a name of a
#'   ggeffects-color-palette (see `ggeffects_palette()`).
#'   When `show_data = TRUE` and the grouping variable is numeric, supplying
#'   one color per prediction group fixes the colors at the prediction values.
#'   The raw data colors interpolate between those values.
#'
#'   Following options are valid for `colors`:
#'
#'   - If not specified, the color brewer palette `"Set1"` will be used.
#'   - If `"gs"`, a greyscale will be used.
#'   - If `"bw"`, the plot is black/white and uses different line types to
#'     distinguish groups.
#'   - There are some pre-defined color-palettes in this package that can be used,
#'     e.g. `colors = "metro"`. See [`show_palettes()`] to show all available palettes.
#'   - Else specify own color values or names as vector (e.g.
#'     `colors = c("#f00000", "#00ff00")`).
#' @param alpha Alpha value for the confidence bands.
#' @param line_size Numeric, size of the line geoms.
#' @param dot_size Numeric, size of the point geoms.
#' @param dot_alpha Alpha value for data points, when `show_data = TRUE`.
#' @param dot_shape Shape of data points, when `show_data = TRUE`.
#' @param dodge Value for offsetting or shifting error bars, to avoid overlapping.
#'   Only applies, if a factor is plotted at the x-axis (in such cases, the
#'   confidence bands are replaced by error bars automatically), or if
#'   `ci_style = "errorbars"`.
#' @param use_theme Logical, if `TRUE`, a slightly tweaked version of ggplot's
#'   minimal-theme, `theme_ggeffects()`, is applied to the plot. If `FALSE`, no
#'   theme-modifications are applied.
#' @param jitter Numeric, between 0 and 1. If not `NULL` and `show_data = TRUE`,
#'   adds a small amount of random variation to the location of data points dots,
#'   to avoid overplotting. Hence the points don't reflect exact values in the
#'   data. May also be a numeric vector of length two, to add different
#'   horizontal and vertical jittering. For binary outcomes, raw data is not
#'   jittered by default to avoid that data points exceed the axis limits.
#' @param log_y Logical, if `TRUE`, the y-axis scale is log-transformed.
#'   This might be useful for binomial models with predicted probabilities on
#'   the y-axis.
#' @param show_legend Logical, shows or hides the plot legend.
#' @param show_title Logical, shows or hides the plot title-
#' @param show_x_title Logical, shows or hides the plot title for the x-axis.
#' @param show_y_title Logical, shows or hides the plot title for the y-axis.
#' @param connect_lines Logical, if `TRUE` and plot has point-geoms with
#'   error bars (this is usually the case when the x-axis is discrete), points
#'   of same groups will be connected with a line.
#' @param one_plot Logical, if `TRUE` and `x` has a `grid` column (i.e. when
#'   five `terms` were used), a single, integrated plot is produced.
#' @param base_size Base font size.
#' @param base_family Base font family.
#' @param verbose Logical, toggle warnings and messages.
#' @param palette Name of a pre-defined color-palette as string. See
#'   `show_palettes()` to show all available palettes. Use `NULL` to return
#'   a list with names and color-codes of all avaibale palettes.
#' @param n Number of color-codes from the palette that should be returned.
#' @param sort Order categorical x-axis levels by their median predicted value
#'   across the groups and facets in the plot. Choose `"ascending"` or
#'   `"descending"`. The default, `"none"`, keeps the existing level order.
#' @param ... Further arguments passed down to `ggplot::scale_y*()`, to
#'    control the appearance of the y-axis.
#'
#' @inheritParams get_title
#'
#' @inheritSection residualize_over_grid Partial Residuals
#'
#' @return A ggplot2-object.
#'
#' @note Load `library(ggplot2)` and use `theme_set(theme_ggeffects())` to set
#' the **ggeffects**-theme as default plotting theme. You can then use further
#' plot-modifiers, e.g. from **sjPlot**, like `legend_style()` or `font_size()`
#' without losing the theme-modifications.
#'
#' There are pre-defined colour palettes in this package. Use `show_palettes()`
#' to show all available colour palettes as plot, or
#' `ggeffects_palette(palette = NULL)` to show the color codes.
#'
#' @details For proportional odds logistic regression (see `?MASS::polr`)
#' or cumulative link models in general, plots are automatically facetted
#' by `response.level`, which indicates the grouping of predictions based on
#' the level of the model's response.
#'
#' @examplesIf requireNamespace("ggplot2") && requireNamespace("sjlabelled")
#' library(sjlabelled)
#' data(efc)
#' efc$c172code <- as_label(efc$c172code)
#' fit <- lm(barthtot ~ c12hour + neg_c_7 + c161sex + c172code, data = efc)
#'
#' dat <- predict_response(fit, terms = "c12hour")
#' plot(dat)
#'
#' \donttest{
#' # facet by group, use pre-defined color palette
#' dat <- predict_response(fit, terms = c("c12hour", "c172code"))
#' plot(dat, facet = TRUE, colors = "hero")
#'
#' # don't use facets, b/w figure, w/o confidence bands
#' dat <- predict_response(fit, terms = c("c12hour", "c172code"))
#' plot(dat, colors = "bw", show_ci = FALSE)
#'
#' # factor at x axis, plot exact data points and error bars
#' dat <- predict_response(fit, terms = c("c172code", "c161sex"))
#' plot(dat)
#'
#' # for three variables, automatic facetting
#' dat <- predict_response(fit, terms = c("c12hour", "c172code", "c161sex"))
#' plot(dat)
#' }
#'
#' # show color codes of specific palette
#' ggeffects_palette("okabe-ito")
#'
#' # show all color palettes
#' show_palettes()
#' @references
#' Hainmueller J, Mummolo J, Xu Y. How Much Should We Trust Estimates from
#' Multiplicative Interaction Models? Simple Tools to Improve Empirical
#' Practice. Political Analysis. 2019;27(2):163-192.
#' @export
plot.ggeffects <- function(x,
                           # uncertainty
                           show_ci = TRUE,
                           ci_style = c("ribbon", "errorbar", "dash", "dot"),
                           # data points
                           show_data = FALSE,
                           show_residuals = FALSE,
                           show_residuals_line = FALSE,
                           show_x_distribution = FALSE,
                           x_distribution_args = list(bins = 20, height = 0.15),
                           data_labels = FALSE,
                           limit_range = FALSE,
                           collapse_group = FALSE,
                           # annotations
                           show_legend = TRUE,
                           show_title = TRUE,
                           show_x_title = TRUE,
                           show_y_title = TRUE,
                           case = NULL,
                           # appearance colors and geoms
                           colors = NULL,
                           alpha = 0.15,
                           dot_size = NULL,
                           dot_alpha = 0.35,
                           dot_shape = NULL,
                           line_size = NULL,
                           jitter = NULL,
                           dodge = 0.25,
                           # appearance theme and axis
                           use_theme = TRUE,
                           log_y = FALSE,
                           connect_lines = FALSE,
                           facets,
                           grid,
                           one_plot = TRUE,
                           n_rows = NULL,
                           verbose = TRUE,
                           sort = c("none", "ascending", "descending"),
                           ...) {
  insight::check_if_installed("ggplot2", reason = "to produce plots of adjusted predictions")
  sort <- match.arg(sort)

  # set some defaults for jittering
  jitter.miss <- missing(jitter)

  if (isTRUE(jitter)) {
    jitter <- 0.2
  } else if (isFALSE(jitter)) {
    jitter <- NULL
  }

  # make sure we have two values, one for horizontal and one for vertical jittering
  if (!is.null(jitter) && length(jitter) == 1 && is.numeric(jitter)) {
    jitter <- c(jitter, jitter)
  }

  y.breaks <- NULL
  y.limits <- NULL

  # is x a factor?
  xif <- attr(x, "x.is.factor", exact = TRUE)
  x_is_factor <- !is.null(xif) && xif == "1"

  # set default size and shape for geoms
  if (is.null(dot_size)) dot_size <- 2
  if (is.null(dot_shape)) dot_shape <- 16
  if (is.null(line_size)) line_size <- 0.7

  if (!missing(grid)) facets <- grid
  if (missing(ci_style) && x_is_factor) ci_style <- "errorbar"
  ci_style <- match.arg(ci_style)
  x_distribution <- .check_x_distribution(show_x_distribution, x_distribution_args)

  # fix axis limits for log-y-scales
  add.args <- list(...)
  if (!("breaks" %in% names(add.args)) && isTRUE(log_y)) {
    y.breaks <- unique(round(log2(pretty(c(min(x$conf.low), max(x$conf.high))))))
    y.breaks[is.nan(y.breaks)] <- NA
    y.breaks[is.infinite(y.breaks)] <- NA
    y.breaks <- 2^y.breaks[!is.na(y.breaks)]
    y.limits <- c(min(y.breaks), max(y.breaks))

    # this is a REALLY sloppy hack to avoid that axis limits are not 0 for
    # log-scale, and that axis limits cover the range of the plotted geoms
    # I think there's a more elegant solution, so please let me know...

    while (y.limits[1] > min(x$conf.low) && y.limits[1] > 1e-5) {
      y.limits[1] <- y.limits[1] / 2
    }
    while (y.limits[2] < max(x$conf.high)) {
      y.limits[2] <- y.limits[2] * 2
    }
  }


  # do we have groups and facets?
  has_groups <- .obj_has_name(x, "group") && length(unique(x$group)) > 1
  has_facets <- .obj_has_name(x, "facet") && length(unique(x$facet)) > 1
  has_panel <- .obj_has_name(x, "panel") && length(unique(x$panel)) > 1
  high_five <- .obj_has_name(x, "grid") && length(unique(x$grid)) > 1

  # special case, for ordinal models where latent = TRUE
  latent_thresholds <- attr(x, "latent_thresholds", exact = TRUE)

  # if we add data points, limit to range
  if (isTRUE(limit_range)) {
    x <- .limit_x_range(x, has_groups, has_facets)
  }

  # partial residuals?
  if (show_residuals) {
    model <- .get_model_object(x)
    if (!is.null(model)) {
      residual_data <- residualize_over_grid(grid = x, model = model)
      attr(x, "residual_data") <- residual_data

      ## TODO for now, we allow no continuous grouping variables for partial residuals
      # it is difficult to match "raw data" values with the specific at-values
      # for continuous variables

      attr(x, "continuous.group") <- FALSE
    } else {
      if (verbose) {
        insight::format_alert("Could not find model object to extract residuals.")
      }
      show_residuals <- FALSE
    }
  }


  # collapse data by random effects?
  if (isTRUE(collapse_group) || (!is.null(collapse_group) && !isFALSE(collapse_group))) {
    if (isTRUE(collapse_group)) {
      # use first random effect
      collapse_group <- NULL
    }
    re_data <- collapse_by_group(
      x,
      model = .get_model_object(x),
      collapse_by = collapse_group,
      residuals = show_residuals
    )
    attr(x, "random_effects_data") <- re_data
    attr(x, "continuous.group") <- FALSE

    # no additional residuals or raw data
    show_data <- show_residuals <- FALSE
    attr(x, "residual_data") <- NULL
  }


  # convert x back to numeric
  if (!is.numeric(x$x)) {
    if (x_is_factor && !.is_numeric_factor(x$x)) {
      levels(x$x) <- seq_len(nlevels(x$x))
    }
    x$x <- .factor_to_numeric(x$x)
  }

  # special solution for polr
  facet_polr <- FALSE
  if (.obj_has_name(x, "response.level") && length(unique(x$response.level)) > 1) {
    has_facets <- TRUE
    facet_polr <- TRUE
  }

  # remember if we have a b/w plot
  is_black_white <- !is.null(colors) && colors[1] == "bw"

  # set default, if argument not specified
  if (has_facets) {
    facets <- TRUE
  } else if (missing(facets) || is.null(facets)) {
    facets <- has_facets
  }

  # facets, but only groups? here the user wants to
  # plot facets for the grouping variable
  facets_grp <- facets && !has_facets

  # set CI to false if we don't have SE and CI
  if ("conf.low" %in% names(which(colSums(is.na(x)) == nrow(x))) || !.obj_has_name(x, "conf.low")) {
    show_ci <- FALSE
  }


  # if we have a numeric variable as facet, also add variable name for more
  # intuitive labelling
  if (facets && (is.numeric(x$facet) || isTRUE(attr(x, "numeric.facet", exact = TRUE)))) {
    x$facet <- sprintf(
      "%s = %g",
      attr(x, "terms", exact = TRUE)[3],
      .factor_to_numeric(x$facet)
    )
  }
  if (has_panel && (is.numeric(x$has_panel) || isTRUE(attr(x, "numeric.panel", exact = TRUE)))) {
    x$panel <- sprintf(
      "%s = %g",
      attr(x, "terms", exact = TRUE)[4],
      .factor_to_numeric(x$panel)
    )
  }

  # one integrated ("patchworked") plot only if we have multiple panels
  if (!high_five) {
    one_plot <- FALSE
  }

  if (one_plot && !requireNamespace("see", quietly = TRUE)) {
    if (verbose) {
      insight::format_alert("Package {see} needed to plot multiple panels in one integrated figure. Please install it by typing `install.packages(\"see\", dependencies = TRUE)` into the console.")
    }
    one_plot <- FALSE
  }

  # prepare arguments for single and multiple plot
  plot_args <- list(
    colors = colors,
    has_groups = has_groups,
    facets_grp = facets_grp,
    facets = facets,
    facet_polr = facet_polr,
    facet_panel = has_panel,
    is_black_white = is_black_white,
    x_is_factor = x_is_factor,
    sort_x = sort,
    alpha = alpha,
    dot_alpha = dot_alpha,
    dodge = dodge,
    show_ci = show_ci,
    ci_style = ci_style,
    dot_size = dot_size,
    dot_shape = dot_shape,
    line_size = line_size,
    connect_lines = connect_lines,
    case = case,
    jitter = jitter,
    jitter.miss = jitter.miss,
    show_data = show_data,
    label.data = data_labels,
    residuals = show_residuals,
    residuals.line = show_residuals_line,
    x_distribution = x_distribution,
    show_title = show_title,
    show_x_title = show_x_title,
    show_y_title = show_y_title,
    log_y = log_y,
    y.breaks = y.breaks,
    y.limits = y.limits,
    use_theme = use_theme,
    latent_thresholds = latent_thresholds,
    verbose = verbose
  )

  if (high_five) {
    panels <- unique(x$grid)
    p <- lapply(seq_along(panels), function(.i) {
      .p <- panels[.i]

      attr(x, "panel.title") <- sprintf(
        "%s = %s",
        attr(x, "terms", exact = TRUE)[5],
        as.character(.p)
      )

      if (one_plot && .i < length(panels)) {
        show_temp_legend <- FALSE
      } else {
        show_temp_legend <- show_legend
      }

      plot_args$x <- x[x$grid == .p, , drop = FALSE]
      plot_args$show_legend <- show_temp_legend
      plot_args$n_rows <- NULL

      pl <- do.call(plot_panel, c(plot_args, list(...)))

      if (one_plot) {
        if (.i < length(panels)) {
          pl <- pl + ggplot2::labs(x = NULL)
        }
        if (.i > 1) {
          pl <- pl + ggplot2::labs(title = NULL)
        }
      }

      pl
    })
  } else {
    plot_args$x <- x
    plot_args$show_legend <- show_legend
    plot_args$n_rows <- n_rows

    p <- do.call(plot_panel, c(plot_args, list(...)))
  }


  if (high_five && one_plot && requireNamespace("see", quietly = TRUE)) {
    do.call(see::plots, list(p, n_rows = n_rows))
  } else {
    p
  }
}


plot_panel <- function(x, colors, has_groups, facets_grp, facets, facet_polr,
                       facet_panel, is_black_white, x_is_factor, alpha, dot_alpha,
                       dodge, show_ci, ci_style, dot_size, dot_shape = NULL,
                       line_size, connect_lines, case, jitter, jitter.miss,
                       show_data, label.data, residuals, residuals.line, show_title,
                       show_x_title, show_y_title, show_legend, log_y, y.breaks,
                       y.limits, use_theme, n_rows = NULL, latent_thresholds,
                       verbose = TRUE, sort_x = "none", x_distribution = NULL, ...) {
  # for plotting, we need to convert groups/facets into factors
  if (.obj_has_name(x, "group") && is.character(x$group)) {
    x$group <- factor(x$group, levels = unique(x$group))
  }
  if (.obj_has_name(x, "facet") && is.character(x$facet)) {
    x$facet <- factor(x$facet, levels = unique(x$facet))
  }
  if (.obj_has_name(x, "panel") && is.character(x$panel)) {
    x$panel <- factor(x$panel, levels = unique(x$panel))
  }
  if (.obj_has_name(x, "response.level") && is.character(x$response.level)) {
    x$response.level <- ordered(x$response.level, levels = unique(x$response.level))
  }

  # when group variable is numeric (like mean +/- SD), we need to preserve
  # numeric values
  continuous_group_colors <- show_data && isTRUE(attr(x, "continuous.group"))
  if (continuous_group_colors) {
    x$group_col <- as.numeric(as.character(x$group))
  } else {
    x$group_col <- x$group
  }

  # base plot, set mappings -----

  plot_data <- x[!is.na(x$x), ]
  single_color <- FALSE

  aes_args <- list(
    x = str2lang("x"),
    y = str2lang("predicted"),
    colour = str2lang("group_col"),
    fill = str2lang("group_col")
  )

  if (has_groups && !facets_grp && is_black_white && x_is_factor) {
    # - we have more than one level/category for the x-axis
    # - x-axis has a categorical predictor
    # - black/white plot is requested, so we use different point shapes
    aes_args$shape <- str2lang("group")
  } else if (has_groups && !facets_grp && is_black_white && !x_is_factor) {
    # - we have more than one level/category (legend)
    # - x-axis is a numeric / continuous predictor
    # - black/white plot is requested, so we use different line types
    aes_args$linetype <- str2lang("group")
  } else if (has_groups && !facets_grp && !is.null(colors) && colors[1] == "gs" && x_is_factor) {
    # - we have more than one level/category (legend)
    # - x-axis is a numeric / continuous predictor
    # - grey scale plot is requested, so we use different shapes
    aes_args$shape <- str2lang("group")
  } else if (has_groups && (is.null(colors) || colors[1] != "bw")) {
    # - we have more than one level/category (legend)
    # - x-axis is either numeric or factor
    # - default color palette is used, so we don't need to map line types or shapes
  } else {
    # - no groups, so we have a single color plot w/o legend
    # - colors are hardcoded inside geom
    aes_args <- list(
      x = str2lang("x"),
      y = str2lang("predicted")
    )
    # we just have one color, so we set different colors inside geom, not as aes
    single_color <- TRUE
  }

  # retain grouping for dodging when the color scale is continuous
  if (x_is_factor && has_groups && continuous_group_colors) {
    aes_args$group <- str2lang("group")
  }

  ggplot_aes <- do.call(ggplot2::aes, args = aes_args)
  p <- ggplot2::ggplot(plot_data, mapping = ggplot_aes)


  # get color values -----

  # we may have shortcuts are "colors", here we retrieve the actual color values
  colors <- .get_colors(
    colors,
    length(unique(stats::na.omit(x$group))),
    isTRUE(attr(x, "continuous.group"))
  )
  if (single_color && length(colors) > 1) {
    single_color <- FALSE
  }

  # plot distribution of x -----

  # get raw data
  rawdat <- attr(x, "rawdata", exact = TRUE)
  if (!is.null(x_distribution)) {
    # y-values of raw data, partial residuals and random effects group data
    # as plotted
    re_data <- attr(x, "random_effects_data", exact = TRUE)
    y_data <- c(
      if (show_data) .prepare_response(x, rawdat)$response,
      if (isTRUE(residuals)) attr(x, "residual_data", exact = TRUE)$predicted,
      if (!is.null(re_data)) {
        if ("response" %in% names(re_data)) re_data$response else re_data$predicted
      }
    )
    # vertical jitter moves points by up to `jitter[2]` data units
    if (!is.null(jitter) && length(y_data) > 0 && is.numeric(jitter) && length(jitter) == 2) {
      y_data <- range(y_data, na.rm = TRUE) + c(-1, 1) * jitter[2]
    }
    p <- .add_x_distribution_to_plot(
      p, x, rawdat, x_is_factor, has_groups, facets_grp, is_black_white,
      log_y, show_ci, y_data, x_distribution$type, x_distribution$args, verbose
    )
  }


  # plot raw data points -----

  if (show_data) {
    p <- .add_raw_data_to_plot(
      p, x, rawdat, label.data, ci_style, dot_alpha, dot_size, dot_shape,
      dodge, jitter, jitter.miss, colors, verbose = verbose
    )
  }


  # plot partial residuals -----

  # get residual data
  residual_data <- attr(x, "residual_data", exact = TRUE)
  if (isTRUE(residuals)) {
    p <- .add_residuals_to_plot(
      p, x, residual_data, residuals.line, ci_style, line_size, dot_alpha,
      dot_size, dot_shape, dodge, jitter, colors, x_is_factor, verbose = verbose
    )
  }


  # plot random effects group data -----

  # get re-group data
  random_effects_data <- attr(x, "random_effects_data", exact = TRUE)
  if (!is.null(random_effects_data)) {
    p <- .add_re_data_to_plot(
      p, x, random_effects_data, dot_alpha, dot_size, dot_shape, dodge,
      jitter, verbose = verbose
    )
  }


  # now plot the geom. we use a smoother for a continuous x, and
  # a point-geom, if x was a factor. In this case, the x-value is still
  # numeric, but we need to plot exact data points between categories
  # and no smoothing across all x-values

  # for x as factor
  if (x_is_factor) {
    plot_geom <- list(
      geom = "point",
      position = ggplot2::position_dodge(width = dodge),
      params = list(size = dot_size)
    )
    # when user provides a single color, we do not use the color-aes.
    # Thus, we need to specify the color directly as argument
    if (single_color) {
      plot_geom$params$colour <- colors
    }
    # classical line
  } else {
    plot_geom <- list(
      geom = "line",
      mapping = do.call(ggplot2::aes, list(group = str2lang("group"))),
      params = list(linewidth = line_size),
      position = "identity"
    )
    # when user provides a single color, we do not use the color-aes.
    # Thus, we need to specify the color directly as argument
    if (single_color) {
      plot_geom$params$colour <- colors
    }
  }
  # add layer
  plot_geom$stat <- "identity"
  p <- p + do.call(ggplot2::layer, plot_geom)


  # connect dots with lines...
  if (x_is_factor && connect_lines) {
    plot_geom <- list(
      geom = "line",
      stat = "identity",
      params = list(linewidth = line_size),
      position = ggplot2::position_dodge(width = dodge)
    )
    # when user provides a single color, we do not use the color-aes.
    # Thus, we need to specify the color directly as argument
    if (single_color) {
      plot_geom$params$colour <- colors
    }
    # add layer
    p <- p + do.call(ggplot2::layer, plot_geom)
  }


  # CI ----

  if (show_ci) {
    # we need to layers here
    plot_geom2 <- NULL

    # for a factor on x-axis, always use error bars
    if (x_is_factor) {
      plot_geom <- list(
        geom = "errorbar",
        stat = "identity",
        mapping = do.call(
          ggplot2::aes,
          list(ymin = str2lang("conf.low"), ymax = str2lang("conf.high"))
        ),
        params = list(width = 0, linewidth = line_size),
        position = ggplot2::position_dodge(width = dodge)
      )
      # when user provides a single color, we do not use the color-aes.
      # Thus, we need to specify the color directly as argument
      if (single_color) {
        plot_geom$params$colour <- colors
      }
      if (ci_style != "errorbar") {
        lt <- switch(ci_style, dash = 2, dot = 3, 2)
        plot_geom$params$linetype <- lt
      }

      # for continuous x, use ribbons by default
    } else if (ci_style == "ribbon") {
      plot_geom <- list(
        geom = "ribbon",
        stat = "identity",
        position = "identity",
        mapping = do.call(
          ggplot2::aes,
          list(
            ymin = str2lang("conf.low"), ymax = str2lang("conf.high"),
            colour = NULL, linetype = NULL, shape = NULL, group = str2lang("group")
          )
        ),
        params = list(alpha = alpha)
      )
      # when user provides a single color, we do not use the color-aes.
      # Thus, we need to specify the color directly as argument
      if (single_color) {
        plot_geom$params$fill <- colors
      }

    } else if (ci_style == "errorbar") {
      plot_geom <- list(
        geom = "point",
        stat = "identity",
        params = list(size = dot_size),
        position = ggplot2::position_dodge(width = dodge)
      )
      plot_geom2 <- list(
        geom = "errorbar",
        stat = "identity",
        mapping = do.call(
          ggplot2::aes,
          list(ymin = str2lang("conf.low"), ymax = str2lang("conf.high"), shape = NULL)
        ),
        params = list(linewidth = line_size, width = 0),
        position = ggplot2::position_dodge(width = dodge)
      )
      # when user provides a single color, we do not use the color-aes.
      # Thus, we need to specify the color directly as argument
      if (single_color) {
        plot_geom$params$colour <- colors
        plot_geom2$params$colour <- colors
      }

    } else {
      lt <- switch(ci_style, dash = 2, dot = 3, 2)
      plot_geom <- list(
        geom = "line",
        stat = "identity",
        position = "identity",
        mapping = do.call(
          ggplot2::aes,
          list(y = str2lang("conf.low"), linetype = NULL)
        ),
        params = list(linetype = lt)
      )
      plot_geom2 <- list(
        geom = "line",
        stat = "identity",
        position = "identity",
        mapping = do.call(
          ggplot2::aes,
          list(y = str2lang("conf.high"), linetype = NULL)
        ),
        params = list(linetype = lt)
      )
      # when user provides a single color, we do not use the color-aes.
      # Thus, we need to specify the color directly as argument
      if (single_color) {
        plot_geom$params$colour <- colors
        plot_geom2$params$colour <- colors
      }
    }
    # add layer(s)
    p <- p + do.call(ggplot2::layer, plot_geom)
    if (!is.null(plot_geom2)) {
      p <- p + do.call(ggplot2::layer, plot_geom2)
    }
  }


  # If we have x-axis-labels, use these to label the axis
  x_lab <- get_x_labels(x, case)

  if (!is.null(x_lab)) {
    p <- .set_plot_x_labels(p, plot_data, x_lab, x_is_factor, sort_x)
  }


  # facets ----

  if (facet_panel) {
    if (facets_grp) {
      # facet groups
      p <- p + ggplot2::facet_grid(panel ~ group, scales = "free_x")
      # remove legends
      p <- p + ggplot2::guides(colour = "none", linetype = "none", shape = "none")
    } else if (facet_polr) {
      p <- p + ggplot2::facet_grid(panel ~ response.level, scales = "free_x")
    } else if (facets) {
      p <- p + ggplot2::facet_grid(panel ~ facet, scales = "free_x")
    }
  } else {
    if (facets_grp) {
      # facet groups
      p <- p + ggplot2::facet_wrap(~group, scales = "free_x", nrow = n_rows)
      # remove legends
      p <- p + ggplot2::guides(colour = "none", linetype = "none", shape = "none")
    } else if (facet_polr) {
      p <- p + ggplot2::facet_wrap(~response.level, scales = "free_x", nrow = n_rows)
    } else if (facets) {
      p <- p + ggplot2::facet_wrap(~facet, scales = "free_x", nrow = n_rows)
    }
  }


  # add latent_thresholds ----

  if (!is.null(latent_thresholds)) {
    p <- p + ggplot2::geom_hline(
      yintercept = unname(latent_thresholds),
      linetype = "dotted",
      colour = "black",
      alpha = 0.3
    ) + ggplot2::annotate(
      geom = "text",
      x = 0.5,
      y = unname(latent_thresholds) + 0.2,
      label = names(latent_thresholds),
      alpha = 0.6
    )
  }


  # set colors ----

  if (isTRUE(show_data) && isTRUE(attr(x, "continuous.group"))) {
    group_breaks <- as.numeric(levels(x$group))
    color_limits <- range(c(rawdat$group_col, x$group_col))
    color_span <- diff(color_limits)
    color_values <- if (length(colors) == length(group_breaks) && is.finite(color_span) && color_span > 0) {
      (group_breaks - color_limits[1L]) / color_span
    }
    p <- p +
      ggplot2::scale_color_gradientn(
        colors = colors,
        values = color_values,
        aesthetics = c("colour", "fill"),
        guide = "legend",
        breaks = group_breaks,
        limits = color_limits
      )
  } else {
    p <- p +
      ggplot2::scale_color_manual(values = colors, aesthetics = c("colour", "fill"))
  }


  # show/hide titles ----

  if (!show_title) attr(x, "title") <- NULL
  if (!show_title) attr(x, "n.trials") <- NULL
  if (!show_x_title) attr(x, "x.title") <- NULL
  if (!show_y_title) attr(x, "y.title") <- NULL


  # set axis titles ----

  p <- p + ggplot2::labs(
    title = get_title(x, case),
    x = get_x_title(x, case),
    y = get_y_title(x, case),
    fill = NULL,
    subtitle = get_sub_title(x)
  )

  if (has_groups && show_legend)
    p <- p + ggplot2::labs(
      colour = get_legend_title(x, case),
      linetype = get_legend_title(x, case),
      shape = get_legend_title(x, case)
    )


  # no legend for fill-aes ----

  p <- p +
    ggplot2::guides(fill = "none", label = "none") +
    ggplot2::labs(label = NULL)

  if (is_black_white) {
    p <- p +
      ggplot2::guides(colour = "none", fill = "none", label = "none") +
      ggplot2::labs(colour = NULL, fill = NULL, label = NULL)
  }


  # show or hide legend -----

  if (!show_legend) {
    p <- p + ggplot2::labs(
      colour = NULL,
      linetype = NULL,
      shape = NULL,
      label = NULL
    ) + ggplot2::guides(colour = "none", linetype = "none", shape = "none", label = "none")
  }


  # for binomial family, fix coord ----

  if (attr(x, "logistic", exact = TRUE) == "1" && attr(x, "is.trial", exact = TRUE) == "0") {
    if (log_y) {
      if (is.null(y.breaks)) {
        p <- p + ggplot2::scale_y_log10(labels = .percents, ...)
      } else {
        p <- p + ggplot2::scale_y_log10(labels = .percents, breaks = y.breaks, limits = y.limits, ...)
      }
    } else {
      p <- p + ggplot2::scale_y_continuous(labels = .percents, ...)
    }
  } else if (log_y) {
    if (is.null(y.breaks)) {
      p <- p + ggplot2::scale_y_log10(...)
    } else {
      p <- p + ggplot2::scale_y_log10(breaks = y.breaks, limits = y.limits, ...)
    }
  } else {
    p <- p + ggplot2::scale_y_continuous(...)
  }

  # tweak theme
  if (use_theme) {
    p <- p + theme_ggeffects()
  }

  suppressWarnings(p)
}


#' @export
plot.ggalleffects <- function(x,
                              # uncertainty
                              show_ci = TRUE,
                              ci_style = c("ribbon", "errorbar", "dash", "dot"),
                              # data points
                              show_data = FALSE,
                              show_residuals = FALSE,
                              show_residuals_line = FALSE,
                              data_labels = FALSE,
                              limit_range = FALSE,
                              collapse_group = FALSE,
                              # annotations
                              show_legend = TRUE,
                              show_title = TRUE,
                              show_x_title = TRUE,
                              show_y_title = TRUE,
                              case = NULL,
                              # appearance colors and geoms
                              colors = NULL,
                              alpha = 0.15,
                              dot_alpha = 0.35,
                              jitter = NULL,
                              dodge = 0.25,
                              dot_size = NULL,
                              line_size = NULL,
                              # appearance theme and axis
                              use_theme = TRUE,
                              log_y = FALSE,
                              connect_lines = FALSE,
                              facets,
                              grid,
                              one_plot = TRUE,
                              verbose = TRUE,
                              ...) {

  if (!missing(grid)) facets <- grid
  if (missing(facets)) facets <- NULL

  ci_style <- match.arg(ci_style)

  # compose base arguments
  my_args <- list(
    show_ci = show_ci,
    ci_style = ci_style,
    facets = FALSE,
    show_data = show_data,
    data_labels = data_labels,
    limit_range = limit_range,
    show_residuals = show_residuals,
    show_residuals_line = show_residuals_line,
    collapse_group = collapse_group,
    colors = colors,
    alpha = alpha,
    dodge = dodge,
    use_theme = use_theme,
    dot_alpha = dot_alpha,
    jitter = jitter,
    log_y = log_y,
    case = case,
    show_legend = show_legend,
    show_title = show_title,
    show_x_title = show_x_title,
    show_y_title = show_y_title,
    dot_size = dot_size,
    line_size = line_size,
    connect_lines = connect_lines,
    one_plot = one_plot,
    verbose = verbose
  )
  my_args <- c(my_args, list(...))

  if (length(x) == 1) {
    x <- x[[1]]
    do.call(graphics::plot, c(list(x), my_args))
  } else if (isTRUE(facets)) {
    # merge all effect-data frames into one
    dat <- get_complete_df(x)

    rawdat <- suppressWarnings(
      do.call(rbind, lapply(x, function(d) {
        tmp <- attr(d, "rawdata")
        tmp$group <- d$group[1]
        tmp
      }))
    )
    # copy raw data
    attr(dat, "rawdata") <- rawdat
    # set various attributes
    attr(dat, "x.is.factor") <- attr(x[[1]], "x.is.factor", exact = TRUE)
    attr(dat, "family") <- attr(x[[1]], "family", exact = TRUE)
    attr(dat, "link") <- attr(x[[1]], "link", exact = TRUE)
    attr(dat, "logistic") <- attr(x[[1]], "logistic", exact = TRUE)
    attr(dat, "fitfun") <- attr(x[[1]], "fitfun", exact = TRUE)

    do.call(graphics::plot, c(list(x = dat), my_args))
  } else {
    lapply(x, function(.x) {
      do.call(graphics::plot, c(list(x = .x), my_args))
    })
  }
}


#' @export
plot.see_equivalence_test_ggeffects <- function(x,
                                                size_point = 0.7,
                                                rope_color = "#0171D3",
                                                rope_alpha = 0.2,
                                                show_intercept = FALSE,
                                                n_columns = 1,
                                                ...) {
  insight::check_if_installed("ggplot2")
  .rope <- c(x$ROPE_low[1], x$ROPE_high[1])

  # check for user defined arguments

  fill.color <- c("#CD423F", "#018F77", "#FCDA3B")
  legend.title <- "Decision on H0"
  x.title <- NULL

  fill.color <- fill.color[sort(unique(match(x$ROPE_Equivalence, c("Accepted", "Rejected", "Undecided"))))]

  add.args <- match.call(expand.dots = FALSE)[["..."]]
  if ("colors" %in% names(add.args)) fill.color <- eval(add.args[["colors"]])
  if ("x.title" %in% names(add.args)) x.title <- eval(add.args[["x.title"]])
  if ("legend.title" %in% names(add.args)) legend.title <- eval(add.args[["legend.title"]])
  if ("labels" %in% names(add.args)) plot_labels <- eval(add.args[["labels"]])

  rope.line.alpha <- 1.25 * rope_alpha
  if (rope.line.alpha > 1) rope.line.alpha <- 1

  # make sure we have standardized column names for parameters and estimates
  parameter_columns <- attributes(x)$parameter_columns
  estimate_columns <- which(colnames(x) %in% c("Estimate", "Slope", "Predicted", "Contrast"))
  colnames(x)[estimate_columns[1]] <- "Estimate"

  if (length(parameter_columns) > 1) {
    x$Parameter <- unname(apply(x[parameter_columns], MARGIN = 1, toString))
  } else {
    x$Parameter <- x[[parameter_columns]]
  }

  p <- ggplot2::ggplot(
    x,
    mapping = do.call(
      ggplot2::aes,
      list(
        y = str2lang("Parameter"),
        x = str2lang("Estimate"),
        xmin = str2lang("CI_low"),
        xmax = str2lang("CI_high"),
        colour = str2lang("ROPE_Equivalence")
      )
    )
  ) +
    ggplot2::annotate(
      "rect",
      xmin = .rope[1],
      xmax = .rope[2],
      ymin = 0,
      ymax = Inf,
      fill = rope_color,
      alpha = (rope_alpha / 3)
    ) +
    ggplot2::geom_vline(
      xintercept = .rope,
      linetype = "dashed",
      colour = rope_color,
      linewidth = 0.8,
      alpha = rope.line.alpha
    ) +
    ggplot2::geom_vline(
      xintercept = 0,
      colour = rope_color,
      linewidth = 0.8,
      alpha = rope.line.alpha
    ) +
    ggplot2::geom_pointrange(size = size_point) +
    ggplot2::scale_colour_manual(values = fill.color) +
    ggplot2::labs(y = x.title, x = NULL, colour = legend.title) +
    ggplot2::theme(legend.position = "bottom") +
    ggplot2::scale_y_discrete()

  p
}


# helper ---------------------------------------------------------------------

#' @keywords internal
.percents <- function(x) {
  insight::format_value(x = x, as_percent = TRUE, digits = 0)
}


.set_plot_x_labels <- function(plot, plot_data, x_lab, x_is_factor, sort_x) {
  x_breaks <- unique(plot_data$x)
  if (x_is_factor && sort_x != "none") {
    predictions <- split(plot_data$predicted, factor(plot_data$x, levels = x_breaks))
    medians <- vapply(predictions, stats::median, numeric(1), na.rm = TRUE)
    if (sort_x == "descending") medians <- -medians
    order_x <- order(medians, x_breaks)
    ordered_breaks <- x_breaks[order_x]
    x_breaks <- sort(x_breaks)
    x_lab <- x_lab[order_x]

    reorder_x <- function(values) {
      positions <- match(values$x, ordered_breaks)
      matched <- !is.na(positions)
      values$x[matched] <- x_breaks[positions[matched]]
      values
    }

    plot$data <- reorder_x(plot$data)
    for (i in seq_along(plot$layers)) {
      layer_data <- plot$layers[[i]]$data
      if (is.data.frame(layer_data) && .obj_has_name(layer_data, "x")) {
        plot$layers[[i]]$data <- reorder_x(layer_data)
      }
    }
  }

  plot + ggplot2::scale_x_continuous(breaks = x_breaks, labels = x_lab)
}



# Response as plotted by `.add_raw_data_to_plot()`: numeric (binary responses
# start at 0) and, for models with a fixed offset, rescaled to the offset value.
.prepare_response <- function(x, rawdat) {
  if (is.null(rawdat)) {
    return(rawdat)
  }
  # recode binary response to numeric? if so, make sure it starts with 0
  lowest <- if (identical(attributes(x)$logistic, "1")) 0 else NULL
  rawdat$response <- .factor_to_numeric(rawdat$response, lowest = lowest)

  # transform response when offset is used, to match predictions
  offset_term <- attr(x, "offset", exact = TRUE)
  if (!is.null(offset_term)) {
    fixed_offset <- attributes(x)$condition
    if (offset_term %in% names(fixed_offset)) {
      fixed_value <- fixed_offset[[offset_term]]
      offset_values <- attributes(x)$offset_values
      rawdat$response <- (rawdat$response / offset_values) * fixed_value
    }
  }
  rawdat
}


# Distribution of the x-axis predictor in a band below the plotted y-range,
# as a histogram (`geom_rect()`) or a density (`geom_ribbon()`). Counts and
# densities are computed from the raw data inside the plotted x-range.
# `y_data` are the plotted y-values of raw data, partial residuals and random
# effects group data, widened by `jitter[2]` for vertical jitter, so that the
# band does not overlap them.
.add_x_distribution_to_plot <- function(p, x, rawdat, x_is_factor, has_groups,
                                        facets_grp, is_black_white, log_y,
                                        show_ci, y_data, type, args,
                                        verbose = TRUE) {
  skip <- function(msg) {
    if (verbose) insight::format_alert(msg)
    p
  }
  msg <- .x_distribution_check(x, rawdat, x_is_factor, log_y)
  if (!is.null(msg)) {
    return(skip(msg))
  }
  x_range <- range(x$x, na.rm = TRUE)
  rawdat <- .x_distribution_rawdata(rawdat, x_range)
  if (nrow(rawdat) == 0 || length(unique(rawdat$x)) < 2) {
    return(skip("Not enough distinct x-values inside the plotted range to show a distribution."))
  }
  sp <- .x_distribution_split(x, rawdat)
  rawdat <- sp$rawdat
  split_by <- sp$split_by
  if (nrow(rawdat) == 0) {
    return(skip("Raw data do not match the groups in the plot. No distribution is shown."))
  }

  # y-range of everything that is plotted
  y_values <- c(x$predicted, y_data)
  if (isTRUE(show_ci) && .obj_has_name(x, "conf.low")) {
    y_values <- c(y_values, x$conf.low, x$conf.high)
  }
  y_range <- range(y_values, na.rm = TRUE)
  y_span <- diff(y_range)
  if (!is.finite(y_span) || y_span == 0) {
    return(skip("The y-range is empty. No distribution is shown."))
  }
  # the band is placed below the plotted range, the y-axis is extended
  band <- c(min = y_range[1] - args$height * y_span, height = args$height * y_span)

  group_levels <- split_by$group$levels
  n_groups <- length(group_levels)
  has_group_split <- n_groups > 1
  # one grey level per group for black/white plots
  fills <- if (has_group_split && is_black_white) {
    grDevices::gray.colors(n_groups, start = 0.1, end = 0.7)
  }

  cells <- data.frame(row = seq_len(nrow(rawdat)))
  for (v in names(split_by)) {
    cells[[v]] <- factor(split_by[[v]]$label, levels = split_by[[v]]$levels)
  }

  if (identical(type, "histogram")) {
    ld <- .x_distribution_histogram(
      rawdat, cells, x_range, round(args$bins), band, group_levels, has_group_split && !facets_grp
    )
  } else {
    ld <- .x_distribution_density(rawdat, cells, x_range, band, names(split_by))
    if (is.null(ld)) {
      return(skip("Not enough distinct x-values per group to show a density. No distribution is shown."))
    }
  }
  layer_data <- ld$data
  aes_args <- stats::setNames(lapply(ld$mapping, str2lang), ld$mapping)
  fill_args <- list(fill = "grey50")
  if (has_group_split) {
    layer_data$group_col <- factor(layer_data$group, levels = group_levels)
    if (is.null(fills)) {
      aes_args$fill <- str2lang("group_col")
      fill_args <- list()
    } else {
      fill_args <- list(fill = fills[as.integer(layer_data$group_col)])
    }
    # facet column must be named like the column used by the plot's facets
    layer_data$group <- layer_data$group_col
  }
  if (identical(type, "density")) {
    aes_args$group <- str2lang("cell")
  }
  keep <- c(ld$mapping, "n", "cell", "group_col", names(split_by))
  layer_data <- layer_data[, intersect(keep, names(layer_data)), drop = FALSE]

  p + do.call(
    ld$geom,
    c(
      list(
        data = layer_data, mapping = do.call(ggplot2::aes, aes_args),
        inherit.aes = FALSE, alpha = 0.3, colour = NA, show.legend = FALSE
      ),
      fill_args
    )
  )
}


# returns a message if no distribution can be shown, else NULL
.x_distribution_check <- function(x, rawdat, x_is_factor, log_y) {
  if (x_is_factor) {
    return("`show_x_distribution` requires a numeric variable on the x-axis. No distribution is shown.")
  }
  if (is.null(rawdat) || !is.numeric(rawdat$x)) {
    return("`show_x_distribution` requires raw data, which are not available for this model. No distribution is shown.") # nolint
  }
  if (isTRUE(log_y)) {
    return("`show_x_distribution` is not available for `log_y = TRUE`. No distribution is shown.")
  }
  NULL
}


# raw data inside the plotted x-range. The predicted values are rounded, so
# the range is widened by a small tolerance
.x_distribution_rawdata <- function(rawdat, x_range) {
  rawdat <- rawdat[!is.na(rawdat$x), , drop = FALSE]
  tol <- 1e-3 * diff(x_range)
  rawdat[rawdat$x >= x_range[1] - tol & rawdat$x <= x_range[2] + tol, , drop = FALSE]
}


# map raw-data labels of a grouping variable to the labels in the plot data.
# Numeric facets / panels are labelled "term = value" in the plot data.
.x_distribution_labels <- function(raw, plot_values) {
  lev <- unique(as.character(plot_values))
  key <- sub("^.* = ", "", lev)
  idx <- match(as.character(raw), lev)
  idx2 <- match(as.character(raw), key)
  idx[is.na(idx)] <- idx2[is.na(idx)]
  list(label = lev[idx], levels = lev)
}


# variables that split the distribution. A variable is used only if the plot
# shows more than one level of it and all raw-data labels can be matched
.x_distribution_split <- function(x, rawdat) {
  split_by <- list()
  for (v in c("group", "facet", "panel")) {
    has_levels <- .obj_has_name(x, v) && .obj_has_name(rawdat, v) && length(unique(stats::na.omit(x[[v]]))) > 1
    if (!has_levels || (identical(v, "group") && isTRUE(attr(x, "continuous.group")))) {
      next
    }
    m <- .x_distribution_labels(rawdat[[v]], x[[v]])
    # raw data may contain groups that are not shown
    if (identical(v, "group")) {
      rawdat <- rawdat[!is.na(m$label), , drop = FALSE]
      m$label <- m$label[!is.na(m$label)]
    }
    if (!anyNA(m$label)) {
      split_by[[v]] <- m
    }
  }
  list(rawdat = rawdat, split_by = split_by)
}


# bars of groups are drawn side by side inside each bin, unless the groups
# are shown as facets
.x_distribution_histogram <- function(rawdat, cells, x_range, bins, band, group_levels, side_by_side) {
  breaks <- seq(x_range[1], x_range[2], length.out = bins + 1)
  cells$bin <- pmin(pmax(findInterval(rawdat$x, breaks, rightmost.closed = TRUE), 1L), bins)
  counts <- as.data.frame(table(cells[setdiff(names(cells), "row")]), responseName = "n", stringsAsFactors = FALSE)
  counts$bin <- as.integer(as.character(counts$bin))
  counts <- counts[counts$n > 0, , drop = FALSE]
  width <- diff(breaks)[1]
  n_slots <- if (side_by_side) length(group_levels) else 1
  bar_slot <- if (n_slots > 1) match(as.character(counts$group), group_levels) - 1 else 0
  counts$xmin <- breaks[counts$bin] + bar_slot * width / n_slots
  counts$xmax <- counts$xmin + width / n_slots
  counts$ymin <- band[["min"]]
  counts$ymax <- band[["min"]] + band[["height"]] * counts$n / max(counts$n)
  list(
    data = counts, mapping = c("xmin", "xmax", "ymin", "ymax"), geom = ggplot2::geom_rect
  )
}


# one density per cell (combination of group, facet and panel)
.x_distribution_density <- function(rawdat, cells, x_range, band, key_cols) {
  key_cols <- intersect(key_cols, names(cells))
  cell_id <- if (length(key_cols) > 0) {
    do.call(paste, c(lapply(cells[key_cols], as.character), sep = "\r"))
  } else {
    rep("all", nrow(cells))
  }
  pieces <- lapply(split(seq_len(nrow(cells)), cell_id), function(i) {
    vals <- rawdat$x[i]
    if (length(unique(vals)) < 2) {
      return(NULL)
    }
    d <- stats::density(vals, from = x_range[1], to = x_range[2], n = 128)
    out <- data.frame(x = d$x, value = d$y * length(vals))
    for (v in key_cols) out[[v]] <- cells[[v]][i[1]]
    out$cell <- cell_id[i[1]]
    out
  })
  layer_data <- do.call(rbind, pieces)
  if (is.null(layer_data)) {
    return(NULL)
  }
  layer_data$ymin <- band[["min"]]
  layer_data$ymax <- band[["min"]] + band[["height"]] * layer_data$value / max(layer_data$value)
  list(data = layer_data, mapping = c("x", "ymin", "ymax"), geom = ggplot2::geom_ribbon)
}

# normalise `show_x_distribution` and `x_distribution_args`
.check_x_distribution <- function(show, args) {
  if (is.null(show) || isFALSE(show)) {
    return(NULL)
  }
  if (isTRUE(show)) {
    show <- "histogram"
  }
  if (!is.character(show) || length(show) != 1 || !show %in% c("histogram", "density")) {
    insight::format_error("`show_x_distribution` must be `FALSE`, `TRUE`, `\"histogram\"` or `\"density\"`.")
  }
  defaults <- list(bins = 20, height = 0.15)
  if (!is.list(args) || (length(args) > 0 && (is.null(names(args)) || !all(names(args) %in% names(defaults))))) {
    insight::format_error("`x_distribution_args` must be a named list with the elements `bins` and `height`.")
  }
  args <- utils::modifyList(defaults, args)
  if (!is.numeric(args$bins) || length(args$bins) != 1 || is.na(args$bins) || args$bins < 1) {
    insight::format_error("`x_distribution_args$bins` must be a single positive number.")
  }
  if (!is.numeric(args$height) || length(args$height) != 1 || is.na(args$height) ||
        args$height <= 0 || args$height > 1) {
    insight::format_error("`x_distribution_args$height` must be a single number between 0 and 1.")
  }
  list(type = show, args = args)
}


.limit_x_range <- function(x, has_groups, has_facets) {
  raw_data <- attr(x, "rawdata", exact = TRUE)
  if (!is.null(raw_data)) {
    if (has_groups && has_facets) {
      ranges <- lapply(
        split(raw_data, list(raw_data$group, raw_data$facet)),
        function(i) range(i$x, na.rm = TRUE)
      )
      for (i in unique(raw_data$group)) {
        for (j in unique(raw_data$facet)) {
          if (any(is.infinite(ranges[[paste0(i, ".", j)]]))) {
            remove_indices <- x$group == i & x$facet == j
            x$x[remove_indices] <- NA
          } else {
            remove_indices <- x$group == i & x$facet == j & x$x < ranges[[paste0(i, ".", j)]][1]
            x$x[remove_indices] <- NA
            remove_indices <- x$group == i & x$facet == j & x$x > ranges[[paste0(i, ".", j)]][2]
            x$x[remove_indices] <- NA
          }
        }
      }
    } else if (has_groups) {
      ranges <- lapply(
        split(raw_data, raw_data$group),
        function(i) range(i$x, na.rm = TRUE)
      )
      for (i in names(ranges)) {
        remove_indices <- x$group == i & x$x < ranges[[i]][1]
        x$x[remove_indices] <- NA
        remove_indices <- x$group == i & x$x > ranges[[i]][2]
        x$x[remove_indices] <- NA
      }
    } else {
      remove_indices <- x$x < min(raw_data$x, na.rm = TRUE) | x$x > max(raw_data$x, na.rm = TRUE)
      x$x[remove_indices] <- NA
    }
  }
  x
}


#' @keywords internal
.add_raw_data_to_plot <- function(p, x, rawdat, label.data, ci_style, dot_alpha,
                                  dot_size, dot_shape, dodge, jitter, jitter.miss,
                                  colors, verbose = TRUE) {
  insight::check_if_installed("ggplot2", reason = "to produce plots of adjusted predictions")

  # we need an own aes for this
  # we plot rawdata first, so it doesn't overlay the
  # dots / lines for marginal effects

  if (!is.null(rawdat)) {
    # numeric response, rescaled when an offset is fixed
    rawdat <- .prepare_response(x, rawdat)

    # check if we have a group-variable with at least two groups
    if (.obj_has_name(rawdat, "group")) {

      # we need to make sure that scale of raw data matches scale of predictions
      if (isTRUE(attr(x, "continuous.group"))) {
        rawdat$group_col <- as.numeric(as.character(rawdat$group))
      } else {
        rawdat$group_col <- rawdat$group
      }

      rawdat$group <- as.factor(rawdat$group)
      grps <- .n_distinct(rawdat$group) > 1
    } else {
      grps <- FALSE
    }

    # check if we have only selected values for groups, in this case
    # filter raw data to match grouping colours
    if (grps && isFALSE(attr(x, "continuous.group")) && .n_distinct(rawdat$group) > .n_distinct(x$group)) {
      rawdat <- rawdat[which(rawdat$group %in% x$group), , drop = FALSE]
    }

    aes_args <- list(
      x = str2lang("x"),
      y = str2lang("response")
    )
    # if we have groups, add colour aes, to map raw data to grouping variable
    if (grps) {
      aes_args$colour <- str2lang("group_col")
    } else if (ci_style == "errorbar") {
      aes_args$fill <- str2lang("group_col")
    }
    mp <- do.call(ggplot2::aes, aes_args)

    # no jitter? Tell user about overlap
    if ((is.null(jitter) || isTRUE(all(jitter == 0))) && verbose) {
      insight::format_alert("Data points may overlap. Use the `jitter` argument to add some amount of random variation to the location of data points and avoid overplotting.") # nolint
    }

    # base geom
    plot_geom <- list(
      geom = "point",
      stat = "identity",
      position = "identity",
      data = rawdat,
      mapping = mp,
      show.legend = FALSE,
      inherit.aes = FALSE,
      params = list(
        alpha = dot_alpha,
        size = dot_size,
        shape = dot_shape
      )
    )

    # for binary response, no jittering by default
    if (attr(x, "logistic", exact = TRUE) != "1" || !jitter.miss || !is.null(jitter)) {
      # no jitter desired?
      if (is.null(jitter) || isTRUE(all(jitter == 0))) {
        jitter <- c(0, 0)
      }
      if (ci_style == "errorbar") {
        # if we have error bars, these are dodged, so we need to dodge the
        # data points as well
        plot_geom$position <- ggplot2::position_jitterdodge(
          jitter.width = jitter[1],
          jitter.height = jitter[2],
          dodge.width = dodge
        )
        if (!grps) {
          plot_geom$params$colour <- colors[1]
        }
      } else {
        # for ribbons, we have no dodged position, so just add
        # some jitter to the data points
        plot_geom$position <- ggplot2::position_jitter(
          width = jitter[1],
          height = jitter[2]
        )
      }
    }
    # add layer(s)
    p <- p + do.call(ggplot2::layer, plot_geom)

    if (label.data) {
      aes_args <- list(
        x = str2lang("x"),
        y = str2lang("response"),
        label = str2lang("rowname")
      )
      if (grps) {
        aes_args$colour <- str2lang("group_col")
      }
      mp2 <- do.call(ggplot2::aes, aes_args)

      if (insight::check_if_installed("ggrepel", quietly = TRUE)) {
        p <- p + ggrepel::geom_text_repel(
          data = rawdat,
          mapping = mp2,
          alpha = dot_alpha,
          show.legend = FALSE,
          inherit.aes = FALSE
        )
      } else {
        p <- p + ggplot2::geom_text(
          data = rawdat,
          mapping = mp2,
          alpha = dot_alpha,
          show.legend = FALSE,
          inherit.aes = FALSE
        )
      }
    }
  } else if (verbose) {
    message("Raw data not available.")
  }

  p
}


#' @keywords internal
.add_residuals_to_plot <- function(p, x, residuals, residuals.line, ci_style,
                                   line_size, dot_alpha, dot_size, dot_shape,
                                   dodge, jitter, colors, x_is_factor,
                                   verbose = TRUE) {
  insight::check_if_installed("ggplot2", reason = "to produce plots of adjusted predictions")

  if (!is.null(residuals)) {
    # if we have a categorical x, we may need to reorder values, e.g. if we
    # have a reference level that results in non-alphabetical order of levels, see #288
    if (x_is_factor) {
      xlab <- attributes(x)$x.axis.labels
      # check if labels of original data is also present for residuals, and if
      # labels are not sorted - then resort x-values of residuals
      if (!is.null(xlab) && all(xlab %in% residuals$x) && is.unsorted(xlab)) {
        residuals$x <- datawizard::recode_values(
          residuals$x,
          recode = as.list(stats::setNames(xlab, sort(xlab)))
        )
      }
    }

    # make sure x on x-axis is on same scale
    if (is.numeric(x$x) && !is.numeric(residuals$x)) {
      residuals$x <- .factor_to_numeric(residuals$x)
    }

    residuals$facet <- NULL
    residuals$panel <- NULL

    # check if we have a group-variable with at least two groups
    if (.obj_has_name(residuals, "group")) {

      if (isTRUE(attr(x, "continuous.group")) && is.numeric(x$group)) {
        residuals$group_col <- as.numeric(as.character(residuals$group))
      } else {
        residuals$group_col <- as.factor(residuals$group)
      }

      residuals$group <- as.factor(residuals$group)
      grps <- .n_distinct(residuals$group) > 1
    } else {
      grps <- FALSE
    }

    # check if we have only selected values for groups, in this case
    # filter raw data to match grouping colours
    if (grps && isFALSE(attr(x, "continuous.group")) && .n_distinct(residuals$group) > .n_distinct(x$group)) {
      residuals <- residuals[which(residuals$group %in% x$group), , drop = FALSE]
    }

    # if we have groups, add colour aes, to map raw data to grouping variable
    aes_args <- list(x = str2lang("x"), y = str2lang("predicted"))
    if (grps) {
      aes_args$colour <- str2lang("group_col")
    }
    mp <- do.call(ggplot2::aes, aes_args)

    # base geom
    plot_geom <- list(
      geom = "point",
      position = "identity",
      stat = "identity",
      mapping = mp,
      data = residuals,
      show.legend = FALSE,
      inherit.aes = FALSE,
      params = list(size = dot_size, alpha = dot_alpha, shape = dot_shape)
    )

    if (is.null(jitter) && verbose) {
      insight::format_alert("Data points may overlap. Use the `jitter` argument to add some amount of random variation to the location of data points and avoid overplotting.")
    }

    # add jitter, if requested
    if (!is.null(jitter)) {
      plot_geom$position <- ggplot2::position_jitter(
        width = jitter[1],
        height = jitter[2]
      )
    }

    # add layer
    p <- p + do.call(ggplot2::layer, plot_geom)

    if (isTRUE(residuals.line)) {
      p <- p + ggplot2::geom_smooth(
        data = residuals,
        mapping = mp,
        method = "loess",
        inherit.aes = FALSE,
        linewidth = line_size,
        se = FALSE
      )
    }

  } else if (verbose) {
    message("Partial residuals not available.")
  }

  p
}


#' @keywords internal
.add_re_data_to_plot <- function(p, x, random_effects_data, dot_alpha, dot_size,
                                 dot_shape, dodge, jitter, verbose = TRUE) {
  insight::check_if_installed("ggplot2", reason = "to produce plots of adjusted predictions")

  # make sure x on x-axis is on same scale
  if (is.numeric(x$x) && !is.numeric(random_effects_data$x)) {
    random_effects_data$x <- .factor_to_numeric(random_effects_data$x)
  }

  # make sure group_col from legend is on same scale
  if (!is.null(x$group_col) && is.factor(x$group_col) && !is.factor(random_effects_data$group_col)) {
    random_effects_data$group_col <- as.factor(random_effects_data$group_col)
  }

  # if we have groups, add colour aes, to map raw data to grouping variable
  aes_args <- list(x = str2lang("x"), colour = str2lang("group_col"))
  if ("response" %in% names(random_effects_data)) {
    aes_args$y <- str2lang("response")
  } else {
    aes_args$y <- str2lang("predicted")
  }
  mp <- do.call(ggplot2::aes, aes_args)

  # base geom
  plot_geom <- list(
    geom = "point",
    stat = "identity",
    mapping = mp,
    data = random_effects_data,
    show.legend = FALSE,
    inherit.aes = FALSE,
    params = list(size = dot_size, alpha = dot_alpha, shape = dot_shape)
  )

  if (is.null(jitter) && verbose) {
    insight::format_alert("Data points may overlap. Use the `jitter` argument to add some amount of random variation to the location of data points and avoid overplotting.") # nolint
  }

  # add jitter, if requested
  if (is.null(jitter)) {
    plot_geom$position <- ggplot2::position_dodge(width = dodge)
  } else {
    plot_geom$position <- ggplot2::position_jitter(
      width = jitter[1],
      height = jitter[2]
    )
  }

  # add layer
  p + do.call(ggplot2::layer, plot_geom)
}


#' @keywords internal
.get_model_object <- function(x = NULL, name = NULL) {
  if (!is.null(name)) {
    obj_name <- name
  } else {
    obj_name <- attr(x, "model.name", exact = TRUE)
  }
  .model_obj <- NULL
  if (!is.null(obj_name)) {
    obj <- str2lang(obj_name)
    .model_obj <- .safe(get(obj_name, envir = parent.frame()))
    if (is.null(.model_obj)) {
      .model_obj <- .safe(get(obj_name, envir = globalenv()))
    }
    if (is.null(.model_obj)) {
      .model_obj <- .safe(dynGet(obj_name, ifnotfound = NULL))
    }
    if (is.null(.model_obj)) {
      .model_obj <- .safe(.dynEval(obj, ifnotfound = NULL))
    }
    # we may have a list of models, which are accessed via "modellist$model"
    # or "modellist[["model"]]"
    if (is.null(.model_obj) && grepl("\\$|\\[", obj_name)) {
      .model_obj <- .safe(eval(obj))
      if (is.null(.model_obj)) {
        .model_obj <- .safe(.dynEval(obj, ifnotfound = NULL))
      }
    }
  }
  .model_obj
}


.deprecated_warning <- function(old, new) {
  insight::format_warning(paste0("Argument `", old, "` is deprecated and will be removed in the future. Please use `", new, "` instead.")) # nolint
}
