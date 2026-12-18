skip_on_os(c("mac", "solaris"))
skip_if_not_installed("MASS")
skip_if_not_installed("emmeans")

test_that("handle transformed offset terms", {
  newdata <- data.frame(
    y = c(602, 38, 616, 256, 21, 723, 245, 176, 89, 1614, 31, 27, 313, 251, 345),
    x = c(31, 35, 21, 30, 37, 26, 45, 21, 74, 27, 37, 37, 31, 37, 25),
    offset_1 = c(72, 50, 31, 30, 16, 25, 75, 16, 78, 40, 68, 25, 71, 52, 17)
  )
  moff <- MASS::glm.nb(y ~ x + offset(log(offset_1)), data = newdata)

  expect_message(
    {
      out1 <- ggpredict(moff, "x")
    },
    regex = "transformed offset"
  )
  out2 <- ggpredict(moff, "x", condition = c(offset_1 = 1))
  out3 <- ggpredict(moff, "x", condition = c(offset_1 = 2))

  expect_equal(
    head(out1$predicted),
    c(792.28838, 613.37035, 575.35071, 539.68771, 445.4225, 417.81307),
    tolerance = 1e-4
  )
  expect_equal(
    head(out2$predicted),
    c(17.84433, 13.81465, 12.95835, 12.15513, 10.03204, 9.4102),
    tolerance = 1e-4
  )
  expect_equal(
    head(out3$predicted),
    c(35.68867, 27.6293, 25.9167, 24.31026, 20.06408, 18.82041),
    tolerance = 1e-4
  )
  expect_identical(attributes(out1)$offset, "offset_1")
  expect_identical(attributes(out2)$offset, "offset_1")
  expect_identical(attributes(out3)$offset, "offset_1")

  expect_message(
    {
      out1 <- ggemmeans(moff, "x")
    },
    regex = "transformed offset"
  )
  out2 <- ggemmeans(moff, "x", condition = c(offset_1 = 1))
  out3 <- ggemmeans(moff, "x", condition = c(offset_1 = 2))

  expect_equal(
    head(out1$predicted),
    c(792.28838, 613.37035, 575.35071, 539.68771, 445.4225, 417.81307),
    tolerance = 1e-4
  )
  expect_equal(
    head(out2$predicted),
    c(17.84433, 13.81465, 12.95835, 12.15513, 10.03204, 9.4102),
    tolerance = 1e-4
  )
  expect_equal(
    head(out3$predicted),
    c(35.68867, 27.6293, 25.9167, 24.31026, 20.06408, 18.82041),
    tolerance = 1e-4
  )
  expect_identical(attributes(out1)$offset, "offset_1")
  expect_identical(attributes(out2)$offset, "offset_1")
  expect_identical(attributes(out3)$offset, "offset_1")
})


test_that("raw data are rates for offsets in formula, argument and pre-logged", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("lme4")
  skip_if_not_installed("glmmTMB")
  set.seed(1)
  d <- data.frame(
    x = runif(120, 0, 10),
    expo = round(runif(120, 1, 20)),
    g = factor(rep(1:12, each = 10))
  )
  d$log_expo <- log(d$expo)
  d$y <- rpois(120, d$expo * exp(-1 + 0.2 * d$x))
  d$ynb <- MASS::rnegbin(120, d$expo * exp(-1 + 0.2 * d$x), theta = 3)
  nb <- glmmTMB::nbinom2
  models <- list(
    formula = glm(y ~ x + offset(log(expo)), family = poisson, data = d),
    glm = glm(y ~ x, offset = log(expo), family = poisson, data = d),
    glm_pre_logged = glm(y ~ x + offset(log_expo), family = poisson, data = d),
    glmer = suppressMessages(
      lme4::glmer(y ~ x + (1 | g), offset = log(expo), family = poisson, data = d)
    ),
    glmer_pre_logged = suppressMessages(
      lme4::glmer(y ~ x + offset(log_expo) + (1 | g), family = poisson, data = d)
    ),
    glmmTMB = suppressWarnings(
      glmmTMB::glmmTMB(ynb ~ x + (1 | g), offset = log(expo), family = nb, data = d)
    ),
    glmmTMB_pre_logged = suppressWarnings(
      glmmTMB::glmmTMB(ynb ~ x + offset(log_expo) + (1 | g), family = nb, data = d)
    )
  )
  for (name in names(models)) {
    m <- models[[name]]
    response <- if (grepl("glmmTMB", name, fixed = TRUE)) d$ynb else d$y
    for (fixed in c(1, 10)) {
      if (grepl("pre_logged", name, fixed = TRUE)) {
        condition <- c(log_expo = log(fixed))
      } else {
        condition <- c(expo = fixed)
      }
      out <- suppressMessages(ggpredict(m, "x [0, 5, 10]", condition = condition))
      p <- suppressMessages(plot(out, show_data = TRUE))
      layers <- ggplot2::ggplot_build(p)$data
      is_data <- vapply(layers, function(i) "shape" %in% colnames(i) && nrow(i) == nrow(d), logical(1))
      points <- layers[[which(is_data)[1]]]
      expect_equal(sort(points$y), sort(response / d$expo * fixed), tolerance = 1e-6, info = name)
      # the line is the prediction at the fixed exposure
      b <- if (inherits(m, "glmmTMB")) glmmTMB::fixef(m)$cond else stats::coef(m)
      if (inherits(m, "merMod")) b <- lme4::fixef(m)
      is_line <- vapply(p$layers, function(i) inherits(i$geom, "GeomLine"), logical(1))
      line <- layers[[which(is_line)[1]]]
      expect_equal(line$y, unname(exp(b[1] + b[2] * line$x + log(fixed))), tolerance = 1e-6, info = name)
    }
  }
})


test_that("raw data are rates for offset expressions with a constant or a namespace", {
  skip_if_not_installed("ggplot2")
  set.seed(2)
  d <- data.frame(x = runif(100, 0, 10), expo = round(runif(100, 1000, 20000)))
  d$y <- rpois(100, d$expo / 1000 * exp(-1 + 0.2 * d$x))
  models <- list(
    formula_per_1000 = list(glm(y ~ x + offset(log(expo / 1000)), family = poisson, data = d), 1000),
    arg_per_1000 = list(glm(y ~ x, offset = log(expo / 1000), family = poisson, data = d), 1000),
    formula_namespace = list(glm(y ~ x + offset(base::log(expo)), family = poisson, data = d), 1),
    arg_namespace = list(glm(y ~ x, offset = base::log(expo), family = poisson, data = d), 1),
    arg_difference = list(glm(y ~ x, offset = log(expo) - log(1000), family = poisson, data = d), 1000)
  )
  for (name in names(models)) {
    m <- models[[name]][[1]]
    unit <- models[[name]][[2]]
    fixed <- 5000
    out <- suppressMessages(ggpredict(m, "x [0, 5, 10]", condition = c(expo = fixed)))
    expect_true(all(is.finite(out$predicted)), info = name)
    layers <- ggplot2::ggplot_build(suppressMessages(plot(out, show_data = TRUE)))$data
    points <- layers[[which(vapply(layers, function(i) "shape" %in% colnames(i), logical(1)))[1]]]
    expect_equal(sort(points$y), sort(d$y / d$expo * fixed), tolerance = 1e-6, info = name)
    b <- stats::coef(m)
    expect_equal(out$predicted, unname(exp(b[1] + b[2] * out$x + log(fixed / unit))), tolerance = 1e-6, info = name)
  }
})


test_that("glmer offset argument is evaluated in the data grid only (lme4 2.1-0 and earlier)", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(x = runif(150, 0, 10), expo = round(runif(150, 1, 20)), g = factor(rep(1:15, each = 10)))
  d$y <- rpois(150, d$expo * exp(-1 + 0.2 * d$x))
  m <- suppressMessages(lme4::glmer(y ~ x + (1 | g), offset = log(expo), family = poisson, data = d))
  # without `condition`, the offset variable is found and glmer() gives the
  # same predictions as glm() with the same offset argument
  mg <- glm(y ~ x, offset = log(expo), family = poisson, data = d)
  out <- suppressMessages(ggpredict(m, "x [0, 5, 10]"))
  expect_equal(out$predicted, suppressMessages(ggpredict(mg, "x [0, 5, 10]"))$predicted, tolerance = 1e-2)
  expect_identical(attributes(out)$offset, "expo")
  # a vector outside the data grid is not added row by row (lme4 2.1-1 and
  # later add such a vector row by row itself)
  skip_if(utils::packageVersion("lme4") >= "2.1.1")
  w <- runif(150, 0.5, 2)
  m2 <- suppressMessages(
    lme4::glmer(y ~ x + (1 | g), offset = log(expo) + log(w), family = poisson, data = d)
  )
  out <- suppressMessages(ggpredict(m2, "x [all]"))
  expect_false(is.unsorted(out$predicted))
})


test_that("glmer offset argument with a constant from the environment", {
  skip_if_not_installed("lme4")
  set.seed(1)
  d <- data.frame(x = runif(150, 0, 10), expo = round(runif(150, 1, 20)), g = factor(rep(1:15, each = 10)))
  d$y <- rpois(150, d$expo / 2 * exp(-1 + 0.2 * d$x))
  unit <- 2
  m <- suppressMessages(lme4::glmer(y ~ x + (1 | g), offset = log(expo / unit), family = poisson, data = d))
  out <- suppressMessages(ggpredict(m, "x [0, 5, 10]", condition = c(expo = 10)))
  b <- lme4::fixef(m)
  expect_equal(out$predicted, unname(exp(b[1] + b[2] * out$x + log(10 / unit))), tolerance = 1e-4)
})
