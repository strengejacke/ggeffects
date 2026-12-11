skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("glmmTMB")
skip_if_not_installed("pscl")

test_that("ggpredict, glmmTMB", {
  data(Salamanders, package = "glmmTMB")

  m1 <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ spp + poly(cover, 3) + mined + (1 | site),
    ziformula = ~DOY,
    dispformula = ~spp,
    data = Salamanders,
    family = glmmTMB::nbinom2
  ))

  m2 <- suppressWarnings(glmmTMB::glmmTMB(
    count ~ spp + poly(cover, 3) + mined + (1 | site),
    ziformula = ~ poly(DOY, 3),
    dispformula = ~spp,
    data = Salamanders,
    family = glmmTMB::nbinom2
  ))

  m3 <- pscl::zeroinfl(
    count ~ spp + poly(cover, 3) + mined | DOY,
    data = Salamanders
  )
  m4 <- pscl::zeroinfl(
    count ~ spp + poly(cover, 3) + mined | poly(DOY, 3),
    data = Salamanders
  )

  pr <- ggpredict(
    m1,
    c("cover", "mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 7L)
  expect_named(
    pr,
    c("x", "predicted", "std.error", "conf.low", "conf.high", "group", "facet")
  )

  pr <- ggpredict(
    m1,
    c("mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 6L)

  pr <- suppressMessages(ggpredict(
    m2,
    c("cover", "mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  ))
  expect_identical(ncol(pr), 7L)

  pr <- suppressMessages(ggpredict(
    m2,
    c("mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  ))
  expect_identical(ncol(pr), 6L)

  pr <- ggpredict(
    m3,
    c("mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 6L)

  pr <- ggpredict(
    m3,
    c("cover", "mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 7L)

  pr <- ggpredict(
    m4,
    c("mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 6L)

  pr <- ggpredict(
    m4,
    c("cover", "mined", "spp"),
    type = "zero_inflated",
    verbose = FALSE
  )
  expect_identical(ncol(pr), 7L)
})

test_that("ggpredict, glmmTMB, zero-inflated predictions with focal values in non-ascending order", {
  data(Salamanders, package = "glmmTMB")
  d <- Salamanders
  set.seed(2)
  d$xn <- factor(sample(c(2, 5, 10), nrow(d), replace = TRUE))
  m <- glmmTMB::glmmTMB(
    count ~ xn + (1 | site),
    ziformula = ~xn,
    family = stats::poisson(),
    data = d
  )
  expected <- stats::predict(
    m,
    newdata = data.frame(xn = factor(c(2, 5, 10)), site = NA),
    type = "response",
    re.form = NA
  )
  set.seed(1)
  out <- as.data.frame(suppressMessages(
    ggpredict(m, "xn [10, 5, 2]", type = "zero_inflated", verbose = FALSE)
  ))
  out <- out[order(as.numeric(as.character(out$x))), ]
  expect_equal(out$predicted, as.vector(expected), tolerance = 1e-4)
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))

  # numeric focal term
  m <- glmmTMB::glmmTMB(
    count ~ cover + (1 | site),
    ziformula = ~cover,
    family = stats::poisson(),
    data = d
  )
  expected <- stats::predict(
    m,
    newdata = data.frame(cover = c(-1, 0, 1), site = NA),
    type = "response",
    re.form = NA
  )
  set.seed(1)
  out <- as.data.frame(suppressMessages(
    ggpredict(m, "cover [1, -1, 0]", type = "zero_inflated", verbose = FALSE)
  ))
  out <- out[order(out$x), ]
  expect_equal(out$predicted, as.vector(expected), tolerance = 1e-4)
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))
})

test_that("ggpredict, glmmTMB, zero-inflated CI with spline term held constant", {
  # https://github.com/strengejacke/ggeffects/issues/240
  set.seed(240)
  n <- 300
  d <- data.frame(x1 = runif(n, 0, 100), x2 = rnorm(n))
  d$y <- rpois(n, exp(0.5 + 0.01 * d$x1 + 0.3 * d$x2)) * rbinom(n, 1, 0.7)
  m <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ splines::ns(x1, 3) + x2,
    ziformula = ~1,
    data = d,
    family = poisson
  ))
  out <- suppressMessages(ggpredict(m, "x2 [-1, 0, 1]", type = "zero_inflated"))
  expect_true(all(c("conf.low", "conf.high") %in% colnames(as.data.frame(out))))
  expect_false(anyNA(out$conf.low))
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))

  # values beyond the boundary knots of a `bs()` term (0 and 100 are outside
  # the data range) keep their confidence intervals
  m <- suppressWarnings(glmmTMB::glmmTMB(
    y ~ splines::bs(x1, df = 4) + x2,
    ziformula = ~1,
    data = d,
    family = poisson
  ))
  out <- suppressWarnings(suppressMessages(
    ggpredict(m, "x1 [0, 50, 100]", type = "zero_inflated")
  ))
  expect_true(all(c("conf.low", "conf.high") %in% colnames(as.data.frame(out))))
  expect_false(anyNA(out$conf.low))
  expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))
})

test_that("ggpredict, glmmTMB, zero-inflated CI with character predictor", {
  # character predictors are sorted by `model.matrix()`, the data grid keeps
  # the order of appearance ("yes" before "no")
  data(Salamanders, package = "glmmTMB")
  d <- Salamanders
  d$mined_chr <- as.character(d$mined)
  m_fct <- glmmTMB::glmmTMB(
    count ~ mined + (1 | site),
    ziformula = ~mined,
    family = glmmTMB::truncated_poisson(),
    data = d
  )
  m_chr <- glmmTMB::glmmTMB(
    count ~ mined_chr + (1 | site),
    ziformula = ~mined_chr,
    family = glmmTMB::truncated_poisson(),
    data = d
  )
  set.seed(1)
  out_fct <- as.data.frame(suppressMessages(
    ggpredict(m_fct, "mined", type = "zero_inflated", verbose = FALSE)
  ))
  set.seed(1)
  out_chr <- as.data.frame(suppressMessages(
    ggpredict(m_chr, "mined_chr", type = "zero_inflated", verbose = FALSE)
  ))
  out_fct <- out_fct[order(as.character(out_fct$x)), ]
  out_chr <- out_chr[order(as.character(out_chr$x)), ]
  expect_equal(out_chr$predicted, out_fct$predicted, tolerance = 1e-3)
  expect_equal(out_chr$conf.low, out_fct$conf.low, tolerance = 0.1)
  expect_equal(out_chr$conf.high, out_fct$conf.high, tolerance = 0.1)
  # factor levels in `terms` in another order than in the model
  set.seed(1)
  out_rev <- as.data.frame(suppressMessages(
    ggpredict(m_fct, "mined [no, yes]", type = "zero_inflated", verbose = FALSE)
  ))
  out_rev <- out_rev[order(as.character(out_rev$x)), ]
  expect_equal(out_rev$conf.low, out_fct$conf.low, tolerance = 1e-6)
  expect_equal(out_rev$conf.high, out_fct$conf.high, tolerance = 1e-6)
})
