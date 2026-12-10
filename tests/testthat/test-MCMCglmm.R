skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("MCMCglmm")

# see https://github.com/georgheinze/logistf/pull/54
skip_if(
  "as.character.formula" %in% methods(as.character),
  "Package `logistf` is loaded and breaks `MCMCglmm::MCMCglmm()`"
)

test_that("ggpredict", {
  set.seed(123)
  data(PlodiaPO, package = "MCMCglmm")
  m1 <- MCMCglmm::MCMCglmm(
    PO ~ plate,
    random = ~FSfamily,
    data = PlodiaPO,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1
  )

  p <- suppressWarnings(ggpredict(m1, "plate"))
  expect_equal(p$predicted[1], 1.055517, tolerance = 1e-3)
})

test_that("ggpredict, binary response", {
  set.seed(123)
  x <- rnorm(100, 1, 3)
  d_binary <- data.frame(
    y = rbinom(100, 1, stats::plogis(-6 + x * 2.75)),
    x = x,
    gr = factor(sample(1:3, 100, replace = TRUE))
  )
  # insight retrieves MCMCglmm data from the global environment
  assign("d_binary", d_binary, envir = .GlobalEnv)
  withr::defer(rm("d_binary", envir = .GlobalEnv))
  m <- MCMCglmm::MCMCglmm(
    y ~ x,
    random = ~gr,
    data = d_binary,
    family = "categorical",
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1
  )
  p <- suppressWarnings(ggpredict(m, "x"))
  expect_true(all(p$predicted >= 0 & p$predicted <= 1))
  p <- suppressWarnings(ggpredict(m, "x [1]"))
  expect_identical(nrow(p), 1L)
  expect_true(p$predicted >= 0 && p$predicted <= 1)
})

test_that("ggpredict, categorical focal term and constant covariate", {
  set.seed(123)
  data(BTdata, package = "MCMCglmm")
  m <- MCMCglmm::MCMCglmm(
    tarsus ~ sex * hatchdate,
    random = ~dam,
    data = BTdata,
    verbose = FALSE,
    nitt = 1300,
    burnin = 300,
    thin = 1
  )
  p <- suppressWarnings(ggpredict(m, "sex"))
  expect_identical(nrow(p), 3L)
  expect_false(anyNA(p$predicted))
  expect_false(anyNA(p$conf.low))
})
