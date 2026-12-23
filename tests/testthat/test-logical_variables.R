set.seed(123)
d_logical <- data.frame(x = rnorm(200), z = rnorm(200), time = rexp(200))
d_logical$response <- runif(200) < plogis(d_logical$x)
d_logical$response_num <- as.numeric(d_logical$response)
d_logical$unused <- d_logical$z > 0

test_that("ggpredict, logical response", {
  m1 <- glm(response ~ x + z, data = d_logical, family = binomial())
  m2 <- glm(response_num ~ x + z, data = d_logical, family = binomial())
  pr1 <- ggpredict(m1, "x [0, 1]", verbose = FALSE)
  pr2 <- ggpredict(m2, "x [0, 1]", verbose = FALSE)
  expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
  expect_equal(pr1$conf.low, pr2$conf.low, tolerance = 1e-5)
  skip_if_not_installed("emmeans")
  pr1 <- ggemmeans(m1, "x [0, 1]", verbose = FALSE)
  pr2 <- ggemmeans(m2, "x [0, 1]", verbose = FALSE)
  expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
  expect_equal(pr1$conf.low, pr2$conf.low, tolerance = 1e-5)
})

test_that("ggpredict, logical variables in survival models", {
  skip_if_not_installed("survival")
  m1 <- survival::coxph(survival::Surv(time, response) ~ x + z, data = d_logical)
  m2 <- survival::coxph(survival::Surv(time, response_num) ~ x + z, data = d_logical[names(d_logical) != "unused"])
  pr1 <- ggpredict(m1, "x [0, 1]", verbose = FALSE)
  pr2 <- ggpredict(m2, "x [0, 1]", verbose = FALSE)
  expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-5)
  expect_equal(pr1$conf.low, pr2$conf.low, tolerance = 1e-5)
})

test_that("ggpredict, logical predictors", {
  m <- glm(response ~ x + unused, data = d_logical, family = binomial())
  expect_error(ggpredict(m, "x", verbose = FALSE), regex = "`unused`")
  # in the zero-inflation part
  skip_if_not_installed("pscl")
  d_logical$count <- rpois(200, 2) * d_logical$response_num
  m <- pscl::zeroinfl(count ~ x | unused, data = d_logical)
  expect_error(ggpredict(m, "x", verbose = FALSE), regex = "`unused`")
})
