skip_on_os(c("mac", "solaris"))
skip_if_not_installed("estimability")

# design with an empty cell: the interaction coefficient of a:C and b:z is NA
set.seed(1)
d <- expand.grid(a = factor(c("A", "B", "C")), b = factor(c("x", "y", "z")), rep = 1:5)
d <- d[!(d$a == "C" & d$b == "z"), ]
d$y <- rnorm(nrow(d)) + as.integer(d$a)
m <- suppressWarnings(lm(y ~ a * b, data = d))

test_that("ggpredict keeps extrapolated empty cells by default", {
  expect_true(anyNA(coef(m)))
  out <- suppressWarnings(ggpredict(m, c("a", "b")))
  expect_identical(nrow(out), 9L)
  expect_false(anyNA(out$predicted))
})

test_that("ggpredict sets non-estimable cells to NA", {
  expect_message(
    suppressWarnings(ggpredict(m, c("a", "b"), non_estimable = "na")),
    "non-estimable"
  )
  out <- suppressMessages(suppressWarnings(ggpredict(m, c("a", "b"), non_estimable = "na")))
  expect_identical(nrow(out), 9L)
  expect_identical(
    which(is.na(out$predicted)),
    which(out$x == "C" & out$group == "z")
  )
  expect_true(all(is.na(out$conf.low[is.na(out$predicted)])))
  expect_false(anyNA(out$predicted[!(out$x == "C" & out$group == "z")]))
  # estimable cells are unchanged
  ref <- suppressWarnings(ggpredict(m, c("a", "b")))
  ok <- !is.na(out$predicted)
  expect_equal(out$predicted[ok], ref$predicted[ok], tolerance = 1e-8)
})

test_that("ggpredict drops non-estimable cells", {
  out <- suppressMessages(
    suppressWarnings(ggpredict(m, c("a", "b"), non_estimable = "drop"))
  )
  expect_identical(nrow(out), 8L)
  expect_false(any(out$x == "C" & out$group == "z"))
  expect_false(anyNA(out$predicted))
})

test_that("non_estimable works for glm and via predict_response", {
  d$yb <- as.integer(d$y > 2)
  mg <- suppressWarnings(glm(yb ~ a * b, data = d, family = binomial()))
  out <- suppressMessages(
    suppressWarnings(predict_response(mg, c("a", "b"), non_estimable = "na"))
  )
  expect_identical(sum(is.na(out$predicted)), 1L)
})

test_that("full-rank models are unaffected", {
  m2 <- lm(mpg ~ factor(cyl) * hp, data = mtcars)
  expect_silent(ggpredict(m2, c("hp", "cyl"), non_estimable = "na"))
})

test_that("non_estimable is ignored with a message for other model classes", {
  skip_if_not_installed("lme4")
  d$id <- factor(rep_len(1:5, nrow(d)))
  m3 <- suppressWarnings(lme4::lmer(y ~ a * b + (1 | id), data = d))
  expect_message(
    suppressWarnings(ggpredict(m3, c("a", "b"), non_estimable = "na")),
    "only supported for models of class"
  )
  out <- suppressMessages(suppressWarnings(ggpredict(m3, c("a", "b"), non_estimable = "na")))
  expect_false(anyNA(out$predicted))
})

test_that("non_estimable is ignored with a message for margin = 'empirical'", {
  expect_message(
    suppressWarnings(predict_response(m, c("a", "b"), margin = "empirical", non_estimable = "na")),
    "only supported for `margin"
  )
})

test_that("non_estimable works via predict_response with mean_mode", {
  out <- suppressMessages(
    suppressWarnings(predict_response(m, c("a", "b"), margin = "mean_mode", non_estimable = "na"))
  )
  expect_identical(sum(is.na(out$predicted)), 1L)
})
