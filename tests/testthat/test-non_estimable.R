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
  expect_equal(nrow(out), 9)
  expect_false(anyNA(out$predicted))
})

test_that("ggpredict sets non-estimable cells to NA", {
  expect_message(
    out <- suppressWarnings(ggpredict(m, c("a", "b"), non_estimable = "na")),
    "non-estimable"
  )
  expect_equal(nrow(out), 9)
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
  expect_equal(nrow(out), 8)
  expect_false(any(out$x == "C" & out$group == "z"))
  expect_false(anyNA(out$predicted))
})

test_that("non_estimable works for glm and via predict_response", {
  d$yb <- as.integer(d$y > 2)
  mg <- suppressWarnings(glm(yb ~ a * b, data = d, family = binomial()))
  out <- suppressMessages(
    suppressWarnings(predict_response(mg, c("a", "b"), non_estimable = "na"))
  )
  expect_equal(sum(is.na(out$predicted)), 1)
})

test_that("full-rank models are unaffected", {
  m2 <- lm(mpg ~ factor(cyl) * hp, data = mtcars)
  expect_silent(ggpredict(m2, c("hp", "cyl"), non_estimable = "na"))
})
