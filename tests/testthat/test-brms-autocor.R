skip_on_cran()
skip_on_os(c("mac", "solaris"))
skip_if_not_installed("brms")

test_that("autocorrelation terms of brms models are detected", {
  expect_true(.brms_formula_has_autocor(brms::bf(y ~ x + ar(time = t, gr = g))))
  expect_true(.brms_formula_has_autocor(brms::bf(y ~ x + arma(time = t, p = 1, q = 1))))
  expect_true(.brms_formula_has_autocor(
    brms::mvbf(brms::bf(y1 ~ x), brms::bf(y2 ~ x + ma(time = t)))
  ))
  expect_false(.brms_formula_has_autocor(brms::bf(y ~ x + (1 | g))))
  expect_false(.brms_has_autocor(lm(mpg ~ wt, data = mtcars)))
})

test_that("predict_response, brms model with an ar() term, #639", {
  m <- suppressWarnings(brms::brm(
    protein ~ 1 + Diet + (1 | Cow) + ar(time = Time, gr = Cow, p = 1),
    data = nlme::Milk,
    chains = 2,
    iter = 500,
    refresh = 0,
    seed = 639
  ))
  # predictions ignore the autocorrelation terms, like brms::conditional_effects()
  expect_message(
    out <- predict_response(m, terms = "Diet"),
    "autocorrelation terms"
  )
  ce <- brms::conditional_effects(m, effects = "Diet")[[1]]
  expect_equal(out$predicted, ce$estimate__, tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(out$conf.low, ce$lower__, tolerance = 1e-8, ignore_attr = TRUE)
  expect_equal(out$conf.high, ce$upper__, tolerance = 1e-8, ignore_attr = TRUE)
  # prediction intervals and average predictions work as well
  expect_s3_class(
    predict_response(m, terms = "Diet", interval = "prediction", verbose = FALSE),
    "data.frame"
  )
  expect_s3_class(
    predict_response(m, terms = "Diet", margin = "empirical", verbose = FALSE),
    "data.frame"
  )
  # users can still include the autocorrelation terms
  expect_error(
    predict_response(m, terms = "Diet", incl_autocor = TRUE, verbose = FALSE),
    "Time points"
  )
})
