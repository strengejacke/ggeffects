test_that("ggpredict, order of factors is restored for predict()", {
  set.seed(123)
  n <- 200
  ordered_data <- data.frame(
    x = rnorm(n),
    f = factor(sample(c("low", "mid", "high"), n, replace = TRUE), levels = c("low", "mid", "high"))
  )
  ordered_data$ord <- factor(ordered_data$f, ordered = TRUE)
  ordered_data$y <- 0.5 * ordered_data$x + (ordered_data$f == "high") + rnorm(n)
  ordered_data$binary <- as.numeric(ordered_data$y > 0.5)

  # models with ordered and unordered factors have the same predictions
  expect_same_predictions <- function(m_ordered, m_unordered) {
    expected <- ggpredict(m_unordered, "f", verbose = FALSE)$predicted
    expect_gt(diff(range(expected)), 0.1)
    out <- ggpredict(m_ordered, "ord", verbose = FALSE)
    expect_identical(as.character(out$x), c("low", "mid", "high"))
    expect_equal(out$predicted, expected, tolerance = 1e-3)
    # focal levels in another order
    out <- ggpredict(m_ordered, "ord [high,low]", verbose = FALSE)
    expect_identical(as.character(out$x), c("high", "low"))
    expect_equal(out$predicted, expected[c(3, 1)], tolerance = 1e-3)
    # held constant at the first level, or at a selected level
    out <- ggpredict(m_ordered, "x [0]", condition = c(ord = "high"), verbose = FALSE)
    expected <- ggpredict(m_unordered, "x [0]", condition = c(f = "high"), verbose = FALSE)
    expect_equal(out$predicted, expected$predicted, tolerance = 1e-3)
    out <- ggpredict(m_ordered, "x [0]", verbose = FALSE)
    expected <- ggpredict(m_unordered, "x [0]", verbose = FALSE)
    expect_equal(out$predicted, expected$predicted, tolerance = 1e-3)
  }

  if (requireNamespace("fixest", quietly = TRUE)) {
    expect_same_predictions(
      fixest::feols(y ~ x + ord, data = ordered_data),
      fixest::feols(y ~ x + f, data = ordered_data)
    )
    expect_same_predictions(
      fixest::feglm(binary ~ x + ord, data = ordered_data, family = binomial()),
      fixest::feglm(binary ~ x + f, data = ordered_data, family = binomial())
    )
  }

  skip_if_not_installed("logistf")
  expect_same_predictions(
    logistf::logistf(binary ~ x + ord, data = ordered_data),
    logistf::logistf(binary ~ x + f, data = ordered_data)
  )
})

test_that("ggpredict, contrasts and levels of the model are restored for predict()", {
  skip_if_not_installed("logistf")
  skip_if_not_installed("ordinal")
  set.seed(123)
  contrast_data <- data.frame(x = rnorm(300), f = factor(rep_len(c("a", "b", "c"), 300)))
  eta <- contrast_data$x + c(0, 1, -1)[as.integer(contrast_data$f)]
  contrast_data$binary <- rbinom(300, 1, plogis(eta))
  contrast_data$ordinal <- cut(eta + rlogis(300), c(-Inf, -1, 1, Inf), ordered_result = TRUE)
  contrast_data$f_sum <- contrast_data$f
  contrasts(contrast_data$f_sum) <- contr.sum(3)
  # alphabetical order of these values is "1", "10", "2"
  contrast_data$text <- c("1", "2", "10")[as.integer(contrast_data$f)]
  logistf_models <- list(
    f = logistf::logistf(binary ~ x + f, data = contrast_data),
    f_sum = logistf::logistf(binary ~ x + f_sum, data = contrast_data),
    text = logistf::logistf(binary ~ x + as.factor(text), data = contrast_data),
    text2 = logistf::logistf(binary ~ x + factor(text), data = contrast_data)
  )
  clm2_models <- list(
    f = ordinal::clm2(ordinal ~ x + f, data = contrast_data),
    f_sum = ordinal::clm2(ordinal ~ x + f_sum, data = contrast_data),
    text = ordinal::clm2(ordinal ~ x + as.factor(text), data = contrast_data),
    text2 = ordinal::clm2(ordinal ~ x + factor(text), data = contrast_data)
  )
  # factor in the scale component
  scale1 <- ordinal::clm2(ordinal ~ x, scale = ~f, data = contrast_data)
  scale2 <- ordinal::clm2(ordinal ~ x, scale = ~ as.factor(text), data = contrast_data)
  poly1 <- logistf::logistf(binary ~ poly(x, 2) + f_sum, data = contrast_data)
  poly2 <- logistf::logistf(binary ~ poly(x, 2) + f, data = contrast_data)

  # predictions should not depend on the current data
  contrast_data$f_sum <- factor(contrast_data$f, levels = c("c", "b", "a"))
  for (models in list(logistf_models, clm2_models)) {
    expected1 <- ggpredict(models$f, "f", verbose = FALSE)$predicted
    expected2 <- ggpredict(models$f, "x [0, 1]", condition = c(f = "b"), verbose = FALSE)$predicted
    out <- ggpredict(models$f_sum, "f_sum", verbose = FALSE)
    expect_equal(out$predicted, expected1, tolerance = 1e-3)
    out <- ggpredict(models$f_sum, "x [0, 1]", condition = c(f_sum = "b"), verbose = FALSE)
    expect_equal(out$predicted, expected2, tolerance = 1e-3)
    out <- ggpredict(models$text, "text", verbose = FALSE)
    expect_identical(unique(as.character(out$x)), c("1", "2", "10"))
    expect_equal(out$predicted, expected1, tolerance = 1e-3)
    out <- ggpredict(models$text, "x [0, 1]", condition = c(text = 2), verbose = FALSE)
    expect_equal(out$predicted, expected2, tolerance = 1e-3)
    out <- ggpredict(models$text2, "text", verbose = FALSE)
    expect_equal(out$predicted, expected1, tolerance = 1e-3)
  }
  expected <- ggpredict(scale1, "f", verbose = FALSE)
  out <- ggpredict(scale2, "text", verbose = FALSE)
  expect_equal(out$predicted, expected$predicted, tolerance = 1e-3)
  # insight::get_data() returns the current data for models with poly()
  expected <- ggpredict(poly2, "f", verbose = FALSE)
  out <- ggpredict(poly1, "f_sum", verbose = FALSE)
  expect_equal(out$predicted[match(expected$x, out$x)], expected$predicted, tolerance = 1e-3)
})
