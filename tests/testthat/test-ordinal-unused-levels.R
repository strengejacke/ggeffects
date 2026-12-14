skip_on_cran()
skip_if_not_installed("ordinal")
skip_if_not_installed("emmeans")

# response with an unused first level, as in issue 519
d <- ordinal::wine
lvls <- c("no_def", "no_maybe", "yes_maybe", "yes_def", "very", "top")
d$r <- factor(lvls[as.integer(as.character(d$rating)) + 1], levels = lvls, ordered = TRUE)
fitted_levels <- lvls[-1]

test_that("clm response_levels argument", {
  m <- ordinal::clm(r ~ temp, data = d)
  expect_no_warning(default <- as.data.frame(predict_response(m, "temp")))
  expect_identical(as.character(unique(default$response.level)), as.character(1:5))

  labelled <- as.data.frame(predict_response(m, "temp", response_levels = "label"))
  expect_identical(as.character(unique(labelled$response.level)), fitted_levels)
  ref <- predict(m, newdata = data.frame(temp = factor("cold", levels = levels(d$temp))), type = "prob")$fit
  cold <- labelled[labelled$x == "cold", ]
  expect_equal(cold$predicted[match(fitted_levels, cold$response.level)], as.vector(ref), tolerance = 1e-4)

  all_levels <- as.data.frame(predict_response(m, "temp", response_levels = "all"))
  expect_identical(as.character(unique(all_levels$response.level)), lvls)
  expect_true(all(all_levels$predicted[all_levels$response.level == "no_def"] == 0))
})

test_that("clmm response_levels argument", {
  m <- ordinal::clmm(r ~ temp + (1 | judge), data = d)
  # default is unchanged: positions in the fitted response
  default <- as.data.frame(predict_response(m, "temp"))
  expect_identical(as.character(unique(default$response.level)), as.character(1:5))

  labelled <- as.data.frame(predict_response(m, "temp", response_levels = "label"))
  expect_identical(as.character(unique(labelled$response.level)), fitted_levels)
  expect_equal(labelled$predicted, default$predicted)

  all_levels <- as.data.frame(predict_response(m, "temp", response_levels = "all"))
  expect_identical(as.character(unique(all_levels$response.level)), lvls)
  expect_true(all(all_levels$predicted[all_levels$response.level == "no_def"] == 0))
  sums <- tapply(all_levels$predicted, all_levels$x, sum)
  expect_equal(as.vector(sums), rep(1, length(sums)), tolerance = 1e-6)
})

test_that("response_levels works without confidence intervals", {
  m <- ordinal::clm(r ~ temp, data = d)
  labelled <- as.data.frame(predict_response(m, "temp", response_levels = "label", ci_level = NA))
  expect_identical(as.character(unique(labelled$response.level)), fitted_levels)
  ref <- predict(m, newdata = data.frame(temp = factor("cold", levels = levels(d$temp))), type = "prob")$fit
  cold <- labelled[labelled$x == "cold", ]
  expect_equal(cold$predicted[match(fitted_levels, cold$response.level)], as.vector(ref), tolerance = 1e-4)

  all_levels <- as.data.frame(predict_response(m, "temp", response_levels = "all", ci_level = NA))
  expect_identical(as.character(unique(all_levels$response.level)), lvls)
  expect_true(all(all_levels$predicted[all_levels$response.level == "no_def"] == 0))
})

test_that("dropped response levels have no confidence interval", {
  m <- ordinal::clmm(r ~ temp + (1 | judge), data = d)
  all_levels <- as.data.frame(predict_response(m, "temp", response_levels = "all"))
  dropped <- all_levels[all_levels$response.level == "no_def", ]
  expect_true(all(is.na(dropped$conf.low)))
  expect_true(all(is.na(dropped$conf.high)))
  expect_true(all(is.na(dropped$std.error)))
  kept <- all_levels[all_levels$response.level != "no_def", ]
  expect_false(anyNA(kept$predicted))
})
