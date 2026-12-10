skip_on_cran()

test_that("newdata is only supported for margin = 'empirical'", {
  skip_if_not_installed("marginaleffects")
  skip_if_not_installed("emmeans")

  m <- glm(am ~ wt + hp, data = mtcars, family = binomial)

  for (mg in c("mean_reference", "mean_mode", "marginalmeans")) {
    expect_error(
      predict_response(m, "wt", margin = mg, newdata = mtcars),
      regexp = "`newdata`",
      fixed = TRUE
    )
  }
  expect_error(ggpredict(m, "wt", newdata = mtcars), "`newdata`", fixed = TRUE)
  expect_error(ggemmeans(m, "wt", newdata = mtcars), "`newdata`", fixed = TRUE)

  expect_s3_class(
    predict_response(m, "wt", margin = "empirical", newdata = mtcars),
    "ggeffects"
  )
})

test_that("newdata error for svyglm", {
  skip_if_not_installed("survey")
  data(api, package = "survey")
  d <- survey::svydesign(
    id = ~1, strata = ~stype, weights = ~pw, data = apistrat, fpc = ~fpc
  )
  m <- survey::svyglm(api00 ~ ell + meals + awards, design = d)
  expect_error(
    predict_response(m, "ell", newdata = d$variables),
    "`newdata`",
    fixed = TRUE
  )
})
