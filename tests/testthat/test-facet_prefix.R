skip_if_not_installed("haven")
skip_if_not_installed("sjlabelled")

test_that("facet labels of labelled terms have a value prefix by default only", {
  data(efc, package = "ggeffects")
  fit <- lm(neg_c_7 ~ c12hour * barthtot * c161sex, data = efc)
  terms <- c("c12hour", "barthtot [30,50,70]", "c161sex")

  out <- predict_response(fit, terms = terms)
  expect_identical(levels(out$facet), c("[1] Male", "[2] Female"))

  withr::local_options(ggeffects_facet_prefix = FALSE)
  out <- predict_response(fit, terms = terms)
  expect_identical(levels(out$facet), c("Male", "Female"))
  expect_identical(levels(out$group), c("30", "50", "70"))
})
