test_that("compacting predictions removes empty columns and retains rows", {
  model <- lm(mpg ~ wt, data = mtcars)
  predictions <- ggpredict(model, terms = "wt [1.5, 2, 2.5]")
  predictions$unused <- "NULL"

  compacted <- .compact_list(predictions)

  expect_named(compacted, setdiff(names(predictions), "unused"))
  expect_identical(compacted$predicted, predictions$predicted)
})
