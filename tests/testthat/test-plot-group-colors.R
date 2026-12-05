test_that("raw data preserve the supplied colors at numeric prediction groups", {
  skip_if_not_installed("ggplot2")

  data(efc, package = "ggeffects")
  model <- lm(barthtot ~ c12hour * c161sex + e42dep, data = efc)
  groups <- c(4, 35, 59, 77, 90, 130, 168)
  terms <- c("c161sex", paste0("c12hour [", paste(groups, collapse = ","), "]"))
  predictions <- ggpredict(model, terms = terms)
  colors <- c("purple", "green", "orange", "blue", "yellow", "brown", "red")
  scale <- ggplot2::ggplot_build(plot(
    predictions,
    show_data = TRUE,
    colors = colors,
    verbose = FALSE
  ))$plot$scales$get_scales("colour")

  expect_false(scale$is_discrete())
  expect_identical(scale$get_breaks(), groups)
  expect_identical(grDevices::col2rgb(scale$map(groups)), grDevices::col2rgb(colors))
  expect_false(scale$map(20) %in% scale$map(groups))
})
