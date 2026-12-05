test_that("raw data preserve the supplied colors at numeric prediction groups", {
  skip_if_not_installed("ggplot2")

  data(efc, package = "ggeffects")
  model <- lm(barthtot ~ c12hour * c161sex + e42dep, data = efc)
  predictions <- ggpredict(model, terms = c("c161sex", "c12hour [4,35,77,168]"))
  colors <- c("purple", "green", "blue", "red")
  with_data <- ggplot2::ggplot_build(plot(
    predictions,
    show_data = TRUE,
    colors = colors,
    verbose = FALSE
  ))$plot$scales$get_scales("colour")
  without_data <- ggplot2::ggplot_build(plot(
    predictions,
    colors = colors,
    verbose = FALSE
  ))$plot$scales$get_scales("colour")

  expect_false(with_data$is_discrete())
  expect_identical(with_data$get_breaks(), c(4, 35, 77, 168))
  expect_identical(
    grDevices::col2rgb(with_data$map(with_data$get_breaks())),
    grDevices::col2rgb(without_data$map(without_data$get_breaks()))
  )
  expect_false(with_data$map(20) %in% with_data$map(with_data$get_breaks()))
})
