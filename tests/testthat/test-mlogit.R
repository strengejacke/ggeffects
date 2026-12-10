skip_on_cran()
skip_if_not_installed("mlogit")
skip_if_not_installed("dfidx")

# older versions of insight fail on the multi-part formulas of mlogit models
skip_if_mlogit_unsupported <- function(model) {
  supported <- tryCatch(
    {
      insight::find_transformation(model)
      TRUE
    },
    error = function(e) FALSE
  )
  testthat::skip_if_not(
    supported,
    "Installed version of insight cannot handle mlogit formulas."
  )
}

test_that("predict_response, mlogit with more than two alternatives (#655)", {
  data("ModeCanada", package = "mlogit")
  MC <- dfidx::dfidx(ModeCanada, subset = noalt == 4)
  m <- mlogit::mlogit(choice ~ cost + freq | income, MC)
  skip_if_mlogit_unsupported(m)

  pr <- predict_response(m, "cost [50, 150]", verbose = FALSE)
  out <- as.data.frame(pr)
  alts <- levels(MC$idx$alt)
  expect_identical(nrow(out), 2L * length(alts))
  expect_identical(sort(unique(out$response.level)), sort(alts))
  # probabilities sum to 1 for each value of cost
  expect_equal(as.vector(tapply(out$predicted, out$x, sum)), c(1, 1), tolerance = 1e-8)

  # independent: mlogit's own predictions for the same covariate values
  nd <- data.frame(
    case = 1,
    alt = alts,
    cost = 150,
    freq = mean(MC$freq),
    income = mean(MC$income),
    choice = FALSE
  )
  nd <- dfidx::dfidx(nd, idx = c("case", "alt"))
  expected <- stats::predict(m, newdata = nd)
  got <- out$predicted[out$x == 150]
  names(got) <- out$response.level[out$x == 150]
  expect_equal(got, expected[names(got)], tolerance = 1e-5)
})

test_that("predict_response, mlogit warns for alternative-specific focal terms (#655)", {
  data("ModeCanada", package = "mlogit")
  MC <- dfidx::dfidx(ModeCanada, subset = noalt == 4)
  m <- mlogit::mlogit(choice ~ cost + freq | income, MC)
  skip_if_mlogit_unsupported(m)

  # `cost` varies by alternative, the value is the same for all alternatives
  expect_warning(
    pr <- predict_response(m, "cost [50, 150]"),
    regex = "constant"
  )
  out <- as.data.frame(pr)
  expect_equal(
    out$predicted[out$x == 50],
    out$predicted[out$x == 150],
    tolerance = 1e-8
  )
  # verbose = FALSE suppresses the warning
  expect_no_warning(predict_response(m, "cost [50, 150]", verbose = FALSE))
  # `income` is an individual-specific variable
  expect_no_warning(predict_response(m, "income [20, 60]"))
})
