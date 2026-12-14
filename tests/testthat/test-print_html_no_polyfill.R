skip_on_cran()
skip_if_not_installed("tinytable", minimum_version = "0.4.0")
skip_if_not_installed("gt")
skip_if_not_installed("emmeans")

# #561: HTML tables must not load scripts from polyfill.io
test_that("print_html() output contains no polyfill.io reference", {
  m <- lm(Sepal.Length ~ Species * Petal.Length, data = iris)
  pr <- predict_response(m, c("Petal.Length", "Species"))
  cmp <- test_predictions(m, "Species")

  as_html <- function(x) {
    if (inherits(x, "tinytable")) {
      x <- tinytable::save_tt(x, "html")
    }
    if (inherits(x, "gt_tbl")) {
      x <- gt::as_raw_html(x)
    }
    paste(as.character(x), collapse = "\n")
  }

  for (engine in c("tt", "gt")) {
    for (obj in list(pr, cmp)) {
      out <- as_html(print_html(obj, engine = engine))
      expect_gt(nchar(out), 100)
      expect_false(grepl("polyfill", out, fixed = TRUE), info = engine)
    }
  }
  expect_false(grepl("polyfill", paste(as.character(print_md(pr)), collapse = "\n"), fixed = TRUE))
})
