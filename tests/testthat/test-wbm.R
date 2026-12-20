skip_on_cran()
skip_if_not_installed("panelr", minimum_version = "1.1.0")
skip_if_not_installed("lme4")

test_that("ggpredict, wbm, no row names warning", {
  data(WageData, package = "panelr")
  d <- as.data.frame(WageData)
  set.seed(1)
  d$DV <- rbinom(nrow(d), 1, stats::plogis(as.vector(scale(d$lwage))))
  d$IV <- as.vector(scale(d$union * 1 + rnorm(nrow(d))))
  d$M <- rnorm(nrow(d))
  d$Control <- d$fem
  d$Weights <- sample.int(2, nrow(d), replace = TRUE)
  d$ID <- d$id
  d$Wave <- d$t
  pd <- panelr::panel_data(d, id = ID, wave = Wave)
  m <- panelr::wbm(
    DV ~ IV + M | Control | IV * M,
    data = pd,
    family = binomial(link = "logit"),
    use.wave = TRUE,
    wave.factor = TRUE,
    weights = Weights,
    scale = TRUE,
    model = "between",
    control = lme4::glmerControl(optimizer = "bobyqa")
  )
  out <- expect_no_warning(ggpredict(m, c("IV", "M"), bias_correction = TRUE))
  expect_s3_class(out, "ggeffects")
  expect_true(all(is.finite(out$predicted)))
  expect_no_warning(ggpredict(m, c("IV", "M")))
})
