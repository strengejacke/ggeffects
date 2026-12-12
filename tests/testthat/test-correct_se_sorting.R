skip_on_cran()
skip_on_os(c("mac", "solaris"))

skip_if_not_installed("lme4")
skip_if_not_installed("datawizard")

# link-scale SEs of fixed effects predictions from vcov(), as in emmeans
link_se <- function(model, newdata) {
  tt <- stats::delete.response(stats::terms(lme4::nobars(stats::formula(model))))
  xlev <- stats::.getXlevels(tt, stats::model.frame(model))
  mf <- stats::model.frame(tt, newdata, xlev = xlev)
  X <- stats::model.matrix(tt, mf, contrasts.arg = attr(lme4::getME(model, "X"), "contrasts"))
  sqrt(diag(X %*% as.matrix(stats::vcov(model)) %*% t(X)))
}

set.seed(123)

dat <- data.frame(
  outcome = rbinom(n = 100, size = 1, prob = 0.35),
  var_binom = as.factor(rbinom(n = 100, size = 1, prob = 0.2)),
  var_cont = rnorm(n = 100, mean = 10, sd = 7),
  group = sample(letters[1:4], size = 100, replace = TRUE)
)

dat$var_cont <- datawizard::standardise(dat$var_cont)

m1 <- lme4::glmer(
  outcome ~ var_binom + var_cont + (1 | group),
  data = dat,
  family = binomial(link = "logit")
)

test_that("se-sorting", {
  pr <- ggpredict(m1, "var_cont", verbose = FALSE)
  expect_equal(pr$predicted, c(0.336719595864838, 0.343075324628438, 0.349487808877511, 0.355955205473809,
                               0.362475595153102, 0.369046984214646, 0.375667306420833, 0.38233442510547,
                               0.389046135488166, 0.395800167191347, 0.402594186955394, 0.409425801546448,
                               0.41629256085041), tolerance = 1e-4)
  expect_equal(
    pr$std.error,
    c(
      0.6191, 0.52685, 0.44139, 0.3675, 0.31345, 0.29055, 0.30588,
      0.3545, 0.42515, 0.50873, 0.59986, 0.69557, 0.79422
    ),
    tolerance = 1e-4
  )
  nd <- data_grid(m1, "var_cont")
  pr2 <- suppressWarnings(predict(
    m1,
    newdata = nd,
    se.fit = TRUE,
    re.form = NA,
    allow.new.levels = TRUE,
    type = "link"
  ))
  expect_equal(pr$std.error, link_se(m1, nd), tolerance = 1e-4, ignore_attr = TRUE)
})


m2 <- lme4::glmer(
  outcome ~ var_binom * poly(var_cont, degree = 2, raw = TRUE) + (1 | group),
  data = dat,
  family = binomial(link = "logit")
)

test_that("se-sorting", {
  pr <- ggpredict(m2, c("var_cont", "var_binom"), verbose = FALSE)
  expect_equal(
    pr$predicted[1:10],
    c(
      0.166784864613204, 0.0615489873135249, 0.224095606762232, 0.141279183688389,
      0.281091987683061, 0.250512693421789, 0.331840641853432, 0.354819954638596,
      0.371819795779451, 0.422913790544266
    ),
    tolerance = 1e-4
  )
  expect_equal(
    pr$std.error[1:10],
    c(
      1.3447, 3.6575, 0.92088, 2.3411, 0.59547, 1.3577, 0.38439,
      0.76036, 0.30262, 0.59493
    ),
    tolerance = 1e-4
  )
  nd <- data_grid(m2, c("var_cont", "var_binom"))
  pr2 <- suppressWarnings(predict(
    m2,
    newdata = nd,
    se.fit = TRUE,
    re.form = NA,
    allow.new.levels = TRUE,
    type = "link"
  ))
  expect_equal(
    pr$std.error[order(pr$group, pr$x)],
    link_se(m2, nd),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
})


test_that("glmer, standard errors and CI on link scale", {
  pr <- ggpredict(m1, "var_cont [-1,0,1]", verbose = FALSE)
  nd <- data_grid(m1, "var_cont [-1,0,1]")
  link_pred <- list(
    fit = suppressWarnings(predict(m1, newdata = nd, re.form = NA, type = "link")),
    se.fit = link_se(m1, nd)
  )
  # standard errors are on the link scale and use vcov(), like emmeans
  expect_equal(pr$std.error, link_pred$se.fit, tolerance = 1e-4, ignore_attr = TRUE)
  # CI are back-transformed from the link scale
  expect_equal(
    pr$conf.low,
    stats::plogis(link_pred$fit - stats::qnorm(0.975) * link_pred$se.fit),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(
    pr$conf.high,
    stats::plogis(link_pred$fit + stats::qnorm(0.975) * link_pred$se.fit),
    tolerance = 1e-4,
    ignore_attr = TRUE
  )
  expect_equal(pr$predicted, stats::plogis(link_pred$fit), tolerance = 1e-4, ignore_attr = TRUE)
})
