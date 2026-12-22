skip_on_os(c("mac", "solaris"))
skip_if_not_installed("MASS")
skip_if_not_installed("effects")
skip_if_not_installed("emmeans")
skip_if_not_installed("withr")

withr::with_options(
  list(contrasts = c("contr.treatment", "contr.poly")),
  {
    data(housing, package = "MASS")
    fit <- MASS::polr(Sat ~ Infl + Type + Cont, weights = Freq, data = housing)

    test_that("ggpredict, polr", {
      pr <- ggpredict(fit, "Infl")
      expect_equal(
        pr$predicted[c(1, 4, 7, 2, 5, 8, 3, 6, 9)],
        as.vector(do.call(rbind, as.list(predict(fit, newdata = data_grid(fit, "Infl"), type = "probs")))),
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      expect_snapshot(print(pr))
      pr <- ggpredict(fit, c("Infl", "Type"))
      pr$response.level <- factor(pr$response.level, levels = c("Low", "Medium", "High"))
      expect_equal(
        as.vector(do.call(rbind, as.list(predict(fit, newdata = data_grid(fit, c("Infl", "Type")), type = "probs")))),
        pr$predicted[order(pr$response.level, pr$group)],
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      pr <- ggpredict(fit, c("Infl", "Type", "Cont"))
      pr$response.level <- factor(pr$response.level, levels = c("Low", "Medium", "High"))
      expect_equal(
        as.vector(do.call(
          rbind,
          as.list(predict(fit, newdata = data_grid(fit, c("Infl", "Type", "Cont")), type = "probs"))
        )),
        pr$predicted[order(pr$response.level, pr$facet, pr$group)],
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
    })

    test_that("ggaverage, polr, weights", {
      skip_if_not_installed("marginaleffects")
      pr <- ggaverage(fit, "Infl")
      pr2 <- marginaleffects::avg_predictions(fit, variables = "Infl")
      expect_equal(
        pr$predicted,
        c(0.45941, 0.26685, 0.27374, 0.33072, 0.27537, 0.39392, 0.19755, 0.23777, 0.56469),
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      expect_equal(
        pr$predicted[c(1, 4, 7, 2, 5, 8, 3, 6, 9)],
        pr2$estimate,
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      # test proper print output
      expect_snapshot(print(pr))
      expect_snapshot(format(pr))
      # with weights
      pr <- ggaverage(fit, "Infl", weights = "Freq")
      pr2 <- marginaleffects::avg_predictions(fit, variables = "Infl", wts = "Freq")
      expect_equal(
        pr$predicted,
        c(0.4489, 0.27129, 0.27981, 0.31999, 0.27757, 0.40244, 0.18882, 0.23581, 0.57537),
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      expect_equal(
        pr$predicted[c(1, 4, 7, 2, 5, 8, 3, 6, 9)],
        pr2$estimate,
        ignore_attr = TRUE,
        tolerance = 1e-3
      )
      pr <- ggaverage(fit, c("Infl", "Type"), weights = "Freq")
      expect_snapshot(print(pr, collapse_tables = TRUE))
    })

    test_that("ggemmeans, polr", {
      pr <- ggemmeans(fit, "Infl")
      expect_identical(nrow(pr), 9L)
      pr <- ggemmeans(fit, c("Infl", "Type"))
      expect_identical(nrow(pr), 36L)
      pr <- ggemmeans(fit, c("Infl", "Type", "Cont"))
      expect_identical(nrow(pr), 72L)
    })

    test_that("ggpredict, polr", {
      pr1 <- ggpredict(fit, "Infl [Low,High]")
      expect_identical(nrow(pr1), 6L)
      pr2 <- ggpredict(fit, c("Infl [Low,High]", "Type [Tower]"))
      expect_identical(nrow(pr2), 6L)
      pr3 <- ggpredict(fit, c("Infl [Medium,Low]", "Type [Terrace]", "Cont [Low]"))
      expect_identical(nrow(pr3), 6L)
      expect_equal(pr1$predicted, pr2$predicted, tolerance = 1e-3)
    })

    test_that("ggemmeans, polr", {
      pr1 <- ggemmeans(fit, "Infl [Low,High]")
      expect_equal(pr1$predicted, c(0.45941, 0.26685, 0.27374, 0.19755, 0.23777, 0.56469), tolerance = 1e-3)
      expect_identical(nrow(pr1), 6L)
      pr2 <- ggemmeans(fit, c("Infl [Low,High]", "Type [Tower]"))
      expect_equal(pr2$predicted, c(0.33827, 0.28572, 0.37601, 0.12423, 0.19175, 0.68401), tolerance = 1e-3)
      expect_identical(nrow(pr2), 6L)
      pr3 <- ggemmeans(fit, c("Infl [Medium,Low]", "Type [Terrace]", "Cont [Low]"))
      expect_identical(nrow(pr3), 6L)
    })

    test_that("ggpredict, polr", {
      pr <- ggpredict(fit, "Infl [Low,High]", condition = c(Type = "Tower"))
      expect_identical(nrow(pr), 6L)
      pr <- ggpredict(fit, c("Infl [Low,High]", "Type [Tower]"), condition = c(Cont = "Low"))
      expect_identical(nrow(pr), 6L)
    })

    test_that("ggemmeans, polr", {
      pr <- ggemmeans(fit, "Infl [Low,High]", condition = c(Type = "Tower"))
      expect_identical(nrow(pr), 6L)
      expect_equal(pr$predicted, c(0.33827, 0.28572, 0.37601, 0.12423, 0.19175, 0.68401), tolerance = 1e-3)
      pr <- ggemmeans(fit, c("Infl [Low,High]", "Type [Tower]"), condition = c(Cont = "Low"))
      expect_identical(nrow(pr), 6L)
    })

    test_that("ggpredict, polr, standard errors include the thresholds", {
      skip_if_not_installed("marginaleffects")
      # derivatives of the inverse links at the predicted probabilities
      slopes <- list(
        logistic = function(p) stats::dlogis(stats::qlogis(p)),
        probit = function(p) stats::dnorm(stats::qnorm(p)),
        cloglog = function(p) -(1 - p) * log(1 - p),
        cauchit = function(p) stats::dcauchy(stats::qcauchy(p))
      )
      for (method in names(slopes)) {
        model <- MASS::polr(
          Sat ~ Infl + Type + Cont,
          weights = Freq, data = housing, method = method, Hess = TRUE,
          start = c(stats::coef(fit), fit$zeta)
        )
        out <- as.data.frame(ggpredict(model, "Infl"))
        out <- out[order(match(out$response.level, model$lev), out$x), ]
        grid <- data.frame(Infl = levels(housing$Infl), Type = "Tower", Cont = "Low")
        expected <- marginaleffects::predictions(model, newdata = grid, type = "probs")
        expected <- expected[order(match(expected$group, model$lev), match(expected$Infl, grid$Infl)), ]
        expect_equal(out$predicted, expected$estimate, tolerance = 1e-5)
        expect_equal(out$std.error * slopes[[method]](out$predicted), expected$std.error, tolerance = 1e-3)
        expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))
      }
    })

    test_that("ggpredict, polr, arguments vcov, ci_level and interval", {
      out <- ggpredict(fit, "Infl")
      out2 <- ggpredict(fit, "Infl", vcov = 4 * vcov(fit))
      expect_equal(out2$std.error, 2 * out$std.error, tolerance = 1e-6)
      out3 <- ggpredict(fit, "Infl", ci_level = 0.5)
      tcrit <- stats::qt(0.75, df = insight::get_df(fit, type = "wald"))
      conf_high <- stats::plogis(stats::qlogis(out$predicted) + tcrit * out$std.error)
      expect_equal(out3$conf.high, conf_high, tolerance = 1e-6)
      # there are only confidence intervals
      out4 <- ggpredict(fit, "Infl", interval = "prediction")
      expect_equal(out4$conf.high, out$conf.high, tolerance = 1e-6)
      expect_false(attr(out4, "prediction.interval"))
      # covariance matrix without thresholds
      slopes <- names(stats::coef(fit))
      expect_message(
        {
          out5 <- ggpredict(fit, "Infl", vcov = vcov(fit)[slopes, slopes])
        },
        "Could not compute variance-covariance matrix"
      )
      expect_equal(out5$predicted, out$predicted, tolerance = 1e-6)
    })

    test_that("ggpredict, polr, probabilities close to zero and one", {
      set.seed(3)
      d <- data.frame(x = rnorm(500))
      d$y <- cut(2 * d$x + log(rexp(500)), c(-Inf, -2, 0, 2, Inf), labels = c("A", "B", "C", "D"))
      model <- MASS::polr(y ~ x, data = d, method = "cloglog", Hess = TRUE)
      out <- as.data.frame(ggpredict(model, "x [-6,-0.6,1,4]"))
      expect_false(anyNA(out$conf.low))
      expect_true(all(out$conf.low <= out$predicted & out$predicted <= out$conf.high))
      # P(y = "D") = exp(-exp(threshold - eta)) on the scale log(-log(1 - p))
      out <- out[out$x == -0.6 & out$response.level == "D", ]
      expect_lt(out$conf.high, 1e-6)
    })

    test_that("ggpredict, polr, terms with transformations, contrasts and special names", {
      skip_if_not_installed("marginaleffects")
      set.seed(2)
      d <- data.frame(income = rlnorm(400, 1, 1.2), g = factor(sample(c("m", "w", "x"), 400, TRUE)))
      latent <- 0.7 * log(d$income) + 0.4 * (d$g == "w") + rlogis(400)
      d$y <- cut(latent, c(-Inf, 0, 1.5, Inf), labels = c("A", "B", "C"))
      # same model with default contrasts
      reference <- MASS::polr(y ~ log(income) * g, data = d, Hess = TRUE)
      d[["house income"]] <- d$income
      contrasts(d$g) <- contr.sum(3)
      model <- MASS::polr(y ~ log(`house income`) * g, data = d, Hess = TRUE)
      # no predictions for a negative income
      out <- suppressWarnings(ggpredict(model, c("g", "house income [-1,2,20]"), verbose = FALSE))
      out <- as.data.frame(out)
      expect_identical(is.na(out$std.error), out$group == "-1")
      out <- out[out$group != "-1", ]
      out <- out[order(match(out$response.level, model$lev), out$group, out$x), ]
      grid <- expand.grid(g = levels(d$g), income = c(2, 20))
      expected <- marginaleffects::predictions(reference, newdata = grid, type = "probs")
      expected <- expected[order(match(expected$group, model$lev), expected$rowid), ]
      expect_equal(out$predicted, expected$estimate, tolerance = 1e-3)
      expect_equal(out$std.error * out$predicted * (1 - out$predicted), expected$std.error, tolerance = 1e-3)
      # names in the variance-covariance matrix can have backticks
      out1 <- ggpredict(model, "house income [2,20]", verbose = FALSE)
      out2 <- ggpredict(model, "house income [2,20]", vcov = vcov(model), verbose = FALSE)
      expect_equal(out2$std.error, out1$std.error, tolerance = 1e-6)
      expect_false(anyNA(out2$std.error))
    })

    test_that("get_predictions, polr, without terms", {
      grid <- data_grid(fit, "Infl")
      out <- get_predictions(fit, data_grid = grid)
      expect_identical(nrow(out), 9L)
      expected <- ggpredict(fit, "Infl")
      expect_equal(sort(out$std.error), sort(expected$std.error), tolerance = 1e-6)
    })

    test_that("ggpredict, polr, loglog link", {
      skip_if_not_installed("marginaleffects")
      model <- MASS::polr(
        Sat ~ Infl + Type + Cont,
        weights = Freq, data = housing, method = "loglog", Hess = TRUE,
        start = c(stats::coef(fit), fit$zeta)
      )
      grid <- data_grid(fit, "Infl")
      out <- get_predictions(model, data_grid = grid, terms = "Infl", link_inverse = function(x) exp(-exp(-x)))
      out <- out[order(match(out$response.level, model$lev), out$Infl), ]
      expected <- marginaleffects::predictions(model, newdata = grid, type = "probs")
      expected <- expected[order(match(expected$group, model$lev), expected$Infl), ]
      expect_equal(out$std.error * -out$predicted * log(out$predicted), expected$std.error, tolerance = 1e-3)
      expect_true(all(out$conf.low < out$predicted & out$predicted < out$conf.high))
    })

    test_that("ggpredict, polr, rows are sorted by focal terms", {
      out <- as.data.frame(ggpredict(fit, c("Infl", "Type", "Cont")))
      expect_identical(order(out$x, out$group, out$facet, match(out$response.level, fit$lev)), seq_len(nrow(out)))
    })

    test_that("ggpredict, polr, single value of the focal term", {
      single <- as.data.frame(ggpredict(fit, "Infl [High]"))
      several <- as.data.frame(ggpredict(fit, "Infl [Low,High]"))
      several <- several[several$x == "High", ]
      columns <- c("predicted", "std.error", "conf.low", "conf.high", "response.level")
      expect_equal(single[columns], several[columns], ignore_attr = TRUE, tolerance = 1e-6)
    })

    test_that("ggemmeans, polr", {
      p1 <- ggemmeans(fit, "Infl", condition = c(Type = "Tower", Cont = "Low"))
      p2 <- ggpredict(fit, "Infl")
      expect_equal(
        p1$predicted[p1$x == 1 & p1$response.level == "Low"],
        p2$predicted[p2$x == 1 & p2$response.level == "Low"],
        tolerance = 1e-3
      )
    })

    test_that("ggeffect, polr", {
      ggeffect(fit, "Infl")
      ggeffect(fit, c("Infl", "Type"))
      ggeffect(fit, c("Infl", "Type", "Cont"))
    })

    test_that("ggeffect, polr", {
      ggeffect(fit, "Infl [Low,High]")
      ggeffect(fit, c("Infl [Low,High]", "Type [Tower]"))
      ggeffect(fit, c("Infl [Medium,Low]", "Type [Terrace]", "Cont [Low]"))
    })
  }
)
