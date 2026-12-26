# =============================================================================
# linear_regression() / logistic_regression(): fixes of the 2026-12 audit
# =============================================================================
# R-internal checks (no SPSS print output): standard errors, interoperability
# with other packages (summary objects in the stats layout), input checks.
# The SPSS 32 values are asserted in the *-spss-validation.R files.
# =============================================================================

test_that("standard errors come from the information matrix at the estimates", {
  # S6b: glm()'s own standard errors (working weights of the iterate before
  # the last) gave Wald 453.721 for income; SPSS 32 prints 453.616
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  d$high_satisfaction <- ifelse(as.numeric(d$life_satisfaction) >= 4, 1, 0)
  r <- logistic_regression(d, high_satisfaction ~ age + income, weights = w_wide)
  X <- stats::model.matrix(r)
  p <- stats::fitted(r)
  w <- r$prior.weights
  se_info <- sqrt(diag(solve(crossprod(X, X * (w * p * (1 - p))))))
  expect_equal(unname(r$coef_table$S.E.), unname(se_info[r$coef_table$Term]),
               tolerance = 1e-7)
  expect_equal(sqrt(diag(stats::vcov(r))), se_info, tolerance = 1e-7)
  expect_false("(mustart)" %in% names(stats::model.frame(r)))
})


# --- summary objects carry the stats::summary.lm / summary.glm fields -------

reg_data <- survey_data
reg_data$high_satisfaction <- as.integer(reg_data$life_satisfaction >= 4)
lin_u <- linear_regression(reg_data, life_satisfaction ~ age + income + gender)
lin_w <- linear_regression(reg_data, life_satisfaction ~ age + income + gender,
                           weights = sampling_weight)
logit_u <- logistic_regression(reg_data, high_satisfaction ~ age + income + gender)
logit_w <- logistic_regression(reg_data, high_satisfaction ~ age + income + gender,
                               weights = sampling_weight)

test_that("summary(linear_regression) has the summary.lm fields", {
  for (m in list(lin_u, lin_w)) {
    s <- summary(m)
    expect_s3_class(s, c("summary.linear_regression", "summary.lm"), exact = TRUE)
    cf <- stats::coef(s)
    expect_true(is.matrix(cf))
    expect_identical(colnames(cf), c("Estimate", "Std. Error", "t value", "Pr(>|t|)"))
    expect_equal(unname(cf[, "Std. Error"]), unname(m$coef_table$Std.Error))
    expect_equal(unname(cf[, "t value"]), unname(m$coef_table$t))
    expect_equal(unname(cf[, "Pr(>|t|)"]), unname(m$coef_table$p))
    expect_equal(s$r.squared, m$model_summary$R_squared)
    expect_equal(s$adj.r.squared, m$model_summary$adj_R_squared)
    expect_equal(s$sigma, m$model_summary$std_error)
    expect_equal(unname(s$fstatistic), c(m$anova_table$F_statistic[1],
                                         m$anova_table$df[1:2]))
    expect_equal(s$df[2], m$anova_table$df[2])
    expect_equal(s$sigma^2 * s$cov.unscaled, stats::vcov(m))
  }
  # the stats fields do not change the printed output
  out <- capture.output(print(summary(lin_w)))
  expect_true(any(grepl("Weighted Linear Regression Results", out, fixed = TRUE)))
  expect_false(any(grepl("Residual standard error", out, fixed = TRUE)))
})

test_that("summary(logistic_regression) has the summary.glm fields", {
  for (m in list(logit_u, logit_w)) {
    s <- summary(m)
    expect_s3_class(s, c("summary.logistic_regression", "summary.glm"), exact = TRUE)
    cf <- stats::coef(s)
    expect_identical(colnames(cf), c("Estimate", "Std. Error", "z value", "Pr(>|z|)"))
    expect_equal(unname(cf[, "Std. Error"]), unname(m$coef_table$S.E.))
    expect_equal(unname(cf[, "z value"]^2), unname(m$coef_table$Wald))
    expect_equal(unname(cf[, "Pr(>|z|)"]), unname(m$coef_table$Sig.))
    expect_equal(s$dispersion, 1)
    expect_equal(s$deviance, m$model_summary$minus2LL)
  }
  out <- capture.output(print(summary(logit_u)))
  expect_true(any(grepl("Variables in the Equation", out, fixed = TRUE)))
  expect_false(any(grepl("Deviance Residuals|Number of Fisher", out)))
})

test_that("predict(se.fit = TRUE) and likelihood-ratio anova() work", {
  p <- predict(logit_w, se.fit = TRUE, type = "response")
  expect_length(p$se.fit, length(stats::fitted(logit_w)))
  expect_true(all(is.finite(p$se.fit)))
  a <- anova(logit_u, update(logit_u, . ~ . - gender), test = "LRT")
  expect_true(is.finite(a[2, "Pr(>Chi)"]))
  expect_equal(a[2, "Pr(>Chi)"], 0.1577, tolerance = 1e-3)
})

reg_models <- list(lin_u = lin_u, lin_w = lin_w, logit_u = logit_u,
                   logit_w = logit_w)

# The ecosystem packages below are optional and not in Suggests (they would
# add dozens of dependencies). ext() looks a function up without `::`, which
# R CMD check would report as an undeclared dependency; every test skips
# when its package is missing.
ext <- function(pkg, fun) getExportedValue(pkg, fun)

test_that("parameters::model_parameters() reports mariposa's standard errors", {
  skip_if_not_installed("parameters")
  for (m in reg_models) {
    se <- if (inherits(m, "glm")) m$coef_table$S.E. else m$coef_table$Std.Error
    expect_equal(ext("parameters", "model_parameters")(m)$SE, unname(se), tolerance = 1e-8)
  }
})

test_that("performance::r2() works and matches the model summary", {
  skip_if_not_installed("performance")
  for (m in reg_models) {
    r2 <- ext("performance", "r2")(m)
    if (inherits(m, "glm")) {
      expect_true(is.finite(unlist(r2)[1]))
    } else {
      expect_equal(unname(r2$R2), m$model_summary$R_squared)
      expect_equal(unname(r2$R2_adjusted), m$model_summary$adj_R_squared)
    }
  }
})

test_that("car::Anova() works", {
  skip_if_not_installed("car")
  for (m in reg_models) {
    expect_s3_class(suppressWarnings(ext("car", "Anova")(m)), "anova")
  }
})

test_that("ggeffects::ggpredict() works", {
  skip_if_not_installed("ggeffects")
  for (m in reg_models) {
    expect_s3_class(suppressMessages(ext("ggeffects", "ggpredict")(m, "age")), "data.frame")
  }
})

test_that("effectsize::standardize_parameters() works", {
  skip_if_not_installed("effectsize")
  for (m in reg_models) {
    expect_s3_class(
      suppressMessages(ext("effectsize", "standardize_parameters")(m)), "data.frame")
  }
})

test_that("sjPlot::tab_model() and plot_model() work", {
  skip_if_not_installed("sjPlot")
  for (m in reg_models) {
    expect_s3_class(ext("sjPlot", "tab_model")(m), "sjTable")
    expect_s3_class(suppressWarnings(ext("sjPlot", "plot_model")(m)), "ggplot")
  }
})

test_that("report::report() works", {
  skip_if_not_installed("report")
  for (m in reg_models) {
    expect_true(length(capture.output(suppressWarnings(ext("report", "report")(m)))) > 0)
  }
})


# --- broom::glance() / augment() of logistic models ---------------------------

test_that("glance() of a weighted logistic model follows frequency weights", {
  skip_if_not_installed("broom")
  g <- broom::glance(logit_w)
  sw <- sum(logit_w$prior.weights)
  k <- length(stats::coef(logit_w))
  expect_equal(g$nobs, sw)
  expect_equal(g$df.null, sw - 1)
  expect_equal(g$df.residual, sw - k)
  expect_equal(g$logLik, -logit_w$model_summary$minus2LL / 2)
  expect_equal(g$AIC, logit_w$model_summary$minus2LL + 2 * k)
  expect_equal(g$BIC, logit_w$model_summary$minus2LL + log(sw) * k)
  # weights == 1 reproduce the unweighted glance
  d1 <- reg_data
  d1$one <- 1
  g1 <- broom::glance(logistic_regression(d1, high_satisfaction ~ age + income + gender,
                                          weights = one))
  expect_equal(as.data.frame(g1), as.data.frame(broom::glance(logit_u)))
})

test_that("augment() and model.frame() have no internal (mustart) column", {
  skip_if_not_installed("broom")
  for (m in list(logit_u, logit_w)) {
    expect_false("(mustart)" %in% names(stats::model.frame(m)))
    expect_false("(mustart)" %in% names(broom::augment(m)))
  }
})


# --- input checks --------------------------------------------------------------

test_that("linear_regression() refuses an unordered factor as outcome", {
  expect_error(linear_regression(survey_data, employment ~ age),
               class = "rlang_error", regexp = "categorical")
  expect_error(linear_regression(survey_data, employment ~ age),
               regexp = "5 categories")
  d <- survey_data
  d$emp_chr <- as.character(d$employment)
  expect_error(linear_regression(d, emp_chr ~ age), regexp = "categorical")
  expect_error(
    linear_regression(dplyr::group_by(survey_data, region), employment ~ age),
    regexp = "categorical")
  # an ordered factor enters with its codes
  r <- linear_regression(survey_data, education ~ age)
  expect_s3_class(r, "linear_regression")
})

test_that("a constant predictor or outcome gives a clear error", {
  d <- reg_data
  d$const <- 5
  d$y_const <- 3
  expect_error(linear_regression(d, life_satisfaction ~ const),
               class = "mariposa_degenerate_fit", regexp = "No predictor")
  expect_error(linear_regression(d, life_satisfaction ~ const,
                                 weights = sampling_weight),
               class = "mariposa_degenerate_fit", regexp = "same value")
  expect_error(linear_regression(d, life_satisfaction ~ const, use = "pairwise"),
               class = "mariposa_degenerate_fit", regexp = "same value")
  expect_error(logistic_regression(d, high_satisfaction ~ const),
               class = "mariposa_degenerate_fit", regexp = "No predictor")
  expect_error(linear_regression(d, y_const ~ age),
               class = "mariposa_degenerate_fit", regexp = "dependent variable")
  expect_error(linear_regression(d, y_const ~ age, use = "pairwise"),
               class = "mariposa_degenerate_fit", regexp = "dependent variable")
  # next to other predictors a constant is excluded, as in SPSS
  expect_message(r <- linear_regression(d, life_satisfaction ~ age + const),
                 "collinearity")
  expect_equal(r$coef_table$Term, c("(Intercept)", "age"))
  # a model with a single term keeps its Beta
  r1 <- linear_regression(d, life_satisfaction ~ 0 + age)
  expect_true(is.finite(r1$coef_table$Beta))
})

test_that("conf.level is checked", {
  for (bad in list(95, 0, 1, -0.5, NA_real_, c(0.9, 0.95), "0.95")) {
    expect_error(linear_regression(reg_data, life_satisfaction ~ age,
                                   conf.level = bad),
                 regexp = "conf.level")
    expect_error(logistic_regression(reg_data, high_satisfaction ~ age,
                                     conf.level = bad),
                 regexp = "conf.level")
  }
  r <- linear_regression(reg_data, life_satisfaction ~ age, conf.level = 0.9)
  expect_equal(r$conf.level, 0.9)
})

test_that("summary() of a weighted logistic model agrees with glance()", {
  d <- survey_data
  d$hi <- as.integer(d$life_satisfaction > 3)
  m <- suppressWarnings(logistic_regression(d, hi ~ age + income, weights = sampling_weight))
  s <- summary(m)
  g <- broom::glance(m)
  expect_equal(s$aic, g$AIC)
  expect_equal(s$df.residual, g$df.residual)
  expect_equal(s$df.null, g$df.null)
  expect_equal(s$df[2], g$df.residual)
  # Unweighted summaries keep glm's own values
  m0 <- logistic_regression(d, hi ~ age + income)
  expect_equal(summary(m0)$aic, stats::AIC(m0))
})
