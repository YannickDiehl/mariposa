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
