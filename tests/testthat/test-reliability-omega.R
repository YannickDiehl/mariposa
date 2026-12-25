# =============================================================================
# MCDONALD'S OMEGA — internal checks
# =============================================================================
# reliability() computes omega as SPSS RELIABILITY /MODEL=OMEGA does: closed-
# form one-factor loadings from the (weighted) covariance matrix (Spearman
# triads) over the observed sum-score variance. The SPSS 32 reference values
# are asserted in test-reliability-spss-validation.R. This file checks:
#   1. the formula against a brute-force pair enumeration (unweighted and
#      weighted),
#   2. parameter recovery on simulated congeneric data,
#   3. guard tests (k < 3, omega if deleted for k = 3, negative covariances,
#      grouping).
# The w == 1 reduction lives in test-weights-invariance.R.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)

# --- Simulated congeneric data (known loadings) ------------------------------
# x_i = lambda_i * eta + sqrt(theta_i) * e_i with Var(eta) = Var(e_i) = 1,
# so the population correlation-metric omega is
# (sum lambda)^2 / ((sum lambda)^2 + sum theta).

make_congeneric <- function(n = 5000, lambda = c(0.8, 0.7, 0.6, 0.5),
                            seed = 20260703) {
  set.seed(seed)
  theta <- 1 - lambda^2
  eta <- rnorm(n)
  items <- vapply(seq_along(lambda), function(i) {
    lambda[i] * eta + sqrt(theta[i]) * rnorm(n)
  }, numeric(n))
  colnames(items) <- paste0("x", seq_along(lambda))
  as_tibble(as.data.frame(items))
}

true_omega <- function(lambda) {
  theta <- 1 - lambda^2
  sum(lambda)^2 / (sum(lambda)^2 + sum(theta))
}

cong <- make_congeneric()
cong_lambda <- c(0.8, 0.7, 0.6, 0.5)


# Brute-force oracle: enumerate every pair of other items explicitly
omega_bruteforce <- function(S) {
  k <- ncol(S)
  lambda <- vapply(seq_len(k), function(i) {
    pr <- utils::combn(setdiff(seq_len(k), i), 2)
    num <- sum(S[i, pr[1, ]] * S[i, pr[2, ]])
    den <- sum(S[cbind(pr[1, ], pr[2, ])])
    sqrt(num / den)
  }, numeric(1))
  sum(lambda)^2 / sum(S)
}

test_that("omega equals the brute-force triad formula on the covariance matrix", {
  res <- reliability(cong, x1, x2, x3, x4)
  S <- stats::cov(as.matrix(cong[, c("x1", "x2", "x3", "x4")]))
  expect_equal(res$omega, omega_bruteforce(S), tolerance = 1e-12)
  for (i in 1:4) {
    expect_equal(res$item_total$omega_if_deleted[i],
                 omega_bruteforce(S[-i, -i]), tolerance = 1e-12)
  }
})


test_that("weighted omega uses the weighted covariance matrix", {
  set.seed(99)
  wts <- runif(nrow(cong), 0.5, 1.5)
  dat <- mutate(cong, w = wts)
  res <- reliability(dat, x1, x2, x3, x4, weights = w)
  Sw <- mariposa:::.weighted_cov(as.matrix(cong[, c("x1", "x2", "x3", "x4")]), wts)
  expect_equal(res$omega, omega_bruteforce(Sw), tolerance = 1e-12)
})


test_that("omega recovers the population value on congeneric data", {
  res <- reliability(cong, x1, x2, x3, x4)
  target <- true_omega(cong_lambda)   # 0.7494 for lambda = .8/.7/.6/.5
  expect_true(is.finite(res$omega))
  # Sampling error bound at n = 5000: ~0.02 around the population omega
  expect_lt(abs(res$omega - target), 0.02)
  expect_gt(res$omega, res$alpha - 0.05)
})


test_that("a reverse-coded item: omega is NA with a warning, alpha still computed", {
  dat <- mutate(cong, x4 = -x4)
  expect_warning(res <- reliability(dat, x1, x2, x3, x4),
                 "negative or zero covariances")
  expect_true(is.na(res$omega))
  expect_equal(res$omega_note, "negative or zero item covariances")
  # Without x4 the remaining items are fine (SPSS prints this cell)
  expect_true(is.finite(res$item_total$omega_if_deleted[4]))
  expect_true(all(is.na(res$item_total$omega_if_deleted[1:3])))
  out <- capture.output(print(summary(res)))
  expect_true(any(grepl("negative or zero covariances", out)))
})


test_that("k = 2 items: omega is NA with a warning, alpha still computed", {
  expect_warning(
    res <- reliability(cong, x1, x2),
    "at least 3 items"
  )
  expect_true(is.na(res$omega))
  expect_null(res$omega_std)
  expect_true(all(is.na(res$item_total$omega_if_deleted)))
  expect_true(is.finite(res$alpha))
  expect_true(is.finite(res$alpha_standardized))
})


test_that("omega_if_deleted: one finite value per item for k >= 4", {
  res <- reliability(cong, x1, x2, x3, x4)
  oid <- res$item_total$omega_if_deleted
  expect_length(oid, 4L)
  expect_true(all(is.finite(oid)))
  # Deleting the strongest item (x1, lambda = .8) must hurt omega the most
  expect_equal(which.min(oid), 1L)
})


test_that("omega_if_deleted: NA for k = 3 (SPSS needs 4 items)", {
  res <- reliability(cong, x1, x2, x3)
  expect_true(is.finite(res$omega))
  expect_length(res$item_total$omega_if_deleted, 3L)
  expect_true(all(is.na(res$item_total$omega_if_deleted)))
})


test_that("grouped data returns a finite omega per group", {
  dat <- mutate(cong, g = factor(rep(c("A", "B"), length.out = nrow(cong))))
  res <- dat %>% group_by(g) %>% reliability(x1, x2, x3, x4)

  expect_length(res$groups, 2L)
  for (grp in res$groups) {
    expect_true(is.finite(grp$omega))
    expect_length(grp$item_total$omega_if_deleted, 4L)
  }
})


test_that("existing alpha fields are unchanged by the omega extension", {
  # The omega computation must not perturb the alpha path: recompute alpha
  # by the classical formula from the covariance matrix.
  res <- reliability(cong, x1, x2, x3, x4)
  S <- stats::cov(as.matrix(cong[, c("x1", "x2", "x3", "x4")]))
  k <- 4
  alpha_manual <- (k / (k - 1)) * (1 - sum(diag(S)) / sum(S))
  expect_equal(res$alpha, alpha_manual, tolerance = 1e-10)
})

test_that("3-item scales explain the NA omega_deleted column in the output", {
  data(survey_data)
  rel <- reliability(survey_data, trust_government, trust_media, trust_science)
  out <- capture.output(print(summary(rel)))
  expect_true(all(is.na(rel$item_total$omega_if_deleted)))
  expect_true(any(grepl("requires at least 4 items", out)))
})
