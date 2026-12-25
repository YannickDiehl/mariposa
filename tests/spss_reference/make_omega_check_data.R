# ============================================================================
# omega_check.sav - which omega does SPSS RELIABILITY /MODEL=OMEGA compute?
# ============================================================================
# IBM documents that /MODEL=OMEGA (SPSS 27.0.1+) fits a one-factor model
# without error covariances, but not the estimator or the denominator. On
# survey_data the candidates cannot be told apart: a 3-item one-factor model
# is just-identified (model-implied = observed covariance), and the 4-item
# trust + life_satisfaction set is a Heywood case.
#
# This dataset is built so that every candidate gives a different value:
# items 1-4 load on a general factor, items 5-7 share a strong method factor
# and have about 2.4 times the SD, so the one-factor model misfits clearly.
#
#   denominator: model-implied (sum l)^2 + sum theta   vs.  observed 1'S1
#   estimator:   maximum likelihood                    vs.  ULS / principal axis
#   metric:      raw (covariance)                      vs.  standardized
#
# Run from the package root: Rscript tests/spss_reference/make_omega_check_data.R
# Syntax: tests/spss_reference/syntax/reliability_omega.sps
# ============================================================================

set.seed(20261103)
n <- 500
g <- stats::rnorm(n)
m <- stats::rnorm(n)
core <- sapply(c(.75, .70, .65, .60), function(l) {
  l * g + sqrt(1 - l^2) * stats::rnorm(n)
})
meth <- sapply(c(.25, .20, .25), function(l) {
  2.5 * (l * g + .75 * m + sqrt(1 - l^2 - .75^2) * stats::rnorm(n))
})
omega_check <- as.data.frame(round(cbind(core, meth) * 1.2 + 5, 0))
names(omega_check) <- paste0("item", 1:7)
omega_check$id <- seq_len(n)
# wide-range frequency weight as in the 0.7.4 reference syntax (never x.5)
omega_check$w <- 0.35 + (omega_check$id %% 10) * 0.30

haven::write_sav(omega_check, "tests/testthat/fixtures/spss/omega_check.sav")

# --- Candidate values (unweighted) -------------------------------------------
x <- omega_check[, paste0("item", 1:7)]
S <- stats::cov(x)
R <- stats::cor(x)
s <- sqrt(diag(S))
candidates <- function(l, th) {
  c(model_raw = sum(l * s)^2 / (sum(l * s)^2 + sum(th * s^2)),
    model_std = sum(l)^2 / (sum(l)^2 + sum(th)),
    obs_raw   = sum(l * s)^2 / sum(S),
    obs_std   = sum(l)^2 / sum(R))
}
# The ML function has two local optima here. factanal's default start
# (= SPSS FACTOR's) converges to the method cluster (items 5-7); the global
# optimum (lower ML discrepancy, found by lavaan) is the general factor.
ml <- stats::factanal(covmat = R, factors = 1, n.obs = n)
l_ml <- as.numeric(ml$loadings)
ml_g <- stats::factanal(covmat = R, factors = 1, n.obs = n,
                        start = c(rep(.5, 4), rep(.95, 3)))
l_mlg <- as.numeric(ml_g$loadings)
f_ml <- function(l) {
  sig <- tcrossprod(l) + diag(1 - l^2)
  log(det(sig)) + sum(diag(R %*% solve(sig))) - log(det(R)) - ncol(R)
}
cat(sprintf("ML discrepancy: default start %.5f, global %.5f\n",
            f_ml(l_ml), f_ml(l_mlg)))
out <- rbind(ML_local  = candidates(l_ml,  as.numeric(ml$uniquenesses)),
             ML_global = candidates(l_mlg, as.numeric(ml_g$uniquenesses)))
if (requireNamespace("psych", quietly = TRUE)) {
  l_uls <- as.numeric(psych::fa(x, 1, fm = "uls")$loadings)
  out <- rbind(out, ULS = candidates(l_uls, 1 - l_uls^2))
}
k <- ncol(x)
cat(sprintf("alpha = %.4f\n", k / (k - 1) * (1 - sum(diag(S)) / sum(S))))
print(round(out, 4))
# Candidates (2026-11-03):
#              model_raw model_std obs_raw obs_std
#   ML_local      0.7632    0.6187  0.7139  0.4704
#   ML_global     0.4653    0.6729  0.3182  0.5852
#   ULS           0.5696    0.7034  0.4593  0.6766
#   alpha = 0.6844
# SPSS 32 (2026-12-25, outputs/omega_check_output.txt) reports .647, none
# of these candidates: /MODEL=OMEGA estimates the loadings in closed form
# from the covariance matrix (Spearman triads) and divides by the observed
# sum-score variance 1'S1. mariposa 0.7.6 does the same
# (.omega_one_factor() in R/reliability.R):
triad <- function(S) {
  k <- ncol(S)
  l <- sapply(seq_len(k), function(i) {
    pr <- utils::combn(setdiff(seq_len(k), i), 2)
    sqrt(sum(S[i, pr[1, ]] * S[i, pr[2, ]]) / sum(S[cbind(pr[1, ], pr[2, ])]))
  })
  sum(l)^2 / sum(S)
}
cat(sprintf("closed form (SPSS) = %.4f\n", triad(S)))
#   closed form (SPSS) = 0.6470
