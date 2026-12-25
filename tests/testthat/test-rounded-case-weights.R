# =============================================================================
# SPSS case-weight rounding (NPAR TESTS, NONPAR CORR)
# =============================================================================
# SPSS replicates each case "as many times as indicated by the weight value
# rounded to the nearest integer" in NPAR TESTS and NONPAR CORR (IBM SPSS
# Statistics Algorithms). The oracle of this file is therefore the data set
# with every case repeated round(weight) times, analysed without weights.
# Weights of exactly .5 round half up (SPSS 32 check X13), not to the even
# number as base R's round() does: the oracle uses floor(weight + .5).
#
# Design weights near 1 (ALLBUS wghtpew: 0.50-1.25) all round to 1. The
# result is then the unweighted one, which the output has to say.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)

data(survey_data, envir = environment())

set.seed(20261207)
wide <- survey_data
wide$w <- round(exp(rnorm(nrow(wide), 0, 0.8)), 2)
spss_round <- function(w) floor(w + 0.5)    # SPSS rounds .5 half up
wide$w_int <- pmax(1, spss_round(wide$w))
expanded <- wide[rep(seq_len(nrow(wide)), spss_round(wide$w)), ]

near_one <- mutate(survey_data, w = sampling_weight)   # 0.70-1.40
no_effect_tag <- "[Unweighted: all weights round to 1]"

out_of <- function(x) capture.output(print(x))

# ---- binomial_test -----------------------------------------------------------

test_that("binomial_test equals the test on replicated cases", {
  # Group 1 is the first case that is still there after rounding: the first
  # case of `wide` may have a weight that rounds to 0
  for (p in c(0.5, 0.45)) {
    rw <- suppressWarnings(binomial_test(wide, gender, p = p, weights = w))
    ru <- binomial_test(expanded, gender, p = p)
    expect_equal(as.data.frame(rw), as.data.frame(ru))
  }
  first_dropped <- data.frame(x = c(0, 1, 1, 1, 0, 0), w = c(0.2, 1, 1, 1, 1, 1))
  r <- suppressWarnings(binomial_test(first_dropped, x, weights = w))
  expect_identical(r$results$cat1_name, "1")
})

test_that("binomial_test says when the weights have no effect", {
  expect_warning(r <- binomial_test(near_one, gender, weights = w),
                 "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_false(any(grepl("Weighted", s, fixed = TRUE)))
  expect_true(any(grepl("w (all weights round to 1)", s, fixed = TRUE)))
  # weights that change the counts keep the label
  r <- suppressWarnings(binomial_test(wide, gender, weights = w))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  expect_true(any(grepl("rounded to a whole number", out_of(summary(r)))))
})

test_that("whole-number weights are used without a warning", {
  expect_no_warning(r <- binomial_test(wide, gender, weights = w_int))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  ones <- mutate(survey_data, w = 1)
  expect_no_warning(r <- binomial_test(ones, gender, weights = w))
})

test_that("weights of exactly .5 round half up as in SPSS (X13)", {
  # The random weights contain halves, so every replicated-case oracle of
  # this file covers them too
  expect_true(any(wide$w %% 1 == 0.5))
  expect_equal(mariposa:::.w_round_case_weights(c(0.5, 1.5, 2.5, 0.49, NA)),
               c(1, 2, 3, 0, NA))

  # audit_checks_output.txt:924-929 (NPAR TESTS /BINOMIAL(.50)=x under
  # WEIGHT BY w with w = .5, 1.5, 2.5, 1)
  d <- data.frame(x = c(1, 1, 2, 2), w = c(0.5, 1.5, 2.5, 1))
  r <- binomial_test(d, x, weights = w)$results
  assert_spss(r$n1, 3, tier = "spec", what = "count", label = "X13 N group 1")
  assert_spss(r$n2, 4, tier = "spec", what = "count", label = "X13 N group 2")
  assert_spss(r$n_total, 7, tier = "spec", what = "count", label = "X13 N total")
  assert_spss(r$obs_prop1, 0.43, tier = "display", precision = 2,
              label = "X13 observed proportion group 1")
  assert_spss(r$obs_prop2, 0.57, tier = "display", precision = 2,
              label = "X13 observed proportion group 2")
  assert_spss(r$test_prop, 0.50, tier = "display", precision = 2,
              label = "X13 test proportion")
  assert_spss(r$p_value, 1.000, tier = "display", precision = 3,
              what = "p_value", label = "X13 exact sig. (2-tailed)")
})

test_that("cases whose weight rounds to 0 are reported", {
  d <- mutate(survey_data, w = ifelse(row_number() <= 10, 0.3, 2))
  expect_warning(r <- binomial_test(d, gender, weights = w), "10 cases")
  expect_equal(r$results$n_total, 2 * (nrow(d) - 10))
})

test_that("weights that all round to 0 are an error, not p = 1 with N = 0", {
  d <- mutate(survey_data, w = sampling_weight / sum(sampling_weight))
  # weights normalised to sum to 1 are also flagged before the error
  expect_warning(
    expect_error(binomial_test(d, gender, weights = w), "round to 0"),
    "sum to 1")
})

test_that("the weights variable itself stays unrounded as a test variable", {
  d <- data.frame(x = rep(c(1.2, 0.8), c(30, 20)))
  r <- suppressWarnings(binomial_test(d, x, weights = x))
  expect_setequal(c(r$results$cat1_name, r$results$cat2_name), c("0.8", "1.2"))
})

# ---- spearman_rho ------------------------------------------------------------

cor_table <- function(r) {
  out <- as.data.frame(r)
  out$n <- as.numeric(out$n)
  out
}

test_that("spearman_rho equals the correlation of replicated cases", {
  for (use in c("pairwise", "listwise")) {
    for (alt in c("two.sided", "greater")) {
      rw <- suppressWarnings(spearman_rho(
        wide, life_satisfaction, income, trust_media, weights = w,
        use = use, alternative = alt))
      ru <- spearman_rho(expanded, life_satisfaction, income, trust_media,
                         use = use, alternative = alt)
      expect_equal(cor_table(rw), cor_table(ru))
      expect_equal(rw$matrices[[1]]$n_obs, ru$matrices[[1]]$n_obs)
    }
  }
  rw <- suppressWarnings(
    spearman_rho(group_by(wide, region), life_satisfaction, income, weights = w))
  ru <- spearman_rho(group_by(expanded, region), life_satisfaction, income)
  expect_equal(cor_table(rw), cor_table(ru))
})

test_that("spearman_rho says whether the weights are used", {
  expect_warning(r <- spearman_rho(near_one, age, income, weights = w),
                 "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_false(any(grepl("Weighted", s, fixed = TRUE)))
  expect_true(any(grepl("w (all weights round to 1)", s, fixed = TRUE)))

  r <- suppressWarnings(spearman_rho(wide, age, income, weights = w))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_true(any(grepl("Weighted Spearman", s, fixed = TRUE)))
  expect_true(any(grepl("rounded to a whole number", s)))
})

test_that("a weights variable in the selection is correlated unrounded", {
  rw <- suppressWarnings(spearman_rho(near_one, age, w, weights = w))
  ru <- spearman_rho(near_one, age, w)
  expect_equal(rw$correlations$rho, ru$correlations$rho)
})

# ---- kendall_tau -------------------------------------------------------------

test_that("kendall_tau equals tau-b, z and p of replicated cases", {
  for (use in c("pairwise", "listwise")) {
    for (alt in c("two.sided", "less")) {
      rw <- suppressWarnings(kendall_tau(
        wide, life_satisfaction, income, trust_media, weights = w,
        use = use, alternative = alt))
      ru <- kendall_tau(expanded, life_satisfaction, income, trust_media,
                        use = use, alternative = alt)
      expect_equal(cor_table(rw), cor_table(ru))
      expect_equal(rw$matrices[[1]]$n_obs, ru$matrices[[1]]$n_obs)
    }
  }
  # against stats::cor.test() as an independent implementation
  ref <- suppressWarnings(stats::cor.test(
    expanded$life_satisfaction, expanded$trust_media, method = "kendall",
    exact = FALSE))
  r <- suppressWarnings(
    kendall_tau(wide, life_satisfaction, trust_media, weights = w))$correlations
  expect_equal(c(r$tau, r$z_score, r$p_value),
               unname(c(ref$estimate, ref$statistic, ref$p.value)))
})

test_that("kendall_tau says whether the weights are used", {
  expect_warning(r <- kendall_tau(near_one, age, income, weights = w),
                 "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  expect_false(any(grepl("Weighted", out_of(summary(r)), fixed = TRUE)))

  r <- suppressWarnings(kendall_tau(wide, age, income, weights = w))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_true(any(grepl("Weighted Kendall", s, fixed = TRUE)))
  expect_true(any(grepl("rounded to a whole number", s)))
})

# ---- chisq_gof ---------------------------------------------------------------

test_that("chisq_gof equals the test on replicated cases", {
  rw <- suppressWarnings(chisq_gof(wide, education, gender, weights = w))
  ru <- chisq_gof(expanded, education, gender)
  expect_equal(rw$results, ru$results)
  expect_equal(rw$frequencies, ru$frequencies)

  rw <- suppressWarnings(chisq_gof(wide, interview_mode, weights = w,
                                   expected = c(5, 3, 2)))
  ru <- chisq_gof(expanded, interview_mode, expected = c(5, 3, 2))
  expect_equal(rw$results, ru$results)

  rw <- suppressWarnings(chisq_gof(group_by(wide, region), education, weights = w))
  ru <- chisq_gof(group_by(expanded, region), education)
  expect_equal(rw$results, ru$results)
})

test_that("chisq_gof and binomial_test count the same cases", {
  g <- suppressWarnings(chisq_gof(wide, gender, weights = w))
  b <- suppressWarnings(binomial_test(wide, gender, weights = w))
  expect_equal(g$results$n, b$results$n_total)
  expect_setequal(g$frequencies$observed, c(b$results$n1, b$results$n2))
})

test_that("chisq_gof says whether the weights are used", {
  expect_warning(r <- chisq_gof(near_one, gender, weights = w), "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_false(any(grepl("Weighted", s, fixed = TRUE)))
  expect_true(any(grepl("w (all weights round to 1)", s, fixed = TRUE)))

  r <- suppressWarnings(chisq_gof(wide, gender, weights = w))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  expect_true(any(grepl("rounded to a whole number", out_of(summary(r)))))
})

# ---- mann_whitney ------------------------------------------------------------

# Every field of two results, including the statistics per group
expect_same_result <- function(weighted, unweighted) {
  expect_equal(as.data.frame(weighted), as.data.frame(unweighted))
  expect_equal(weighted$results, unweighted$results)
}

# The output of a rank test names the state of the weights
expect_weights_stated <- function(fun) {
  expect_warning(r <- fun(near_one), "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_false(any(grepl("Weighted", s, fixed = TRUE)))
  expect_true(any(grepl("w (all weights round to 1)", s, fixed = TRUE)))
  r <- suppressWarnings(fun(wide))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_true(any(grepl("^Weighted", s)))
  expect_true(any(grepl("rounded to a whole number", s)))
  ones <- mutate(survey_data, w = 1)
  expect_no_warning(fun(ones))
}

test_that("mann_whitney equals the test on replicated cases", {
  for (alt in c("two.sided", "less", "greater")) {
    for (mu in c(0, 0.5)) {
      expect_same_result(
        suppressWarnings(mann_whitney(wide, age, life_satisfaction, group = gender,
                                      weights = w, alternative = alt, mu = mu)),
        mann_whitney(expanded, age, life_satisfaction, group = gender,
                     alternative = alt, mu = mu))
    }
  }
  expect_same_result(
    suppressWarnings(mann_whitney(group_by(wide, region), income, group = gender,
                                  weights = w)),
    mann_whitney(group_by(expanded, region), income, group = gender))
  # against stats::wilcox.test() as an independent implementation
  ref <- stats::wilcox.test(life_satisfaction ~ gender, data = expanded,
                            exact = FALSE, correct = FALSE)
  r <- suppressWarnings(
    mann_whitney(wide, life_satisfaction, group = gender, weights = w))$results
  n <- table(expanded$gender[!is.na(expanded$life_satisfaction)])
  expect_equal(r$U, min(ref$statistic, prod(n) - ref$statistic))
  expect_equal(r$p_value, ref$p.value)
})

test_that("mann_whitney says whether the weights are used", {
  expect_weights_stated(function(d) mann_whitney(d, age, group = gender, weights = w))
})

# ---- kruskal_wallis, dunn_test -----------------------------------------------

test_that("kruskal_wallis equals the test on replicated cases", {
  expect_same_result(
    suppressWarnings(kruskal_wallis(wide, life_satisfaction, income,
                                    group = education, weights = w)),
    kruskal_wallis(expanded, life_satisfaction, income, group = education))
  expect_same_result(
    suppressWarnings(kruskal_wallis(group_by(wide, region), trust_media,
                                    group = employment, weights = w)),
    kruskal_wallis(group_by(expanded, region), trust_media, group = employment))
  ref <- stats::kruskal.test(life_satisfaction ~ education, data = expanded)
  r <- suppressWarnings(kruskal_wallis(wide, life_satisfaction, group = education,
                                       weights = w))$results
  expect_equal(c(r$H, r$p_value), c(unname(ref$statistic), ref$p.value))
})

test_that("a group whose weights all round to 0 is no group", {
  d <- mutate(survey_data, w = ifelse(education == "University", 0.2, 2))
  r <- suppressWarnings(kruskal_wallis(d, age, group = education, weights = w))
  expect_equal(r$results$df, 2)
  expect_false(any(grepl("University", out_of(summary(r)))))
  expect_equal(nrow(dunn_test(r)$comparisons), 3)
})

test_that("dunn_test equals the comparisons of replicated cases", {
  # heavily tied data: the weighted variance once omitted the tie correction
  for (adj in c("bonferroni", "holm")) {
    dw <- dunn_test(suppressWarnings(kruskal_wallis(
      wide, life_satisfaction, age, group = education, weights = w)), p_adjust = adj)
    du <- dunn_test(kruskal_wallis(expanded, life_satisfaction, age,
                                   group = education), p_adjust = adj)
    expect_equal(dw$comparisons, du$comparisons)
  }
  dw <- dunn_test(suppressWarnings(kruskal_wallis(
    group_by(wide, region), life_satisfaction, group = education, weights = w)))
  du <- dunn_test(kruskal_wallis(group_by(expanded, region), life_satisfaction,
                                 group = education))
  expect_equal(dw$comparisons, du$comparisons)
})

test_that("kruskal_wallis and dunn_test say whether the weights are used", {
  kw <- function(d) kruskal_wallis(d, age, group = education, weights = w)
  expect_weights_stated(kw)
  expect_weights_stated(function(d) dunn_test(kw(d)))
})

# ---- wilcoxon_test -----------------------------------------------------------

test_that("wilcoxon_test equals the test on replicated cases", {
  expect_same_result(
    suppressWarnings(wilcoxon_test(wide, trust_government, trust_media, weights = w)),
    wilcoxon_test(expanded, trust_government, trust_media))
  expect_same_result(
    suppressWarnings(wilcoxon_test(group_by(wide, region), trust_media,
                                   trust_science, weights = w)),
    wilcoxon_test(group_by(expanded, region), trust_media, trust_science))
  # SPSS ranks the nonzero differences only. Drop the zeros here:
  # wilcox.test() does so itself up to R 4.6 and ranks them from R 4.7 on
  d <- expanded$trust_media - expanded$trust_government
  ref <- stats::wilcox.test(d[!is.na(d) & d != 0], exact = FALSE, correct = FALSE)
  r <- suppressWarnings(
    wilcoxon_test(wide, trust_government, trust_media, weights = w))$results
  expect_equal(c(r$V, r$p_value), c(unname(ref$statistic), ref$p.value))
  # all pairs tied
  expect_same_result(
    suppressWarnings(wilcoxon_test(mutate(wide, same = age), age, same, weights = w)),
    wilcoxon_test(mutate(expanded, same = age), age, same))
})

test_that("wilcoxon_test says whether the weights are used", {
  expect_weights_stated(function(d) {
    wilcoxon_test(d, trust_government, trust_media, weights = w)
  })
})

test_that("the footnotes of the wilcoxon_test rank table have their marks", {
  s <- out_of(summary(wilcoxon_test(survey_data, trust_government, trust_media)))
  for (mark in c("Negative Ranks (a)", "Positive Ranks (b)", "Ties (c)",
                 "(a) trust_media < trust_government")) {
    expect_true(any(grepl(mark, s, fixed = TRUE)), label = mark)
  }
})

# ---- friedman_test, pairwise_wilcoxon ----------------------------------------

test_that("friedman_test equals the test on replicated cases", {
  expect_same_result(
    suppressWarnings(friedman_test(wide, trust_government, trust_media,
                                   trust_science, weights = w)),
    friedman_test(expanded, trust_government, trust_media, trust_science))
  expect_same_result(
    suppressWarnings(friedman_test(group_by(wide, region), trust_government,
                                   trust_media, trust_science, weights = w)),
    friedman_test(group_by(expanded, region), trust_government, trust_media,
                  trust_science))
  ref <- stats::friedman.test(as.matrix(stats::na.omit(
    expanded[c("trust_government", "trust_media", "trust_science")])))
  r <- suppressWarnings(friedman_test(wide, trust_government, trust_media,
                                      trust_science, weights = w))$results
  expect_equal(c(r$chi_squared, r$p_value), c(unname(ref$statistic), ref$p.value))
})

test_that("pairwise_wilcoxon equals the comparisons of replicated cases", {
  pw <- pairwise_wilcoxon(suppressWarnings(friedman_test(
    wide, trust_government, trust_media, trust_science, weights = w)))
  pu <- pairwise_wilcoxon(friedman_test(expanded, trust_government, trust_media,
                                        trust_science))
  expect_equal(pw$comparisons, pu$comparisons)
  pw <- pairwise_wilcoxon(suppressWarnings(friedman_test(
    group_by(wide, region), trust_government, trust_media, trust_science,
    weights = w)))
  pu <- pairwise_wilcoxon(friedman_test(
    group_by(expanded, region), trust_government, trust_media, trust_science))
  expect_equal(pw$comparisons, pu$comparisons)
})

test_that("friedman_test and pairwise_wilcoxon say whether the weights are used", {
  fr <- function(d) {
    friedman_test(d, trust_government, trust_media, trust_science, weights = w)
  }
  expect_weights_stated(fr)
  expect_weights_stated(function(d) pairwise_wilcoxon(fr(d)))
})

# ---- layout ------------------------------------------------------------------

test_that("the summaries name the variables and have no double blank lines", {
  grouped <- group_by(wide, region)
  results <- suppressWarnings(list(
    binomial_test(wide, gender, region),
    binomial_test(grouped, gender, weights = w),
    chisq_gof(wide, gender, education),
    chisq_gof(grouped, gender, education, weights = w),
    pearson_cor(wide, age, income), pearson_cor(grouped, age, income, trust_media),
    spearman_rho(wide, age, income, weights = w),
    spearman_rho(grouped, age, income, trust_media),
    kendall_tau(wide, age, income), kendall_tau(grouped, age, income, weights = w),
    mann_whitney(wide, age, income, group = gender),
    mann_whitney(grouped, age, group = gender, weights = w),
    kruskal_wallis(wide, age, income, group = education),
    kruskal_wallis(grouped, age, group = education, weights = w),
    dunn_test(kruskal_wallis(wide, age, income, group = employment)),
    dunn_test(kruskal_wallis(grouped, age, group = employment, weights = w)),
    wilcoxon_test(wide, trust_media, trust_science),
    wilcoxon_test(grouped, trust_media, trust_science, weights = w),
    friedman_test(wide, trust_government, trust_media, trust_science),
    friedman_test(grouped, trust_government, trust_media, trust_science,
                  weights = w),
    cramers_v(wide, gender, region),
    goodman_gamma(grouped, education, life_satisfaction, weights = w)
  ))
  for (r in results) {
    for (o in list(out_of(r), out_of(summary(r)))) {
      blank <- !nzchar(trimws(o))
      expect_false(any(blank[-1] & blank[-length(blank)]), label = class(r))
      expect_lte(max(nchar(o)), 80)
    }
  }
  for (r in results[5:10]) {
    expect_true(any(grepl("- Variables: age, income", out_of(summary(r)),
                          fixed = TRUE)), label = class(r))
  }
})

# ---- mcnemar_test -------------------------------------------------------------

test_that("mcnemar_test equals the test on replicated cases", {
  hi <- function(d) mutate(d, gov = as.integer(trust_government >= 4),
                           media = as.integer(trust_media >= 4))
  rw <- suppressWarnings(mcnemar_test(hi(wide), gov, media, weights = w))
  ru <- mcnemar_test(hi(expanded), gov, media)
  expect_equal(rw$results, ru$results)
  expect_equal(unclass(rw$table), unclass(ru$table), ignore_attr = TRUE)
  rw <- suppressWarnings(mcnemar_test(group_by(hi(wide), region), gov, media,
                                      weights = w))
  ru <- mcnemar_test(group_by(hi(expanded), region), gov, media)
  expect_equal(rw$results, ru$results)
})

test_that("mcnemar_test says whether the weights are used", {
  hi <- function(d) mutate(d, gov = as.integer(trust_government >= 4),
                           media = as.integer(trust_media >= 4))
  expect_warning(r <- mcnemar_test(hi(near_one), gov, media, weights = w),
                 "no effect")
  expect_true(any(grepl(no_effect_tag, out_of(r), fixed = TRUE)))
  s <- out_of(summary(r))
  expect_false(any(grepl("Weighted", s, fixed = TRUE)))
  expect_true(any(grepl("w (all weights round to 1)", s, fixed = TRUE)))
  r <- suppressWarnings(mcnemar_test(hi(wide), gov, media, weights = w))
  expect_true(any(grepl("[Weighted]", out_of(r), fixed = TRUE)))
  expect_true(any(grepl("rounded to a whole number", out_of(summary(r)))))
})
