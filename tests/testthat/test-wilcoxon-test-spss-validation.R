# =============================================================================
# wilcoxon_test — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::wilcoxon_test() against SPSS Statistics 32 NPAR /WILCOXON.
# Reference output: tests/spss_reference/outputs/wilcoxon_test_output.txt
#   Part A (survey_data):            Tests 1a-1c, 3a-3b (unweighted)
#                                    Tests 2a-2b, 4a-4b (weighted)
#   Part B (longitudinal_data_wide): Tests 5a-5c (unweighted, asserted)
# Every asserted section also checks the "Based on ... ranks" footnote
# against z_based_on.
#
# Charter reference: .claude/VALIDATION_CHARTER.md
#
# WEIGHT BY: NPAR TESTS replicates each case as many times as its rounded
# weight indicates (IBM SPSS Statistics Algorithms). Weights other than 1
# are covered by tests/testthat/test-rounded-case-weights.R (replicated
# cases).
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# =============================================================================
# SPSS REFERENCE VALUES
# =============================================================================

spss_values <- list(

  # ---- Test 1a: trust_government WITH trust_media ----------------------
  # SPSS computes diff = trust_media - trust_government
  test_1a_gov_media = list(
    n_neg = 955L, mean_rank_neg = 887.53, sum_rank_neg = 847592.50,  # wilcoxon_test_output.txt:6
    n_pos = 770L, mean_rank_pos = 832.57, sum_rank_pos = 641082.50,  # wilcoxon_test_output.txt:7
    n_ties = 502L,                                                    # wilcoxon_test_output.txt:8
    n_total = 2227L,                                                  # wilcoxon_test_output.txt:9
    z = -5.097,                                                       # wilcoxon_test_output.txt:17
    p = "<.001",                                                      # wilcoxon_test_output.txt:18
    based_on = "positive ranks"                                       # wilcoxon_test_output.txt:20
  ),

  # ---- Test 1b: trust_government WITH trust_science ---------------------
  test_1b_gov_science = list(
    n_neg = 355L,  mean_rank_neg = 671.62, sum_rank_neg = 238424.00,   # wilcoxon_test_output.txt:27
    n_pos = 1424L, mean_rank_pos = 944.44, sum_rank_pos = 1344886.00,  # wilcoxon_test_output.txt:28
    n_ties = 476L,                                                     # wilcoxon_test_output.txt:29
    n_total = 2255L,                                                   # wilcoxon_test_output.txt:30
    z = -25.945,                                                       # wilcoxon_test_output.txt:38
    p = "<.001",                                                       # wilcoxon_test_output.txt:39
    based_on = "negative ranks"                                        # wilcoxon_test_output.txt:41
  ),

  # ---- Test 1c: trust_media WITH trust_science --------------------------
  test_1c_media_science = list(
    n_neg = 322L,  mean_rank_neg = 648.09,  sum_rank_neg = 208685.50,   # wilcoxon_test_output.txt:48
    n_pos = 1558L, mean_rank_pos = 1000.93, sum_rank_pos = 1559454.50,  # wilcoxon_test_output.txt:49
    n_ties = 392L,                                                      # wilcoxon_test_output.txt:50
    n_total = 2272L,                                                    # wilcoxon_test_output.txt:51
    z = -29.091,                                                        # wilcoxon_test_output.txt:59
    p = "<.001",                                                        # wilcoxon_test_output.txt:60
    based_on = "negative ranks"                                         # wilcoxon_test_output.txt:62
  ),

  # ---- Test 3a: trust_gov WITH trust_media, grouped by region ----------
  test_3a_gov_media_grouped = list(
    East = list(
      n_neg = 191L, mean_rank_neg = 183.16, sum_rank_neg = 34983.50,    # wilcoxon_test_output.txt:111
      n_pos = 155L, mean_rank_pos = 161.60, sum_rank_pos = 25047.50,    # wilcoxon_test_output.txt:112
      n_ties = 89L,                                                     # wilcoxon_test_output.txt:113
      n_total = 435L,                                                   # wilcoxon_test_output.txt:114
      z = -2.727,                                                       # wilcoxon_test_output.txt:126
      p = 0.006,                                                        # wilcoxon_test_output.txt:127
      based_on = "positive ranks"                                       # wilcoxon_test_output.txt:131
    ),
    West = list(
      n_neg = 764L, mean_rank_neg = 705.10, sum_rank_neg = 538697.50,   # wilcoxon_test_output.txt:115
      n_pos = 615L, mean_rank_pos = 671.24, sum_rank_pos = 412812.50,   # wilcoxon_test_output.txt:116
      n_ties = 413L,                                                    # wilcoxon_test_output.txt:117
      n_total = 1792L,                                                  # wilcoxon_test_output.txt:118
      z = -4.346,                                                       # wilcoxon_test_output.txt:128
      p = "<.001",                                                      # wilcoxon_test_output.txt:129
      based_on = "positive ranks"                                       # wilcoxon_test_output.txt:131
    )
  ),

  # ---- Test 3b: trust_gov WITH trust_science, grouped by region --------
  test_3b_gov_science_grouped = list(
    East = list(
      n_neg = 64L,  mean_rank_neg = 142.14, sum_rank_neg = 9097.00,     # wilcoxon_test_output.txt:138
      n_pos = 287L, mean_rank_pos = 183.55, sum_rank_pos = 52679.00,    # wilcoxon_test_output.txt:139
      n_ties = 93L,                                                     # wilcoxon_test_output.txt:140
      n_total = 444L,                                                   # wilcoxon_test_output.txt:141
      z = -11.635,                                                      # wilcoxon_test_output.txt:153
      p = "<.001",                                                      # wilcoxon_test_output.txt:154
      based_on = "negative ranks"                                       # wilcoxon_test_output.txt:158
    ),
    West = list(
      n_neg = 291L,  mean_rank_neg = 531.02, sum_rank_neg = 154526.50,  # wilcoxon_test_output.txt:142
      n_pos = 1137L, mean_rank_pos = 761.46, sum_rank_pos = 865779.50,  # wilcoxon_test_output.txt:143
      n_ties = 383L,                                                    # wilcoxon_test_output.txt:144
      n_total = 1811L,                                                  # wilcoxon_test_output.txt:145
      z = -23.191,                                                      # wilcoxon_test_output.txt:155
      p = "<.001",                                                      # wilcoxon_test_output.txt:156
      based_on = "negative ranks"                                       # wilcoxon_test_output.txt:158
    )
  ),

  # ======================================================================
  # Part B — longitudinal_data_wide (wilcoxon_test_output.txt:214-282),
  # SPSS computes diff = score_Tj - score_Ti; no tied pairs
  # ======================================================================

  # ---- Test 5a: score_T1 WITH score_T2 ----------------------------------
  test_5a_T1_T2 = list(
    n_neg = 27, mean_rank_neg = 40.19, sum_rank_neg = 1085.00,          # wilcoxon_test_output.txt:220
    n_pos = 78, mean_rank_pos = 57.44, sum_rank_pos = 4480.00,          # wilcoxon_test_output.txt:221
    n_ties = 0,                                                         # wilcoxon_test_output.txt:222
    n_total = 105,                                                      # wilcoxon_test_output.txt:223
    z = -5.427,                                                         # wilcoxon_test_output.txt:231
    p = "<.001",                                                        # wilcoxon_test_output.txt:232
    based_on = "negative ranks"                                         # wilcoxon_test_output.txt:234
  ),

  # ---- Test 5b: score_T1 WITH score_T3 ----------------------------------
  test_5b_T1_T3 = list(
    n_neg = 21, mean_rank_neg = 30.95, sum_rank_neg = 650.00,           # wilcoxon_test_output.txt:241
    n_pos = 75, mean_rank_pos = 53.41, sum_rank_pos = 4006.00,          # wilcoxon_test_output.txt:242
    n_ties = 0,                                                         # wilcoxon_test_output.txt:243
    n_total = 96,                                                       # wilcoxon_test_output.txt:244
    z = -6.132,                                                         # wilcoxon_test_output.txt:252
    p = "<.001",                                                        # wilcoxon_test_output.txt:253
    based_on = "negative ranks"                                         # wilcoxon_test_output.txt:255
  ),

  # ---- Test 5c: score_T1 WITH score_T2, split by group ------------------
  test_5c_T1_T2_grouped = list(
    Control = list(
      n_neg = 18, mean_rank_neg = 21.94, sum_rank_neg = 395.00,         # wilcoxon_test_output.txt:262
      n_pos = 33, mean_rank_pos = 28.21, sum_rank_pos = 931.00,         # wilcoxon_test_output.txt:263
      n_ties = 0,                                                       # wilcoxon_test_output.txt:264
      n_total = 51,                                                     # wilcoxon_test_output.txt:265
      z = -2.512,                                                       # wilcoxon_test_output.txt:277
      p = 0.012,                                                        # wilcoxon_test_output.txt:278
      based_on = "negative ranks"                                       # wilcoxon_test_output.txt:282
    ),
    Treatment = list(
      n_neg = 9,  mean_rank_neg = 17.89, sum_rank_neg = 161.00,         # wilcoxon_test_output.txt:266
      n_pos = 45, mean_rank_pos = 29.42, sum_rank_pos = 1324.00,        # wilcoxon_test_output.txt:267
      n_ties = 0,                                                       # wilcoxon_test_output.txt:268
      n_total = 54,                                                     # wilcoxon_test_output.txt:269
      z = -5.007,                                                       # wilcoxon_test_output.txt:279
      p = "<.001",                                                      # wilcoxon_test_output.txt:280
      based_on = "negative ranks"                                       # wilcoxon_test_output.txt:282
    )
  )
)


# =============================================================================
# COMPARISON HELPER
# =============================================================================

#' Compare a wilcoxon_test row against SPSS reference.
#'
#' SPSS PAIRED WILCOXON computes diff = second - first; negative ranks are
#' rows where second < first. mariposa's wilcoxon_test(data, var1, var2)
#' uses the same convention (verified empirically against Test 1a).
compare_wilcoxon <- function(row, spss, scenario) {
  # Test statistics — SPSS computes Z from the smaller rank sum, so Z <= 0,
  # and names that sum in a footnote ("Based on negative ranks")
  assert_spss(as.numeric(row$Z), spss$z,
              tier = "display", precision = 3,
              label = sprintf("[%s] Z", scenario))
  expect_identical(row$z_based_on, spss$based_on,
                   label = sprintf("[%s] Z based on", scenario))
  assert_spss(as.numeric(row$p_value), spss$p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] p-value", scenario))

  # Sign counts
  assert_spss_count(as.numeric(row$n_neg), spss$n_neg,
                    label = sprintf("[%s] N negative ranks", scenario))
  assert_spss_count(as.numeric(row$n_pos), spss$n_pos,
                    label = sprintf("[%s] N positive ranks", scenario))
  assert_spss_count(as.numeric(row$n_ties), spss$n_ties,
                    label = sprintf("[%s] N ties", scenario))
  assert_spss_count(as.numeric(row$n_total), spss$n_total,
                    label = sprintf("[%s] N total", scenario))

  # Mean ranks
  assert_spss(as.numeric(row$mean_rank_neg), spss$mean_rank_neg,
              tier = "display", precision = 2,
              label = sprintf("[%s] mean rank (negative)", scenario))
  assert_spss(as.numeric(row$mean_rank_pos), spss$mean_rank_pos,
              tier = "display", precision = 2,
              label = sprintf("[%s] mean rank (positive)", scenario))

  # Sum of ranks
  assert_spss(as.numeric(row$sum_rank_neg), spss$sum_rank_neg,
              tier = "display", precision = 2,
              label = sprintf("[%s] sum of ranks (negative)", scenario))
  assert_spss(as.numeric(row$sum_rank_pos), spss$sum_rank_pos,
              tier = "display", precision = 2,
              label = sprintf("[%s] sum of ranks (positive)", scenario))
}

extract_grouped_row <- function(result, level, by = "region") {
  r <- result$results
  r <- r[r[[by]] == level, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(sprintf("expected 1 row for %s=%s", by, level), call. = FALSE)
  }
  r
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())
data(longitudinal_data_wide, envir = environment())


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: Wilcoxon trust_gov / trust_media — matches SPSS", {
  r <- survey_data |> wilcoxon_test(trust_government, trust_media)
  compare_wilcoxon(r$results, spss_values$test_1a_gov_media,
                   "1a: trust_gov / trust_media")
})

test_that("Test 1b: Wilcoxon trust_gov / trust_science — matches SPSS", {
  r <- survey_data |> wilcoxon_test(trust_government, trust_science)
  compare_wilcoxon(r$results, spss_values$test_1b_gov_science,
                   "1b: trust_gov / trust_science")
})

test_that("Test 1c: Wilcoxon trust_media / trust_science — matches SPSS", {
  r <- survey_data |> wilcoxon_test(trust_media, trust_science)
  compare_wilcoxon(r$results, spss_values$test_1c_media_science,
                   "1c: trust_media / trust_science")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: Wilcoxon trust_gov / trust_media, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    wilcoxon_test(trust_government, trust_media)
  for (rg in c("East", "West")) {
    row <- extract_grouped_row(r, rg)
    compare_wilcoxon(row, spss_values$test_3a_gov_media_grouped[[rg]],
                     sprintf("3a: trust_gov / trust_media [%s]", rg))
  }
})

test_that("Test 3b: Wilcoxon trust_gov / trust_science, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    wilcoxon_test(trust_government, trust_science)
  for (rg in c("East", "West")) {
    row <- extract_grouped_row(r, rg)
    compare_wilcoxon(row, spss_values$test_3b_gov_science_grouped[[rg]],
                     sprintf("3b: trust_gov / trust_science [%s]", rg))
  }
})


# =============================================================================
# PART B — longitudinal_data_wide (unweighted; ungrouped + split by group)
# =============================================================================

test_that("Test 5a: Wilcoxon score_T1 / score_T2 — matches SPSS", {
  r <- longitudinal_data_wide |> wilcoxon_test(score_T1, score_T2)
  compare_wilcoxon(r$results, spss_values$test_5a_T1_T2,
                   "5a: score_T1 / score_T2")
})

test_that("Test 5b: Wilcoxon score_T1 / score_T3 — matches SPSS", {
  r <- longitudinal_data_wide |> wilcoxon_test(score_T1, score_T3)
  compare_wilcoxon(r$results, spss_values$test_5b_T1_T3,
                   "5b: score_T1 / score_T3")
})

test_that("Test 5c: Wilcoxon score_T1 / score_T2, grouped by group — matches SPSS", {
  r <- longitudinal_data_wide |>
    group_by(group) |>
    wilcoxon_test(score_T1, score_T2)
  for (g in c("Control", "Treatment")) {
    row <- extract_grouped_row(r, g, by = "group")
    compare_wilcoxon(row, spss_values$test_5c_T1_T2_grouped[[g]],
                     sprintf("5c: score_T1 / score_T2 [%s]", g))
  }
})


# =============================================================================
# SCENARIOS 2 AND 4 — WEIGHTED (WEIGHT BY sampling_weight)
# =============================================================================
# SPSS rounds each case weight; sampling_weight (0.70-1.40) always rounds to
# 1, so the weighted tables 2a-2b and 4a-4b (wilcoxon_test_output.txt:64-104,
# 160-212) repeat 1a-1b and 3a-3b value by value.

weighted_wx <- function(data, ...) {
  expect_warning(r <- wilcoxon_test(data, ..., weights = sampling_weight),
                 "no effect")
  r
}

test_that("Tests 2a-2b: weighted Wilcoxon — matches SPSS", {
  r <- weighted_wx(survey_data, trust_government, trust_media)
  compare_wilcoxon(r$results, spss_values$test_1a_gov_media,
                   "2a: weighted trust_gov / trust_media")
  r <- weighted_wx(survey_data, trust_government, trust_science)
  compare_wilcoxon(r$results, spss_values$test_1b_gov_science,
                   "2b: weighted trust_gov / trust_science")
})

test_that("Tests 4a-4b: weighted Wilcoxon, grouped by region — matches SPSS", {
  d <- group_by(survey_data, region)
  a <- weighted_wx(d, trust_government, trust_media)
  b <- weighted_wx(d, trust_government, trust_science)
  for (rg in c("East", "West")) {
    compare_wilcoxon(extract_grouped_row(a, rg),
                     spss_values$test_3a_gov_media_grouped[[rg]],
                     sprintf("4a: weighted trust_gov / trust_media [%s]", rg))
    compare_wilcoxon(extract_grouped_row(b, rg),
                     spss_values$test_3b_gov_science_grouped[[rg]],
                     sprintf("4b: weighted trust_gov / trust_science [%s]", rg))
  }
})


# =============================================================================
# EDGE CASES
# =============================================================================

test_that("Edge case: missing values reduce n_total exactly by NA count", {
  d <- survey_data
  na_idx <- which(!is.na(d$trust_government) & !is.na(d$trust_media))[1:10]
  d$trust_government[na_idx] <- NA
  base <- wilcoxon_test(survey_data, trust_government, trust_media)
  red  <- wilcoxon_test(d,           trust_government, trust_media)
  assert_spss_count(red$results$n_total, base$results$n_total - 10L,
                    label = "missing-value edge case")
})


# =============================================================================
# Exact significance — SPSS 32 NPAR TESTS /WILCOXON /METHOD=EXACT
# =============================================================================
# Reference: audit_checks_output.txt X9 (a with b, 6 pairs, all b > a).
# Every value of the Ranks and Test Statistics tables is asserted.
# =============================================================================

test_that("X9: exact Wilcoxon significance matches SPSS 32", {
  d <- data.frame(a = 1:6, b = c(2, 4, 6, 8, 10, 13))
  r <- wilcoxon_test(d, a, b, exact = TRUE)$results
  # audit_checks_output.txt:552-555
  assert_spss_count(r$n_neg, 0, label = "X9 negative ranks N")
  assert_spss(r$mean_rank_neg, 0, tier = "display", precision = 2,
              label = "X9 negative ranks mean")
  assert_spss(r$sum_rank_neg, 0, tier = "display", precision = 2,
              label = "X9 negative ranks sum")
  assert_spss_count(r$n_pos, 6, label = "X9 positive ranks N")
  assert_spss(r$mean_rank_pos, 3.50, tier = "display", precision = 2,
              label = "X9 positive ranks mean")
  assert_spss(r$sum_rank_pos, 21.00, tier = "display", precision = 2,
              label = "X9 positive ranks sum")
  assert_spss_count(r$n_ties, 0, label = "X9 ties")
  assert_spss_count(r$n_total, 6, label = "X9 total")
  # audit_checks_output.txt:563-567
  assert_spss(r$Z, -2.201, tier = "display", precision = 3, label = "X9 Z")
  expect_equal(r$z_based_on, "negative ranks")
  assert_spss(r$p_value, 0.028, tier = "display", precision = 3,
              what = "p_value", label = "X9 asymptotic p")
  assert_spss(r$p_exact_2sided, 0.031, tier = "display", precision = 3,
              what = "p_value", label = "X9 Exact Sig. (2-tailed)")
  assert_spss(r$p_exact_1sided, 0.016, tier = "display", precision = 3,
              what = "p_value", label = "X9 Exact Sig. (1-tailed)")
  assert_spss(r$p_point, 0.016, tier = "display", precision = 3,
              what = "p_value", label = "X9 Point Probability")
})

test_that("exact = TRUE with tied differences equals a full sign enumeration", {
  d <- data.frame(a = c(1, 2, 3, 4, 5, 6, 7, 8, 9),
                  b = c(2, 4, 3, 6, 4, 8, 8, 11, 12))
  r <- wilcoxon_test(d, a, b, exact = TRUE)$results
  dd <- d$b - d$a
  dd <- dd[dd != 0]
  rk <- rank(abs(dd))
  signs <- as.matrix(expand.grid(rep(list(c(0, 1)), length(dd))))
  tplus <- as.vector(signs %*% rk)
  obs <- sum(rk[dd > 0])
  e <- sum(rk) / 2
  tol <- 1e-9
  expect_equal(r$p_exact_2sided, mean(abs(tplus - e) >= abs(obs - e) - tol),
               tolerance = 1e-12)
  expect_equal(r$p_exact_1sided,
               if (obs > e) mean(tplus >= obs - tol) else mean(tplus <= obs + tol),
               tolerance = 1e-12)
  expect_equal(r$p_point, mean(abs(tplus - obs) < tol), tolerance = 1e-12)
  out <- capture.output(print(summary(wilcoxon_test(d, a, b, exact = TRUE))))
  expect_true(any(grepl("Point Probability", out)))
})

test_that("exact = TRUE with case weights equals the replicated cases", {
  d <- data.frame(a = c(1, 2, 3, 4, 5), b = c(3, 1, 5, 4, 9), w = c(2, 1, 3, 1, 2))
  rw <- wilcoxon_test(d, a, b, weights = w, exact = TRUE)$results
  ru <- wilcoxon_test(d[rep(1:5, d$w), ], a, b, exact = TRUE)$results
  for (cl in c("p_exact_2sided", "p_exact_1sided", "p_point")) {
    expect_equal(rw[[cl]], ru[[cl]], tolerance = 1e-12)
  }
})


# =============================================================================
# SPSS 32 S3c: NPAR TESTS /WILCOXON under WEIGHT BY w_wide
# =============================================================================
# weights_parity_output.txt:653-666, each case weight rounded (NPAR TESTS).
test_that("SPSS 32 S3c: weighted Wilcoxon signed-rank (rounded case weights)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  res <- suppressWarnings(wilcoxon_test(d, trust_government, trust_media,
                                        weights = w_wide))$results
  ref <- c(n_neg = "1618", mean_rank_neg = "1512.12", sum_rank_neg = "2446610.00",  # :653
           n_pos = "1297", mean_rank_pos = "1390.49", sum_rank_pos = "1803460.00",  # :654
           n_ties = "860",                                                          # :655
           n_total = "3775",                                                        # :656
           Z = "-7.232")                                                            # :665
  for (k in names(ref)) assert_spss_printed(res[[k]], ref[[k]], paste("S3c", k))
  assert_spss_printed(res$p_value, ".000", "S3c Asymp. Sig.", what = "p_value")  # :666
  expect_identical(res$z_based_on, "positive ranks")                           # :668
})
