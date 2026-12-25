# =============================================================================
# mann_whitney — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::mann_whitney() against SPSS Statistics 32 NPAR TESTS /M-W.
# Reference syntax:  tests/spss_reference/syntax/mann_whitney_test.sps (if any)
# Reference output:  tests/spss_reference/outputs/mann_whitney_output.txt
#
# Charter reference: .claude/VALIDATION_CHARTER.md
#
# Validated scenarios:
#   Scenario 1 — Unweighted / Ungrouped         (Tests 1a-c)
#   Scenario 2 — Weighted / Ungrouped           (Tests 2a-c)
#   Scenario 3 — Unweighted / Grouped by region (Tests 3a-c, East/West)
#   Scenario 4 — Weighted / Grouped by region   (Tests 4a-c, East/West)
#
# WEIGHT BY: NPAR TESTS replicates each case as many times as its rounded
# weight indicates (IBM SPSS Statistics Algorithms). Weights other than 1
# are covered by tests/testthat/test-rounded-case-weights.R (replicated
# cases).
#
# Tier assignments for SPSS-validated scenarios:
#   N           — Spec (count)
#   Mean Rank   — Display(2)  (SPSS prints 2 dp: 1196.71, 1223.91, etc.)
#   Sum of Ranks (W) — Display(2) for life_sat (printed .00), Display(2)
#                      for income/age (also .00)
#   Mann-Whitney U   — Display(3) (printed as XXX.000)
#   Z           — Display(3)
#   p-value     — Display(3), boundary-rounding guard via what = "p_value"
#   Order       — exact: Ranks table rows (Male, Female), splits (East, West)
#
# Phase 1 source audit (R/mann_whitney.R):
#   Grep for round(sum(w)): no matches. The function uses sum(w) unrounded
#   throughout its weighted path. Not a candidate for the propagated bug
#   pattern found in t_test/oneway_anova/levene_test.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# =============================================================================
# SPSS REFERENCE VALUES (SPSS-validated scenarios only)
# =============================================================================

spss_values <- list(

  # ---- Scenario 1: Unweighted / Ungrouped --------------------------------
  test_1a_life_by_gender = list(
    male   = list(n = 1149, rank_mean = 1196.71, rank_sum = 1375022.00),   # mann_whitney_output.txt:6
    female = list(n = 1272, rank_mean = 1223.91, rank_sum = 1556809.00),   # mann_whitney_output.txt:7
    u = 714347.000,    # mann_whitney_output.txt:13
    w = 1375022.000,   # mann_whitney_output.txt:14
    z = -0.989,        # mann_whitney_output.txt:15
    p = 0.323          # mann_whitney_output.txt:16
  ),

  test_1b_income_by_gender = list(
    male   = list(n = 1046, rank_mean = 1103.31, rank_sum = 1154058.00),   # mann_whitney_output.txt:24
    female = list(n = 1140, rank_mean = 1084.50, rank_sum = 1236333.00),   # mann_whitney_output.txt:25
    u = 585963.000,    # mann_whitney_output.txt:31
    w = 1236333.000,   # mann_whitney_output.txt:32
    z = -0.696,        # mann_whitney_output.txt:33
    p = 0.486          # mann_whitney_output.txt:34
  ),

  test_1c_age_by_gender = list(
    male   = list(n = 1194, rank_mean = 1248.03, rank_sum = 1490147.00),   # mann_whitney_output.txt:42
    female = list(n = 1306, rank_mean = 1252.76, rank_sum = 1636103.00),   # mann_whitney_output.txt:43
    u = 776732.000,    # mann_whitney_output.txt:49
    w = 1490147.000,   # mann_whitney_output.txt:50
    z = -0.164,        # mann_whitney_output.txt:51
    p = 0.870          # mann_whitney_output.txt:52
  ),

  # ---- Scenario 3: Unweighted / Grouped by region ------------------------
  test_3a_life_by_gender_grouped = list(
    East = list(
      male   = list(n = 228, rank_mean = 237.05, rank_sum = 54046.50),    # mann_whitney_output.txt:114
      female = list(n = 237, rank_mean = 229.11, rank_sum = 54298.50),    # mann_whitney_output.txt:115
      u = 26095.500,    # mann_whitney_output.txt:124
      w = 54298.500,    # mann_whitney_output.txt:125
      z = -0.658,       # mann_whitney_output.txt:126
      p = 0.510         # mann_whitney_output.txt:127
    ),
    West = list(
      male   = list(n = 921,  rank_mean = 959.57, rank_sum = 883762.00),   # mann_whitney_output.txt:117
      female = list(n = 1035, rank_mean = 995.35, rank_sum = 1030184.00),  # mann_whitney_output.txt:118
      u = 459181.000,   # mann_whitney_output.txt:128
      w = 883762.000,   # mann_whitney_output.txt:129
      z = -1.447,       # mann_whitney_output.txt:130
      p = 0.148         # mann_whitney_output.txt:131
    )
  ),

  test_3b_income_by_gender_grouped = list(
    East = list(
      male   = list(n = 207, rank_mean = 223.46, rank_sum = 46255.50),    # mann_whitney_output.txt:139
      female = list(n = 222, rank_mean = 207.11, rank_sum = 45979.50),    # mann_whitney_output.txt:140
      u = 21226.500,    # mann_whitney_output.txt:149
      w = 45979.500,    # mann_whitney_output.txt:150
      z = -1.365,       # mann_whitney_output.txt:151
      p = 0.172         # mann_whitney_output.txt:152
    ),
    West = list(
      male   = list(n = 839, rank_mean = 880.58, rank_sum = 738810.00),   # mann_whitney_output.txt:142
      female = list(n = 918, rank_mean = 877.55, rank_sum = 805593.00),   # mann_whitney_output.txt:143
      u = 383772.000,   # mann_whitney_output.txt:153
      w = 805593.000,   # mann_whitney_output.txt:154
      z = -0.125,       # mann_whitney_output.txt:155
      p = 0.900         # mann_whitney_output.txt:156
    )
  ),

  test_3c_age_by_gender_grouped = list(
    East = list(
      male   = list(n = 238, rank_mean = 237.11, rank_sum = 56433.00),    # mann_whitney_output.txt:164
      female = list(n = 247, rank_mean = 248.67, rank_sum = 61422.00),    # mann_whitney_output.txt:165
      u = 27992.000,    # mann_whitney_output.txt:174
      w = 56433.000,    # mann_whitney_output.txt:175
      z = -0.908,       # mann_whitney_output.txt:176
      p = 0.364         # mann_whitney_output.txt:177
    ),
    West = list(
      male   = list(n = 956,  rank_mean = 1011.36, rank_sum = 966859.00),  # mann_whitney_output.txt:167
      female = list(n = 1059, rank_mean = 1004.97, rank_sum = 1064261.00), # mann_whitney_output.txt:168
      u = 502991.000,   # mann_whitney_output.txt:178
      w = 1064261.000,  # mann_whitney_output.txt:179
      z = -0.246,       # mann_whitney_output.txt:180
      p = 0.805         # mann_whitney_output.txt:181
    )
  )
)

# Row order of every SPSS Ranks table: the grouping codes ascending, Male
# before Female (mann_whitney_output.txt:6-7, 24-25, 42-43, 114-118,
# 139-143, 164-168); split files East before West (114, 117; 139, 142; 164,
# 167). mariposa's group_stats (group1, group2) and grouped result rows
# must follow the same order, since print()/summary() list them that way.
spss_group_order <- c("Male", "Female")
spss_split_order <- c("East", "West")


# =============================================================================
# COMPARISON HELPER
# =============================================================================

#' Compare a Mann-Whitney result row against SPSS reference.
#'
#' SPSS reports the U/W/Z/p test statistics and per-group N + Mean Rank + Sum
#' of Ranks. mariposa stores these in result$results (row per variable) plus
#' result$results$group_stats[[i]] (with group1/group2 sublists).
#'
#' SPSS reports the SMALLER U as "Mann-Whitney U" and the rank-sum of the
#' group with smaller U as "Wilcoxon W". mariposa does the same (see
#' R/mann_whitney.R:239,242).
compare_mann_whitney <- function(row, gs, spss, scenario) {

  # ---- Test statistics ----
  assert_spss(as.numeric(row$U), spss$u,
              tier = "display", precision = 3,
              label = sprintf("[%s] Mann-Whitney U", scenario))
  assert_spss(as.numeric(row$W), spss$w,
              tier = "display", precision = 3,
              label = sprintf("[%s] Wilcoxon W (smaller-U group)", scenario))
  assert_spss(as.numeric(row$Z), spss$z,
              tier = "display", precision = 3,
              label = sprintf("[%s] Z", scenario))
  assert_spss(as.numeric(row$p_value), spss$p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] p-value (two-sided)", scenario))

  # ---- Per-group descriptives ----
  g1 <- gs$group1
  g2 <- gs$group2

  # Ranks table row order as SPSS prints it (Male, then Female)
  expect_identical(c(g1$name, g2$name), spss_group_order,
                   label = sprintf("[%s] Ranks table group order", scenario))

  # Map by name to the SPSS reference (Male/Female)
  spss_by_name <- list(Male = spss$male, Female = spss$female)
  for (name in names(spss_by_name)) {
    expected <- spss_by_name[[name]]
    actual <- if (identical(g1$name, name)) g1 else g2
    assert_spss_count(actual$n, expected$n,
                      label = sprintf("[%s | %s] N", scenario, name))
    assert_spss(actual$rank_mean, expected$rank_mean,
                tier = "display", precision = 2,
                label = sprintf("[%s | %s] Mean Rank", scenario, name))
    # Reconstruct rank_sum = rank_mean * n for cross-check vs SPSS
    actual_rank_sum <- actual$rank_mean * actual$n
    assert_spss(actual_rank_sum, expected$rank_sum,
                tier = "display", precision = 2,
                label = sprintf("[%s | %s] Sum of Ranks", scenario, name))
  }
}

#' Pull result row + group_stats for one variable (ungrouped)
extract_single <- function(result, var_name = NULL) {
  r <- result$results
  if (!is.null(var_name)) {
    r <- r[r$Variable == var_name, , drop = FALSE]
  }
  list(row = r, gs = r$group_stats[[1]])
}

#' Pull row + group_stats for one (region, variable) cell of a grouped result
extract_grouped_cell <- function(result, region, var_name = NULL) {
  r <- result$results
  sel <- r$region == region
  if (!is.null(var_name)) sel <- sel & r$Variable == var_name
  r <- r[sel, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(sprintf("expected 1 row for region=%s, got %d", region, nrow(r)),
         call. = FALSE)
  }
  list(row = r, gs = r$group_stats[[1]])
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: Mann-Whitney life_satisfaction by gender — matches SPSS", {
  r <- survey_data |> mann_whitney(life_satisfaction, group = gender)
  s <- extract_single(r)
  compare_mann_whitney(s$row, s$gs, spss_values$test_1a_life_by_gender,
                       "1a: life_sat by gender")
})

test_that("Test 1b: Mann-Whitney income by gender — matches SPSS", {
  r <- survey_data |> mann_whitney(income, group = gender)
  s <- extract_single(r)
  compare_mann_whitney(s$row, s$gs, spss_values$test_1b_income_by_gender,
                       "1b: income by gender")
})

test_that("Test 1c: Mann-Whitney age by gender — matches SPSS", {
  r <- survey_data |> mann_whitney(age, group = gender)
  s <- extract_single(r)
  compare_mann_whitney(s$row, s$gs, spss_values$test_1c_age_by_gender,
                       "1c: age by gender")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: Mann-Whitney life_satisfaction by gender, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    mann_whitney(life_satisfaction, group = gender)
  expect_identical(as.character(r$results$region), spss_split_order,
                   label = "split-file order (East, West)")
  for (rg in spss_split_order) {
    cell <- extract_grouped_cell(r, rg)
    compare_mann_whitney(cell$row, cell$gs,
                         spss_values$test_3a_life_by_gender_grouped[[rg]],
                         sprintf("3a: life_sat by gender [%s]", rg))
  }
})

test_that("Test 3b: Mann-Whitney income by gender, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    mann_whitney(income, group = gender)
  expect_identical(as.character(r$results$region), spss_split_order,
                   label = "split-file order (East, West)")
  for (rg in spss_split_order) {
    cell <- extract_grouped_cell(r, rg)
    compare_mann_whitney(cell$row, cell$gs,
                         spss_values$test_3b_income_by_gender_grouped[[rg]],
                         sprintf("3b: income by gender [%s]", rg))
  }
})

test_that("Test 3c: Mann-Whitney age by gender, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    mann_whitney(age, group = gender)
  expect_identical(as.character(r$results$region), spss_split_order,
                   label = "split-file order (East, West)")
  for (rg in spss_split_order) {
    cell <- extract_grouped_cell(r, rg)
    compare_mann_whitney(cell$row, cell$gs,
                         spss_values$test_3c_age_by_gender_grouped[[rg]],
                         sprintf("3c: age by gender [%s]", rg))
  }
})


# =============================================================================
# SCENARIOS 2 AND 4 — WEIGHTED (WEIGHT BY sampling_weight)
# =============================================================================
# SPSS rounds each case weight; sampling_weight (0.70-1.40) always rounds to
# 1, so the weighted tables 2a-2c and 4a-4c (mann_whitney_output.txt:55-107,
# 184-257) repeat 1a-1c and 3a-3c value by value.

weighted_mw <- function(data, ...) {
  expect_warning(
    r <- mann_whitney(data, ..., group = gender, weights = sampling_weight),
    "no effect")
  r
}

test_that("Tests 2a-2c: weighted Mann-Whitney — matches SPSS", {
  r <- weighted_mw(survey_data, life_satisfaction, income, age)
  refs <- list(life_satisfaction = spss_values$test_1a_life_by_gender,
               income = spss_values$test_1b_income_by_gender,
               age = spss_values$test_1c_age_by_gender)
  for (v in names(refs)) {
    s <- extract_single(r, v)
    compare_mann_whitney(s$row, s$gs, refs[[v]], sprintf("2: weighted %s", v))
  }
})

test_that("Tests 4a-4c: weighted Mann-Whitney, grouped by region — matches SPSS", {
  r <- weighted_mw(group_by(survey_data, region), life_satisfaction, income, age)
  refs <- list(life_satisfaction = spss_values$test_3a_life_by_gender_grouped,
               income = spss_values$test_3b_income_by_gender_grouped,
               age = spss_values$test_3c_age_by_gender_grouped)
  for (v in names(refs)) {
    for (rg in spss_split_order) {
      cell <- extract_grouped_cell(r, rg, v)
      compare_mann_whitney(cell$row, cell$gs, refs[[v]][[rg]],
                           sprintf("4: weighted %s [%s]", v, rg))
    }
  }
})


# =============================================================================
# EDGE CASES
# =============================================================================

test_that("Edge case: more than 2 groups is an error that names kruskal_wallis()", {
  expect_error(
    mann_whitney(survey_data, life_satisfaction, group = education),
    regexp = "exactly 2 groups"
  )
})

test_that("Edge case: missing values reduce N exactly by the NAs", {
  d <- survey_data
  na_idx <- which(!is.na(d$life_satisfaction))[1:10]
  d$life_satisfaction[na_idx] <- NA
  base <- mann_whitney(survey_data, life_satisfaction, group = gender)
  red  <- mann_whitney(d,           life_satisfaction, group = gender)
  base_n <- base$results$group_stats[[1]]$group1$n + base$results$group_stats[[1]]$group2$n
  red_n  <- red$results$group_stats[[1]]$group1$n  + red$results$group_stats[[1]]$group2$n
  assert_spss_count(red_n, base_n - 10L,
                    label = "missing-value edge case: N reduction by 10")
})


# =============================================================================
# Exact significance — SPSS 32 NPAR TESTS /M-W
# =============================================================================
# References:
#   audit_checks_output.txt X8: x by g, 3 + 3 cases without ties,
#     /METHOD=EXACT (Exact Sig. 2-tailed, 1-tailed, Point Probability)
#   reference_gaps_output.txt G5: life_satisfaction by gender, first 16 cases
#     (with ties), default output
# For small samples SPSS always prints "Exact Sig. [2*(1-tailed Sig.)]",
# not corrected for ties ($p_exact); /METHOD=EXACT adds the permutation
# test, exact also with ties (exact = TRUE). Every value of the Ranks and
# Test Statistics tables is asserted.
# =============================================================================

mw_ranks <- function(r) {
  gs <- r$results$group_stats[[1]]
  list(n = c(gs$group1$n, gs$group2$n),
       mean = c(gs$group1$rank_mean, gs$group2$rank_mean))
}

test_that("X8: exact Mann-Whitney significance matches SPSS 32", {
  d <- data.frame(x = c(1, 2, 3, 10, 11, 12), g = c(1, 1, 1, 2, 2, 2))
  r <- mann_whitney(d, x, group = g, exact = TRUE)
  res <- r$results
  # audit_checks_output.txt:510-512
  rk <- mw_ranks(r)
  for (k in 1:2) {
    assert_spss_count(rk$n[k], 3, label = sprintf("X8 N group %d", k))
    assert_spss(rk$mean[k], c(2.00, 5.00)[k], tier = "display", precision = 2,
                label = sprintf("X8 mean rank group %d", k))
    assert_spss(rk$mean[k] * rk$n[k], c(6.00, 15.00)[k], tier = "display",
                precision = 2, label = sprintf("X8 sum of ranks group %d", k))
  }
  assert_spss_count(sum(rk$n), 6, label = "X8 N total")
  # audit_checks_output.txt:517-524
  assert_spss(res$U, 0, tier = "display", precision = 3, label = "X8 U")
  assert_spss(res$W, 6, tier = "display", precision = 3, label = "X8 W")
  assert_spss(res$Z, -1.964, tier = "display", precision = 3, label = "X8 Z")
  assert_spss(res$p_value, 0.050, tier = "display", precision = 3,
              what = "p_value", label = "X8 asymptotic p")
  assert_spss(res$p_exact, 0.100, tier = "display", precision = 3,
              what = "p_value", label = "X8 Exact Sig. [2*(1-tailed Sig.)]")
  assert_spss(res$p_exact_2sided, 0.100, tier = "display", precision = 3,
              what = "p_value", label = "X8 Exact Sig. (2-tailed)")
  assert_spss(res$p_exact_1sided, 0.050, tier = "display", precision = 3,
              what = "p_value", label = "X8 Exact Sig. (1-tailed)")
  assert_spss(res$p_point, 0.050, tier = "display", precision = 3,
              what = "p_value", label = "X8 Point Probability")
})

test_that("G5: small-sample Exact Sig. [2*(1-tailed Sig.)] matches SPSS 32", {
  d <- survey_data[survey_data$id <= 16, ]
  r <- mann_whitney(d, life_satisfaction, group = gender)
  res <- r$results
  # reference_gaps_output.txt:739-741
  rk <- mw_ranks(r)
  for (k in 1:2) {
    assert_spss_count(rk$n[k], c(9, 7)[k], label = sprintf("G5 N group %d", k))
    assert_spss(rk$mean[k], c(8.17, 8.93)[k], tier = "display", precision = 2,
                label = sprintf("G5 mean rank group %d", k))
    assert_spss(rk$mean[k] * rk$n[k], c(73.50, 62.50)[k], tier = "display",
                precision = 2, label = sprintf("G5 sum of ranks group %d", k))
  }
  assert_spss_count(sum(rk$n), 16, label = "G5 N total")
  # reference_gaps_output.txt:746-750
  assert_spss(res$U, 28.5, tier = "display", precision = 3, label = "G5 U")
  assert_spss(res$W, 73.5, tier = "display", precision = 3, label = "G5 W")
  assert_spss(res$Z, -0.328, tier = "display", precision = 3, label = "G5 Z")
  assert_spss(res$p_value, 0.743, tier = "display", precision = 3,
              what = "p_value", label = "G5 asymptotic p")
  assert_spss(res$p_exact, 0.758, tier = "display", precision = 3,
              what = "p_value", label = "G5 Exact Sig. [2*(1-tailed Sig.)]")
  # no exact = TRUE: no permutation columns
  expect_false("p_exact_2sided" %in% names(res))
  out <- capture.output(print(summary(r)))
  expect_true(any(grepl("Exact Sig. [2*(1-tailed Sig.)]: .758", out, fixed = TRUE)))
})

test_that("Exact Sig. [2*(1-tailed Sig.)] is not computed for large samples", {
  r <- mann_whitney(survey_data, life_satisfaction, group = gender)
  expect_true(is.na(r$results$p_exact))
})

test_that("exact = TRUE with ties equals a full enumeration of all splits", {
  d <- survey_data[survey_data$id <= 16 & !is.na(survey_data$life_satisfaction), ]
  r <- mann_whitney(d, life_satisfaction, group = gender, exact = TRUE)$results
  x <- as.numeric(d$life_satisfaction)
  g1 <- as.integer(d$gender) == 1
  rk <- rank(x)
  n1 <- sum(g1)
  sums <- utils::combn(length(x), n1, function(i) sum(rk[i]))
  obs <- sum(rk[g1])
  e <- n1 * (length(x) + 1) / 2
  tol <- 1e-9
  expect_equal(r$p_exact_2sided,
               mean(abs(sums - e) >= abs(obs - e) - tol), tolerance = 1e-12)
  expect_equal(r$p_exact_1sided,
               if (obs > e) mean(sums >= obs - tol) else mean(sums <= obs + tol),
               tolerance = 1e-12)
  expect_equal(r$p_point, mean(abs(sums - obs) < tol), tolerance = 1e-12)
})

test_that("exact = TRUE with case weights equals the replicated cases", {
  d <- data.frame(x = c(1, 2, 2, 3, 5, 4, 6), g = c(1, 1, 1, 2, 2, 2, 2),
                  w = c(2, 1, 3, 1, 2, 1, 1))
  rw <- mann_whitney(d, x, group = g, weights = w, exact = TRUE)$results
  rep_d <- d[rep(seq_len(nrow(d)), d$w), c("x", "g")]
  ru <- mann_whitney(rep_d, x, group = g, exact = TRUE)$results
  for (cl in c("p_exact", "p_exact_2sided", "p_exact_1sided", "p_point")) {
    expect_equal(rw[[cl]], ru[[cl]], tolerance = 1e-12)
  }
  expect_error(mann_whitney(d, x, group = g, exact = NA), "TRUE")
})


test_that("G5: Descriptive Statistics of NPAR TESTS /STATISTICS=DESCRIPTIVES", {
  # reference_gaps_output.txt:731-733: N, Mean, Std. Deviation, Minimum,
  # Maximum of the test variable and of the grouping variable (its codes),
  # computed by describe() on the same 16 cases
  d <- survey_data[survey_data$id <= 16, ]
  d$gender <- as.numeric(d$gender)
  r <- describe(d, life_satisfaction, gender, show = "all")$results
  ref <- list(life_satisfaction = c(N = "16", Mean = "2.88", SD = "1.147",
                                    Min = "1", Max = "5"),
              gender = c(N = "16", Mean = "1.4375", SD = ".51235",
                         Min = "1.00", Max = "2.00"))
  for (v in names(ref)) {
    for (st in names(ref[[v]])) {
      assert_spss_printed(r[[paste0(v, "_", st)]], ref[[v]][[st]],
                          sprintf("G5 descriptives %s %s", v, st))
    }
  }
})


# =============================================================================
# SPSS 32 S3a: NPAR TESTS /M-W under WEIGHT BY w_wide
# =============================================================================
# weights_parity_output.txt:554-564. NPAR TESTS rounds each case weight
# (w_wide 0.35 rounds to 0: those cases drop out). Every value of the Ranks
# and Test Statistics tables.
test_that("SPSS 32 S3a: weighted Mann-Whitney (rounded case weights)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  r <- suppressWarnings(mann_whitney(d, life_satisfaction, group = gender,
                                     weights = w_wide))
  res <- r$results
  rk <- mw_ranks(r)
  ref <- rbind(c("1974", "2047.31", "4041391.00"),   # weights_parity_output.txt:554
               c("2142", "2068.81", "4431395.00"))   # weights_parity_output.txt:555
  for (k in 1:2) {
    assert_spss_printed(rk$n[k], ref[k, 1], sprintf("S3a N group %d", k))
    assert_spss_printed(rk$mean[k], ref[k, 2], sprintf("S3a mean rank group %d", k))
    assert_spss_printed(rk$mean[k] * rk$n[k], ref[k, 3], sprintf("S3a sum of ranks group %d", k))
  }
  assert_spss_printed(sum(rk$n), "4116", "S3a N total")              # weights_parity_output.txt:556
  assert_spss_printed(res$U, "2092066.000", "S3a U")                 # weights_parity_output.txt:561
  assert_spss_printed(res$W, "4041391.000", "S3a W")                 # weights_parity_output.txt:562
  assert_spss_printed(res$Z, "-.600", "S3a Z")                       # weights_parity_output.txt:563
  assert_spss_printed(res$p_value, ".549", "S3a Asymp. Sig.", what = "p_value")  # :564
})
