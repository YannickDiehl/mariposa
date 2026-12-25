# =============================================================================
# friedman_test — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::friedman_test() against SPSS Statistics 32 NPAR /FRIEDMAN.
# Reference output: tests/spss_reference/outputs/friedman_test_output.txt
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

  # ---- Test 1a: trust_government, trust_media, trust_science ----------
  test_1a_trust = list(
    mean_ranks = c(trust_government = 1.81,        # friedman_test_output.txt:6
                   trust_media       = 1.68,        # friedman_test_output.txt:7
                   trust_science     = 2.51),       # friedman_test_output.txt:8
    n  = 2135L,        # friedman_test_output.txt:12
    chi_sq = 1009.035, # friedman_test_output.txt:13
    df = 2L,           # friedman_test_output.txt:14
    p  = "<.001"       # friedman_test_output.txt:15
  ),

  # ---- Test 1b: life_satisfaction, environmental_concern, political_orientation
  test_1b_lifestyle = list(
    mean_ranks = c(life_satisfaction     = 2.21,    # friedman_test_output.txt:23
                   environmental_concern = 2.17,    # friedman_test_output.txt:24
                   political_orientation = 1.62),   # friedman_test_output.txt:25
    n  = 2139L,        # friedman_test_output.txt:29
    chi_sq = 553.909,  # friedman_test_output.txt:30
    df = 2L,           # friedman_test_output.txt:31
    p  = "<.001"       # friedman_test_output.txt:32
  ),

  # ---- Test 3a: trust variables, grouped by region --------------------
  test_3a_trust_grouped = list(
    East = list(
      mean_ranks = c(trust_government = 1.80,      # friedman_test_output.txt:74
                     trust_media       = 1.67,      # friedman_test_output.txt:75
                     trust_science     = 2.53),     # friedman_test_output.txt:76
      n  = 422L,        # friedman_test_output.txt:83
      chi_sq = 217.100, # friedman_test_output.txt:84
      df = 2L,          # friedman_test_output.txt:85
      p  = "<.001"      # friedman_test_output.txt:86
    ),
    West = list(
      mean_ranks = c(trust_government = 1.81,      # friedman_test_output.txt:77
                     trust_media       = 1.68,      # friedman_test_output.txt:78
                     trust_science     = 2.50),     # friedman_test_output.txt:79
      n  = 1713L,       # friedman_test_output.txt:87
      chi_sq = 792.344, # friedman_test_output.txt:88
      df = 2L,          # friedman_test_output.txt:89
      p  = "<.001"      # friedman_test_output.txt:90
    )
  ),

  # ---- Test 5: longitudinal_data_wide score_T1..T4 --------------------
  test_5_longitudinal = list(
    mean_ranks = c(score_T1 = 1.65,   # friedman_test_output.txt:123
                   score_T2 = 2.31,   # friedman_test_output.txt:124
                   score_T3 = 2.84,   # friedman_test_output.txt:125
                   score_T4 = 3.20),  # friedman_test_output.txt:126
    n  = 75L,         # friedman_test_output.txt:130
    chi_sq = 61.192,  # friedman_test_output.txt:131
    df = 3L,          # friedman_test_output.txt:132
    p  = "<.001"      # friedman_test_output.txt:133
  ),

  # ---- Test 5b: longitudinal grouped by treatment group --------------
  test_5b_longitudinal_grouped = list(
    Control = list(
      mean_ranks = c(score_T1 = 2.08, score_T2 = 2.51,         # friedman_test_output.txt:141-142
                     score_T3 = 2.62, score_T4 = 2.79),         # friedman_test_output.txt:143-144
      n  = 39L,          # friedman_test_output.txt:152
      chi_sq = 6.538,    # friedman_test_output.txt:153
      df = 3L,           # friedman_test_output.txt:154
      p  = 0.088         # friedman_test_output.txt:155
    ),
    Treatment = list(
      mean_ranks = c(score_T1 = 1.19, score_T2 = 2.08,         # friedman_test_output.txt:145-146
                     score_T3 = 3.08, score_T4 = 3.64),         # friedman_test_output.txt:147-148
      n  = 36L,          # friedman_test_output.txt:156
      chi_sq = 75.933,   # friedman_test_output.txt:157
      df = 3L,           # friedman_test_output.txt:158
      p  = "<.001"       # friedman_test_output.txt:159
    )
  )
)


# =============================================================================
# COMPARISON HELPER
# =============================================================================

compare_friedman <- function(row, spss, scenario) {
  assert_spss(as.numeric(row$chi_squared), spss$chi_sq,
              tier = "display", precision = 3,
              label = sprintf("[%s] Chi-Square", scenario))
  assert_spss_count(as.numeric(row$df), spss$df,
                    label = sprintf("[%s] df", scenario))
  assert_spss(as.numeric(row$p_value), spss$p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] p-value", scenario))
  assert_spss_count(as.numeric(row$n), spss$n,
                    label = sprintf("[%s] N", scenario))

  # Per-variable mean ranks
  mr <- row$mean_ranks[[1]]
  for (var in names(spss$mean_ranks)) {
    expected <- spss$mean_ranks[[var]]
    actual   <- as.numeric(mr[[var]])
    assert_spss(actual, expected,
                tier = "display", precision = 2,
                label = sprintf("[%s] Mean Rank: %s", scenario, var))
  }
}

extract_grouped_row <- function(result, group_value) {
  r <- result$results
  group_cols <- setdiff(names(r), c("chi_squared", "df", "p_value",
                                     "kendall_w", "n", "k", "mean_ranks"))
  if (length(group_cols) == 0L) stop("not a grouped result")
  # Just take the first group column
  gc <- group_cols[1]
  sel <- as.character(r[[gc]]) == as.character(group_value)
  r <- r[sel, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(sprintf("expected 1 row for %s=%s, got %d", gc, group_value, nrow(r)),
         call. = FALSE)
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

test_that("Test 1a: Friedman trust variables — matches SPSS", {
  r <- survey_data |>
    friedman_test(trust_government, trust_media, trust_science)
  compare_friedman(r$results, spss_values$test_1a_trust,
                   "1a: trust_gov/media/science")
})

test_that("Test 1b: Friedman life_sat/env_concern/political — matches SPSS", {
  r <- survey_data |>
    friedman_test(life_satisfaction, environmental_concern, political_orientation)
  compare_friedman(r$results, spss_values$test_1b_lifestyle,
                   "1b: life_sat/env/political")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: Friedman trust variables, grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    friedman_test(trust_government, trust_media, trust_science)
  for (rg in c("East", "West")) {
    row <- extract_grouped_row(r, rg)
    compare_friedman(row, spss_values$test_3a_trust_grouped[[rg]],
                     sprintf("3a: trust [%s]", rg))
  }
})


# =============================================================================
# LONGITUDINAL SCENARIOS
# =============================================================================

test_that("Test 5: Friedman longitudinal scores T1-T4 — matches SPSS", {
  r <- longitudinal_data_wide |>
    friedman_test(score_T1, score_T2, score_T3, score_T4)
  compare_friedman(r$results, spss_values$test_5_longitudinal,
                   "5: longitudinal scores")
})

test_that("Test 5b: Friedman longitudinal, grouped by treatment group — matches SPSS", {
  r <- longitudinal_data_wide |>
    group_by(group) |>
    friedman_test(score_T1, score_T2, score_T3, score_T4)
  for (grp in c("Control", "Treatment")) {
    row <- extract_grouped_row(r, grp)
    compare_friedman(row, spss_values$test_5b_longitudinal_grouped[[grp]],
                     sprintf("5b: longitudinal [%s]", grp))
  }
})


# =============================================================================
# SCENARIOS 2 AND 4 — WEIGHTED (WEIGHT BY sampling_weight)
# =============================================================================
# SPSS rounds each case weight; sampling_weight (0.70-1.40) always rounds to
# 1, so the weighted tables 2a, 2b and 4 (friedman_test_output.txt:35-67,
# 93-115) repeat 1a, 1b and 3 value by value.

weighted_fr <- function(data, ...) {
  expect_warning(r <- friedman_test(data, ..., weights = sampling_weight),
                 "no effect")
  r
}

test_that("Tests 2a-2b: weighted Friedman — matches SPSS", {
  r <- weighted_fr(survey_data, trust_government, trust_media, trust_science)
  compare_friedman(r$results, spss_values$test_1a_trust, "2a: weighted trust")
  r <- weighted_fr(survey_data, life_satisfaction, environmental_concern,
                   political_orientation)
  compare_friedman(r$results, spss_values$test_1b_lifestyle,
                   "2b: weighted life_sat/env/political")
})

test_that("Test 4: weighted Friedman, grouped by region — matches SPSS", {
  r <- weighted_fr(group_by(survey_data, region), trust_government, trust_media,
                   trust_science)
  for (rg in c("East", "West")) {
    compare_friedman(extract_grouped_row(r, rg),
                     spss_values$test_3a_trust_grouped[[rg]],
                     sprintf("4: weighted trust [%s]", rg))
  }
})


# =============================================================================
# EDGE CASES
# =============================================================================

test_that("Edge case: fewer than 2 variables triggers error", {
  expect_error(
    friedman_test(survey_data, trust_government),
    regexp = "at least"
  )
})


# =============================================================================
# SPSS 32 S3d: NPAR TESTS /FRIEDMAN under WEIGHT BY w_wide
# =============================================================================
# weights_parity_output.txt:705-714, each case weight rounded (NPAR TESTS).
test_that("SPSS 32 S3d: weighted Friedman (rounded case weights)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  res <- suppressWarnings(friedman_test(d, trust_government, trust_media,
                                        trust_science, weights = w_wide))$results
  mr <- res$mean_ranks[[1]]
  assert_spss_printed(mr$trust_government, "1.81", "S3d mean rank trust_government")  # :705
  assert_spss_printed(mr$trust_media, "1.68", "S3d mean rank trust_media")            # :706
  assert_spss_printed(mr$trust_science, "2.51", "S3d mean rank trust_science")        # :707
  assert_spss_printed(res$n, "3630", "S3d N")                                         # :711
  assert_spss_printed(res$chi_squared, "1701.781", "S3d Chi-Square")                  # :712
  assert_spss_printed(res$df, "2", "S3d df")                                          # :713
  assert_spss_printed(res$p_value, ".000", "S3d Asymp. Sig.", what = "p_value")      # :714
})
