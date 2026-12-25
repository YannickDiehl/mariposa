# =============================================================================
# binomial_test — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::binomial_test() against SPSS Statistics 32 NPAR /BINOMIAL.
# Reference output: tests/spss_reference/outputs/binomial_test_output.txt
#
# WEIGHT BY: NPAR TESTS replicates each case as many times as its rounded
# weight indicates (IBM SPSS Statistics Algorithms); see Scenarios 2 and 4
# and tests/testthat/test-rounded-case-weights.R for weights other than 1.
#
# Source audit (R/binomial_test.R): no round(sum(w)) bug.
#
# Group 1: SPSS takes the category of the first valid case in the data
# (per split group) as "Group 1"; mariposa does the same (0.7.4), so
# cat1_name is asserted against SPSS's Group 1. It matters beyond display
# when the test proportion is not .5: SPSS then tests Group 1 one-tailed
# (Test 1d). Counts are matched by name.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# =============================================================================
# SPSS REFERENCE VALUES
# =============================================================================
# SPSS Test 1a: variable "Female (0=Male, 1=Female)" — but mariposa uses
# the gender factor directly. The TOTAL N, p-value, and Male/Female counts
# match in cross-reference.
# =============================================================================

spss_values <- list(

  # ---- Test 1a: gender (binary), test against 0.5 -----------------------
  # NOTE: SPSS derived a "Female (0=Male, 1=Female)" variable from the gender
  # variable with reversed labelling — SPSS prints Male=1306, Female=1194,
  # but the underlying R-level gender factor has Male=1194, Female=1306
  # (same total, same p-value, labels swapped). Reference counts here are
  # the R-level (mariposa) values; the p-value matches SPSS exactly.
  test_1a_gender = list(
    group1 = "Female",                           # binomial_test_output.txt:11 (swapped label "Male")
    counts = c(Male = 1194L, Female = 1306L),   # swapped from binomial_test_output.txt:11-12
    n_total = 2500L,                             # binomial_test_output.txt:13
    test_prop = 0.50,                            # binomial_test_output.txt:11
    obs_prop1 = 0.52,                            # binomial_test_output.txt:11
    obs_prop2 = 0.48,                            # binomial_test_output.txt:12
    p = 0.026                                    # binomial_test_output.txt:11 (matches)
  ),

  # ---- Test 1b: region East/West, test against 0.5 ----------------------
  test_1b_east = list(
    group1 = "East",                             # binomial_test_output.txt:23
    counts = c(East = 485L, West = 2015L),       # binomial_test_output.txt:23-24
    n_total = 2500L,                             # binomial_test_output.txt:25
    test_prop = 0.50,                            # binomial_test_output.txt:23
    obs_prop1 = 0.19,                            # binomial_test_output.txt:23
    obs_prop2 = 0.81,                            # binomial_test_output.txt:24
    p = "<.001"                                  # binomial_test_output.txt:23 (".000")
  ),

  # ---- Test 1c: derived High Life Satisfaction (life_sat >= 4) ---------
  # SPSS coding: 0 = Low (life_sat < 4), 1 = High (life_sat >= 4)
  test_1c_high_life = list(
    group1 = "High",                             # binomial_test_output.txt:35
    counts = c(High = 1397L, Low = 1024L),       # binomial_test_output.txt:35-36
    n_total = 2421L,                             # binomial_test_output.txt:37
    test_prop = 0.50,                            # binomial_test_output.txt:35
    obs_prop1 = 0.58,                            # binomial_test_output.txt:35
    obs_prop2 = 0.42,                            # binomial_test_output.txt:36
    p = "<.001"                                  # binomial_test_output.txt:35
  ),

  # ---- Test 1d: high_life_sat against 0.60 (1-tailed) --------------------
  # With a test proportion other than .5 SPSS reports the exact one-tailed
  # p of Group 1 in the direction of the observed proportion (footnote a).
  test_1d_high_life_p60 = list(
    group1 = "High",                             # binomial_test_output.txt:47
    counts = c(High = 1397L, Low = 1024L),       # binomial_test_output.txt:47-48
    n_total = 2421L,                             # binomial_test_output.txt:49
    test_prop = 0.6,                             # binomial_test_output.txt:47
    obs_prop1 = 0.6,                             # binomial_test_output.txt:47
    obs_prop2 = 0.4,                             # binomial_test_output.txt:48
    prop_precision = 1,                          # SPSS prints the proportions with 1 decimal here
    p = 0.011,                                   # binomial_test_output.txt:47 (Exact Sig. 1-tailed)
    alternative = "less"                         # binomial_test_output.txt:50
  ),

  # ---- Test 3a: gender grouped by region (2-tailed, p=0.5) -------------
  # Same gender-label swap as Test 1a — counts here are R-level (mariposa).
  test_3a_gender_by_region = list(
    East = list(group1 = "Female",                                          # binomial_test_output.txt:88 (swapped label "Male")
                counts = c(Male = 238L, Female = 247L), n_total = 485L,
                test_prop = 0.50,                                           # binomial_test_output.txt:88
                obs_prop1 = 0.51,                                           # binomial_test_output.txt:88
                obs_prop2 = 0.49,                                           # binomial_test_output.txt:89
                p = 0.716),
    West = list(group1 = "Male",                                            # binomial_test_output.txt:91 (swapped label "Female")
                counts = c(Male = 956L, Female = 1059L), n_total = 2015L,
                test_prop = 0.50,                                           # binomial_test_output.txt:91
                obs_prop1 = 0.47,                                           # binomial_test_output.txt:91
                obs_prop2 = 0.53,                                           # binomial_test_output.txt:92
                p = 0.023)
  ),

  # ---- Test 3b: high_life grouped by region -----------------------------
  test_3b_high_life_by_region = list(
    East = list(group1 = "High",                                            # binomial_test_output.txt:103
                counts = c(High = 271L, Low = 194L), n_total = 465L,       # binomial_test_output.txt:103-105
                test_prop = 0.50,                                           # binomial_test_output.txt:103
                obs_prop1 = 0.58,                                           # binomial_test_output.txt:103
                obs_prop2 = 0.42,                                           # binomial_test_output.txt:104
                p = "<.001"),                                                # binomial_test_output.txt:103
    West = list(group1 = "Low",                                             # binomial_test_output.txt:106
                counts = c(High = 1126L, Low = 830L), n_total = 1956L,     # binomial_test_output.txt:106-108
                test_prop = 0.50,                                           # binomial_test_output.txt:106
                obs_prop1 = 0.42,                                           # binomial_test_output.txt:106
                obs_prop2 = 0.58,                                           # binomial_test_output.txt:107
                p = "<.001")                                                 # binomial_test_output.txt:106
  )
)


# =============================================================================
# COMPARISON HELPER
# =============================================================================

#' Compare a binomial_test row against SPSS reference.
#'
#' SPSS reports two categories. mariposa puts them as cat1_name/n1 and
#' cat2_name/n2; Group 1 must be the same category, counts are matched by
#' name.
compare_binomial <- function(row, spss, scenario) {
  if (!is.null(spss$group1)) {
    expect_identical(as.character(row$cat1_name), spss$group1,
                     label = sprintf("[%s] Group 1", scenario))
  }
  if (!is.null(spss$alternative)) {
    expect_identical(row$alternative, spss$alternative,
                     label = sprintf("[%s] one-tailed direction", scenario))
  }
  assert_spss(as.numeric(row$p_value), spss$p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] p-value", scenario))

  # Observed Prop. of Group 1 / Group 2 and Test Prop., at the decimals SPSS
  # prints (2, or 1 in Test 1d)
  prop_precision <- spss$prop_precision %||% 2
  for (key in c("obs_prop1", "obs_prop2", "test_prop")) {
    if (is.null(spss[[key]])) next
    assert_spss(as.numeric(row[[key]]), spss[[key]],
                tier = "display", precision = prop_precision,
                label = sprintf("[%s] %s", scenario, key))
  }

  # Total N: exact integer
  assert_spss_count(as.numeric(row$n_total), spss$n_total,
                    label = sprintf("[%s] total N", scenario))

  # Cell counts: lookup by name
  cat1 <- as.character(row$cat1_name)
  cat2 <- as.character(row$cat2_name)
  for (cat_name in names(spss$counts)) {
    expected <- spss$counts[[cat_name]]
    actual <- if (identical(cat1, cat_name)) {
      as.integer(row$n1[1])
    } else if (identical(cat2, cat_name)) {
      as.integer(row$n2[1])
    } else {
      stop(sprintf("[%s] cat name %s not in mariposa output (%s, %s)",
                   scenario, cat_name, cat1, cat2), call. = FALSE)
    }
    assert_spss_count(actual, expected,
                      label = sprintf("[%s] N(%s)", scenario, cat_name))
  }
}

extract_grouped_row <- function(result, region) {
  r <- result$results
  r <- r[r$region == region, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(sprintf("expected 1 row for region=%s", region), call. = FALSE)
  }
  r
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())

# Derive the binary variables SPSS uses
survey_data$east_region   <- ifelse(survey_data$region == "East", "East", "West")
survey_data$east_region   <- factor(survey_data$east_region, levels = c("East", "West"))
# Coded as in the SPSS syntax (0 = Low, 1 = High): Group 1 is still High,
# the category of the first case, not the lowest code
if (requireNamespace("haven", quietly = TRUE)) {
  survey_data$high_life_sat <- haven::labelled(
    ifelse(survey_data$life_satisfaction >= 4, 1, 0), c(Low = 0, High = 1))
}


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: Binomial gender (vs 0.5) — matches SPSS", {
  r <- survey_data |> binomial_test(gender)
  compare_binomial(r$results, spss_values$test_1a_gender,
                   "1a: gender vs 0.5")
})

test_that("Test 1b: Binomial east_region (vs 0.5) — matches SPSS", {
  r <- survey_data |> binomial_test(east_region)
  compare_binomial(r$results, spss_values$test_1b_east,
                   "1b: east_region vs 0.5")
})

test_that("Test 1c: Binomial derived high_life_sat (vs 0.5) — matches SPSS", {
  skip_if_not_installed("haven")
  r <- survey_data |> binomial_test(high_life_sat)
  compare_binomial(r$results, spss_values$test_1c_high_life,
                   "1c: high_life_sat vs 0.5")
})

test_that("Test 1d: Binomial high_life_sat (vs 0.6, 1-tailed) — matches SPSS", {
  skip_if_not_installed("haven")
  r <- survey_data |> binomial_test(high_life_sat, p = 0.60)
  compare_binomial(r$results, spss_values$test_1d_high_life_p60,
                   "1d: high_life_sat vs 0.6")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: Binomial gender, grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |> binomial_test(gender)
  for (rg in c("East", "West")) {
    row <- extract_grouped_row(r, rg)
    compare_binomial(row, spss_values$test_3a_gender_by_region[[rg]],
                     sprintf("3a: gender [%s]", rg))
  }
})

test_that("Test 3b: Binomial high_life_sat, grouped by region — matches SPSS", {
  skip_if_not_installed("haven")
  r <- survey_data |> group_by(region) |> binomial_test(high_life_sat)
  for (rg in c("East", "West")) {
    row <- extract_grouped_row(r, rg)
    compare_binomial(row, spss_values$test_3b_high_life_by_region[[rg]],
                     sprintf("3b: high_life [%s]", rg))
  }
})


# =============================================================================
# SCENARIOS 2 AND 4 — WEIGHTED (WEIGHT BY sampling_weight)
# =============================================================================
# SPSS rounds each case weight; sampling_weight (0.70-1.40) always rounds to
# 1, so the weighted tables 2a/2b/4a/4b (binomial_test_output.txt:52-140)
# repeat 1a/1c/3a/3b value by value. Rounding each category total instead
# would give 1195/1321 for 2a, where SPSS prints 1194/1306.
# =============================================================================

weighted_binomial <- function(data, ...) {
  expect_warning(r <- binomial_test(data, ..., weights = sampling_weight),
                 "no effect")
  r
}

test_that("Test 2a: weighted gender — matches SPSS", {
  r <- weighted_binomial(survey_data, gender)
  compare_binomial(r$results, spss_values$test_1a_gender, "2a: weighted gender")
})

test_that("Test 2b: weighted high_life_sat — matches SPSS", {
  skip_if_not_installed("haven")
  r <- weighted_binomial(survey_data, high_life_sat)
  compare_binomial(r$results, spss_values$test_1c_high_life,
                   "2b: weighted high_life_sat")
})

test_that("Test 4a: weighted gender, grouped by region — matches SPSS", {
  r <- weighted_binomial(group_by(survey_data, region), gender)
  for (rg in c("East", "West")) {
    compare_binomial(extract_grouped_row(r, rg),
                     spss_values$test_3a_gender_by_region[[rg]],
                     sprintf("4a: weighted gender [%s]", rg))
  }
})

test_that("Test 4b: weighted high_life_sat, grouped by region — matches SPSS", {
  skip_if_not_installed("haven")
  r <- weighted_binomial(group_by(survey_data, region), high_life_sat)
  for (rg in c("East", "West")) {
    compare_binomial(extract_grouped_row(r, rg),
                     spss_values$test_3b_high_life_by_region[[rg]],
                     sprintf("4b: weighted high_life_sat [%s]", rg))
  }
})


# =============================================================================
# SPSS 32 S3e: NPAR TESTS /BINOMIAL (.50)=female under WEIGHT BY w_wide
# =============================================================================
# weights_parity_output.txt:751-753, each case weight rounded (NPAR TESTS).
test_that("SPSS 32 S3e: weighted binomial test (rounded case weights)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  d$female <- as.numeric(d$gender == "Female")
  res <- suppressWarnings(binomial_test(d, female, weights = w_wide))$results
  expect_identical(as.character(res$cat1_name), "1")      # Group 1 = 1.00
  ref <- c(n1 = "2203", obs_prop1 = ".52", test_prop = ".50",   # :751
           n2 = "2047", obs_prop2 = ".48",                       # :752
           n_total = "4250")                                     # :753
  for (k in names(ref)) assert_spss_printed(res[[k]], ref[[k]], paste("S3e", k))
  assert_spss_printed(res$obs_prop1 + res$obs_prop2, "1.00", "S3e total proportion")  # :753
  assert_spss_printed(res$p_value, ".017", "S3e Exact Sig. (2-tailed)", what = "p_value")  # :751
})
