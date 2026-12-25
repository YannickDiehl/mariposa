# =============================================================================
# kendall_tau — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::kendall_tau() against SPSS Statistics 32 NONPAR CORR
# (Kendall's tau-b). Reference: kendall_tau_output.txt
#
# Coverage (unweighted, every cell SPSS prints: tau, Sig. and pair N of the
# upper triangle plus the diagonal N, variable order as SPSS prints it):
#   Tests 1a-1f  ungrouped matrices (2x2 up to 5x5)
#   Tests 3a-3d  SPLIT FILE by region (East, West in SPSS order)
#   Test  5a     single pair, 5b listwise deletion (Listwise N),
#         5c     one-tailed (alternative = "greater")
#
# WEIGHT BY: NONPAR CORR replicates each case as many times as its rounded
# weight indicates (IBM SPSS Statistics Algorithms). sampling_weight
# (0.70-1.40) always rounds to 1, so the weighted tables 2a-2f and 4a-4d
# repeat 1a-1f and 3a-3d value by value. Weights other than 1 are covered by
# tests/testthat/test-rounded-case-weights.R (replicated cases).
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# One upper-triangle cell of an SPSS NONPAR CORR matrix: row and column
# variable plus the three values SPSS prints for the pair (coefficient,
# Sig., N). Each cell cites its SPSS row block (coefficient line .. N line;
# the pair's values sit in the column of `col`). Sig. printed as ".000" is
# cached as "<.001" (Charter §4 sentinel).
np_cell <- function(row, col, coef, p, n) {
  list(row = row, col = col, coef = coef, p = p, n = n)
}


# =============================================================================
# SPSS REFERENCE VALUES
# =============================================================================

spss_values <- list(

  # ---- Test 1a (kendall_tau_output.txt:3): Life satisfaction, Political orientation, Trust media
  test_1a = list(
    cells = list(
      np_cell("life_satisfaction",     "political_orientation", -0.004,   0.832, 2228),  # kendall_tau_output.txt:11-13
      np_cell("life_satisfaction",     "trust_media",            0.023,   0.176, 2291),  # kendall_tau_output.txt:11-13
      np_cell("political_orientation", "trust_media",            0.003,   0.883, 2177)   # kendall_tau_output.txt:14-16
    ),
    diag_n = c(
      life_satisfaction     = 2421,  # kendall_tau_output.txt:13
      political_orientation = 2299,  # kendall_tau_output.txt:16
      trust_media           = 2367   # kendall_tau_output.txt:19
    )
  ),

  # ---- Test 1b (kendall_tau_output.txt:21): Income, Age, Life satisfaction
  test_1b = list(
    cells = list(
      np_cell("income",                "age",                    0.002,   0.867, 2186),  # kendall_tau_output.txt:29-31
      np_cell("income",                "life_satisfaction",      0.353, "<.001", 2115),  # kendall_tau_output.txt:29-31
      np_cell("age",                   "life_satisfaction",     -0.018,   0.232, 2421)   # kendall_tau_output.txt:32-34
    ),
    diag_n = c(
      income                = 2186,  # kendall_tau_output.txt:31
      age                   = 2500,  # kendall_tau_output.txt:34
      life_satisfaction     = 2421   # kendall_tau_output.txt:37
    )
  ),

  # ---- Test 1c (kendall_tau_output.txt:40): Trust government, Trust media, Trust science
  test_1c = list(
    cells = list(
      np_cell("trust_government",      "trust_media",            0.006,   0.722, 2227),  # kendall_tau_output.txt:48-50
      np_cell("trust_government",      "trust_science",          0.022,   0.205, 2255),  # kendall_tau_output.txt:48-50
      np_cell("trust_media",           "trust_science",          0.013,   0.455, 2272)   # kendall_tau_output.txt:51-53
    ),
    diag_n = c(
      trust_government      = 2354,  # kendall_tau_output.txt:50
      trust_media           = 2367,  # kendall_tau_output.txt:53
      trust_science         = 2398   # kendall_tau_output.txt:56
    )
  ),

  # ---- Test 1d (kendall_tau_output.txt:58): Political orientation with trust variables
  test_1d = list(
    cells = list(
      np_cell("political_orientation", "trust_government",      -0.045,   0.011, 2168),  # kendall_tau_output.txt:66-68
      np_cell("political_orientation", "trust_media",            0.003,   0.883, 2177),  # kendall_tau_output.txt:66-68
      np_cell("political_orientation", "trust_science",          0.027,   0.129, 2202),  # kendall_tau_output.txt:66-68
      np_cell("trust_government",      "trust_media",            0.006,   0.722, 2227),  # kendall_tau_output.txt:69-71
      np_cell("trust_government",      "trust_science",          0.022,   0.205, 2255),  # kendall_tau_output.txt:69-71
      np_cell("trust_media",           "trust_science",          0.013,   0.455, 2272)   # kendall_tau_output.txt:72-74
    ),
    diag_n = c(
      political_orientation = 2299,  # kendall_tau_output.txt:68
      trust_government      = 2354,  # kendall_tau_output.txt:71
      trust_media           = 2367,  # kendall_tau_output.txt:74
      trust_science         = 2398   # kendall_tau_output.txt:77
    )
  ),

  # ---- Test 1e (kendall_tau_output.txt:80): Income and Age
  test_1e = list(
    cells = list(
      np_cell("income",                "age",                    0.002,   0.867, 2186)   # kendall_tau_output.txt:88-90
    ),
    diag_n = c(
      income                = 2186,  # kendall_tau_output.txt:90
      age                   = 2500   # kendall_tau_output.txt:93
    )
  ),

  # ---- Test 1f (kendall_tau_output.txt:95): Comprehensive variable set
  test_1f = list(
    cells = list(
      np_cell("life_satisfaction",     "income",                 0.353, "<.001", 2115),  # kendall_tau_output.txt:103-105
      np_cell("life_satisfaction",     "age",                   -0.018,   0.232, 2421),  # kendall_tau_output.txt:103-105
      np_cell("life_satisfaction",     "political_orientation", -0.004,   0.832, 2228),  # kendall_tau_output.txt:103-105
      np_cell("life_satisfaction",     "environmental_concern",  0.002,   0.903, 2324),  # kendall_tau_output.txt:103-105
      np_cell("income",                "age",                    0.002,   0.867, 2186),  # kendall_tau_output.txt:106-108
      np_cell("income",                "political_orientation", -0.022,   0.189, 2008),  # kendall_tau_output.txt:106-108
      np_cell("income",                "environmental_concern",  0.003,   0.868, 2097),  # kendall_tau_output.txt:106-108
      np_cell("age",                   "political_orientation", -0.027,   0.079, 2299),  # kendall_tau_output.txt:109-111
      np_cell("age",                   "environmental_concern",  0.015,   0.321, 2400),  # kendall_tau_output.txt:109-111
      np_cell("political_orientation", "environmental_concern", -0.486, "<.001", 2207)   # kendall_tau_output.txt:112-114
    ),
    diag_n = c(
      life_satisfaction     = 2421,  # kendall_tau_output.txt:105
      income                = 2186,  # kendall_tau_output.txt:108
      age                   = 2500,  # kendall_tau_output.txt:111
      political_orientation = 2299,  # kendall_tau_output.txt:114
      environmental_concern = 2400   # kendall_tau_output.txt:117
    )
  ),

  # ---- Test 3a (kendall_tau_output.txt:241): Life satisfaction, Political orientation, Trust media -- by region
  test_3a = list(
    East = list(
      cells = list(
        np_cell("life_satisfaction",     "political_orientation",  0.007,   0.851,  427),  # kendall_tau_output.txt:249-251
        np_cell("life_satisfaction",     "trust_media",           -0.049,   0.216,  440),  # kendall_tau_output.txt:249-251
        np_cell("political_orientation", "trust_media",            0.058,   0.153,  420)   # kendall_tau_output.txt:252-254
      ),
      diag_n = c(
        life_satisfaction     =  465,  # kendall_tau_output.txt:251
        political_orientation =  443,  # kendall_tau_output.txt:254
        trust_media           =  460   # kendall_tau_output.txt:257
      )
    ),
    West = list(
      cells = list(
        np_cell("life_satisfaction",     "political_orientation", -0.007,   0.733, 1801),  # kendall_tau_output.txt:258-260
        np_cell("life_satisfaction",     "trust_media",            0.040,   0.037, 1851),  # kendall_tau_output.txt:258-260
        np_cell("political_orientation", "trust_media",           -0.010,   0.608, 1757)   # kendall_tau_output.txt:261-263
      ),
      diag_n = c(
        life_satisfaction     = 1956,  # kendall_tau_output.txt:260
        political_orientation = 1856,  # kendall_tau_output.txt:263
        trust_media           = 1907   # kendall_tau_output.txt:266
      )
    )
  ),

  # ---- Test 3b (kendall_tau_output.txt:269): Income, Age, Life satisfaction -- by region
  test_3b = list(
    East = list(
      cells = list(
        np_cell("income",                "age",                    0.040,   0.227,  429),  # kendall_tau_output.txt:277-279
        np_cell("income",                "life_satisfaction",      0.338, "<.001",  410),  # kendall_tau_output.txt:277-279
        np_cell("age",                   "life_satisfaction",     -0.030,   0.380,  465)   # kendall_tau_output.txt:280-282
      ),
      diag_n = c(
        income                =  429,  # kendall_tau_output.txt:279
        age                   =  485,  # kendall_tau_output.txt:282
        life_satisfaction     =  465   # kendall_tau_output.txt:285
      )
    ),
    West = list(
      cells = list(
        np_cell("income",                "age",                   -0.006,   0.726, 1757),  # kendall_tau_output.txt:286-288
        np_cell("income",                "life_satisfaction",      0.357, "<.001", 1705),  # kendall_tau_output.txt:286-288
        np_cell("age",                   "life_satisfaction",     -0.015,   0.377, 1956)   # kendall_tau_output.txt:289-291
      ),
      diag_n = c(
        income                = 1757,  # kendall_tau_output.txt:288
        age                   = 2015,  # kendall_tau_output.txt:291
        life_satisfaction     = 1956   # kendall_tau_output.txt:294
      )
    )
  ),

  # ---- Test 3c (kendall_tau_output.txt:297): Trust variables -- by region
  test_3c = list(
    East = list(
      cells = list(
        np_cell("trust_government",      "trust_media",           -0.022,   0.570,  435),  # kendall_tau_output.txt:305-307
        np_cell("trust_government",      "trust_science",          0.003,   0.937,  444),  # kendall_tau_output.txt:305-307
        np_cell("trust_media",           "trust_science",          0.042,   0.284,  447)   # kendall_tau_output.txt:308-310
      ),
      diag_n = c(
        trust_government      =  460,  # kendall_tau_output.txt:307
        trust_media           =  460,  # kendall_tau_output.txt:310
        trust_science         =  469   # kendall_tau_output.txt:313
      )
    ),
    West = list(
      cells = list(
        np_cell("trust_government",      "trust_media",            0.013,   0.505, 1792),  # kendall_tau_output.txt:314-316
        np_cell("trust_government",      "trust_science",          0.027,   0.168, 1811),  # kendall_tau_output.txt:314-316
        np_cell("trust_media",           "trust_science",          0.006,   0.749, 1825)   # kendall_tau_output.txt:317-319
      ),
      diag_n = c(
        trust_government      = 1894,  # kendall_tau_output.txt:316
        trust_media           = 1907,  # kendall_tau_output.txt:319
        trust_science         = 1929   # kendall_tau_output.txt:322
      )
    )
  ),

  # ---- Test 3d (kendall_tau_output.txt:324): Income and Age -- by region
  test_3d = list(
    East = list(
      cells = list(
        np_cell("income",                "age",                    0.040,   0.227,  429)   # kendall_tau_output.txt:332-334
      ),
      diag_n = c(
        income                =  429,  # kendall_tau_output.txt:334
        age                   =  485   # kendall_tau_output.txt:337
      )
    ),
    West = list(
      cells = list(
        np_cell("income",                "age",                   -0.006,   0.726, 1757)   # kendall_tau_output.txt:338-340
      ),
      diag_n = c(
        income                = 1757,  # kendall_tau_output.txt:340
        age                   = 2015   # kendall_tau_output.txt:343
      )
    )
  ),

  # ---- Test 5a (kendall_tau_output.txt:453): Single pair correlation
  test_5a = list(
    cells = list(
      np_cell("life_satisfaction",     "political_orientation", -0.004,   0.832, 2228)   # kendall_tau_output.txt:461-463
    ),
    diag_n = c(
      life_satisfaction     = 2421,  # kendall_tau_output.txt:463
      political_orientation = 2299   # kendall_tau_output.txt:466
    )
  ),

  # ---- Test 5b (kendall_tau_output.txt:468): Listwise deletion
  test_5b_listwise = list(
    cells = list(
      np_cell("life_satisfaction",     "political_orientation",  0.000,   0.989, 2109),  # kendall_tau_output.txt:476-477, N :482
      np_cell("life_satisfaction",     "trust_media",            0.024,   0.173, 2109),  # kendall_tau_output.txt:476-477, N :482
      np_cell("political_orientation", "trust_media",            0.006,   0.745, 2109)   # kendall_tau_output.txt:478-479, N :482
    ),
    diag_n = c(
      life_satisfaction     = 2109,  # kendall_tau_output.txt:482
      political_orientation = 2109,  # kendall_tau_output.txt:482
      trust_media           = 2109   # kendall_tau_output.txt:482
    )
  ),

  # ---- Test 5c (kendall_tau_output.txt:484): One-tailed test
  test_5c_one_tailed = list(
    cells = list(
      np_cell("income",                "age",                    0.002,   0.433, 2186)   # kendall_tau_output.txt:492-494
    ),
    diag_n = c(
      income                = 2186,  # kendall_tau_output.txt:494
      age                   = 2500   # kendall_tau_output.txt:497
    )
  )
)


# =============================================================================
# COMPARISON HELPERS
# =============================================================================

# Asserts every cached cell of one SPSS matrix: tau, Sig. and pair N of the
# upper triangle, the diagonal N, and the variable order SPSS prints.
compare_kendall <- function(matrices, spss, scenario) {
  expect_identical(rownames(matrices$tau), names(spss$diag_n),
                   label = sprintf("[%s] variable order", scenario))
  for (cl in spss$cells) {
    lab <- sprintf("[%s | %s ~ %s]", scenario, cl$row, cl$col)
    assert_spss(matrices$tau[cl$row, cl$col], cl$coef,
                tier = "display", precision = 3,
                label = paste(lab, "tau"))
    assert_spss(matrices$p_values[cl$row, cl$col], cl$p,
                tier = "display", precision = 3, what = "p_value",
                label = paste(lab, "Sig"))
    assert_spss_count(matrices$n_obs[cl$row, cl$col], cl$n,
                      label = paste(lab, "N"))
  }
  for (var in names(spss$diag_n)) {
    assert_spss_count(matrices$n_obs[var, var], spss$diag_n[[var]],
                      label = sprintf("[%s | %s] diag N", scenario, var))
  }
}

# Grouped results: one matrix per region, in SPSS SPLIT FILE order.
compare_kendall_grouped <- function(r, spss, scenario) {
  regions <- as.character(r$group_keys$region)
  expect_identical(regions, names(spss),
                   label = sprintf("[%s] region order", scenario))
  for (i in seq_along(r$matrices)) {
    compare_kendall(r$matrices[[i]], spss[[regions[i]]],
                    sprintf("%s [%s]", scenario, regions[i]))
  }
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: Kendall 3-var unweighted ungrouped — matches SPSS", {
  r <- survey_data |>
    kendall_tau(life_satisfaction, political_orientation, trust_media)
  compare_kendall(r$matrices[[1]], spss_values$test_1a,
                  "1a: unweighted ungrouped")
})

test_that("Test 1b: Kendall income/age/life_satisfaction — matches SPSS", {
  r <- survey_data |>
    kendall_tau(income, age, life_satisfaction)
  compare_kendall(r$matrices[[1]], spss_values$test_1b, "1b")
})

test_that("Test 1c: Kendall trust variables — matches SPSS", {
  r <- survey_data |>
    kendall_tau(trust_government, trust_media, trust_science)
  compare_kendall(r$matrices[[1]], spss_values$test_1c, "1c")
})

test_that("Test 1d: Kendall 4x4 political_orientation with trust — matches SPSS", {
  r <- survey_data |>
    kendall_tau(political_orientation, trust_government, trust_media,
                trust_science)
  compare_kendall(r$matrices[[1]], spss_values$test_1d, "1d")
})

test_that("Test 1e: Kendall income/age — matches SPSS", {
  r <- survey_data |>
    kendall_tau(income, age)
  compare_kendall(r$matrices[[1]], spss_values$test_1e, "1e")
})

test_that("Test 1f: Kendall 5x5 comprehensive set — matches SPSS", {
  r <- survey_data |>
    kendall_tau(life_satisfaction, income, age, political_orientation,
                environmental_concern)
  compare_kendall(r$matrices[[1]], spss_values$test_1f, "1f")
})


# =============================================================================
# SCENARIO 2 — WEIGHTED / UNGROUPED (WEIGHT BY sampling_weight)
# =============================================================================

weighted_kendall <- function(data, ...) {
  expect_warning(r <- kendall_tau(data, ..., weights = sampling_weight),
                 "no effect")
  r
}

test_that("Tests 2a-2f: Kendall weighted ungrouped — matches SPSS", {
  compare_kendall(
    weighted_kendall(survey_data, life_satisfaction, political_orientation,
                      trust_media)$matrices[[1]],
    spss_values$test_1a, "2a: weighted")
  compare_kendall(
    weighted_kendall(survey_data, income, age, life_satisfaction)$matrices[[1]],
    spss_values$test_1b, "2b: weighted")
  compare_kendall(
    weighted_kendall(survey_data, trust_government, trust_media,
                      trust_science)$matrices[[1]],
    spss_values$test_1c, "2c: weighted")
  compare_kendall(
    weighted_kendall(survey_data, political_orientation, trust_government,
                      trust_media, trust_science)$matrices[[1]],
    spss_values$test_1d, "2d: weighted")
  compare_kendall(
    weighted_kendall(survey_data, income, age)$matrices[[1]],
    spss_values$test_1e, "2e: weighted")
  compare_kendall(
    weighted_kendall(survey_data, life_satisfaction, income, age,
                      political_orientation, environmental_concern)$matrices[[1]],
    spss_values$test_1f, "2f: weighted")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: Kendall unweighted grouped by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    kendall_tau(life_satisfaction, political_orientation, trust_media)
  compare_kendall_grouped(r, spss_values$test_3a, "3a: unweighted grouped")
})

test_that("Test 3b: Kendall income/age/life_satisfaction by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    kendall_tau(income, age, life_satisfaction)
  compare_kendall_grouped(r, spss_values$test_3b, "3b")
})

test_that("Test 3c: Kendall trust variables by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    kendall_tau(trust_government, trust_media, trust_science)
  compare_kendall_grouped(r, spss_values$test_3c, "3c")
})

test_that("Test 3d: Kendall income/age by region — matches SPSS", {
  r <- survey_data |>
    group_by(region) |>
    kendall_tau(income, age)
  compare_kendall_grouped(r, spss_values$test_3d, "3d")
})


# =============================================================================
# SCENARIO 4 — WEIGHTED / GROUPED by region
# =============================================================================

test_that("Tests 4a-4d: Kendall weighted grouped by region — matches SPSS", {
  d <- group_by(survey_data, region)
  compare_kendall_grouped(
    weighted_kendall(d, life_satisfaction, political_orientation, trust_media),
    spss_values$test_3a, "4a: weighted")
  compare_kendall_grouped(
    weighted_kendall(d, income, age, life_satisfaction),
    spss_values$test_3b, "4b: weighted")
  compare_kendall_grouped(
    weighted_kendall(d, trust_government, trust_media, trust_science),
    spss_values$test_3c, "4c: weighted")
  compare_kendall_grouped(
    weighted_kendall(d, income, age),
    spss_values$test_3d, "4d: weighted")
})


# =============================================================================
# EDGE CASES (Tests 5a-5c)
# =============================================================================

test_that("Test 5a: Kendall single pair (2x2) — matches SPSS", {
  r <- survey_data |>
    kendall_tau(life_satisfaction, political_orientation)
  compare_kendall(r$matrices[[1]], spss_values$test_5a, "5a: single pair")
})

test_that("Test 5b: Kendall listwise deletion — matches SPSS (Listwise N)", {
  # /MISSING=LISTWISE: SPSS prints no N rows, only "Listwise N = 2109",
  # which is the N of every cell (pairs and diagonal).
  r <- survey_data |>
    kendall_tau(life_satisfaction, political_orientation, trust_media,
                use = "listwise")
  compare_kendall(r$matrices[[1]], spss_values$test_5b_listwise,
                  "5b: listwise")
})

test_that("Test 5c: Kendall one-tailed — matches SPSS Sig. (1-tailed)", {
  # /PRINT=ONETAIL tests in the direction of the observed coefficient;
  # tau = .002 > 0, so the mariposa counterpart is alternative = "greater".
  r <- survey_data |>
    kendall_tau(income, age, alternative = "greater")
  compare_kendall(r$matrices[[1]], spss_values$test_5c_one_tailed,
                  "5c: one-tailed")
})


# =============================================================================
# SPSS 32 G4: NONPAR CORR /PRINT=KENDALL with heavy ties
# =============================================================================
# reference_gaps_output.txt:680-694: female (0/1), education (1-4) and
# trust_government (1-5), pairwise. Every off-diagonal tau-b, Sig.
# (2-tailed) and N, and the N of the diagonal.
test_that("SPSS 32 G4: Kendall's tau-b with heavily tied variables", {
  d <- survey_data
  d$female <- as.numeric(d$gender == "Female")
  d$education <- as.numeric(d$education)
  res <- kendall_tau(d, female, education, trust_government)
  r <- res$correlations
  # diagonal N (reference_gaps_output.txt:684, 689, 694)
  diag_n <- c(female = "2500", education = "2500", trust_government = "2354")
  for (v in names(diag_n)) {
    assert_spss_printed(res$n_obs[v, v], diag_n[[v]], paste("G4 N", v))
  }
  ref <- list(  # var1, var2, tau-b, Sig., N
    c("female", "education", "-.005", ".786", "2500"),              # reference_gaps_output.txt:680-684
    c("female", "trust_government", ".014", ".438", "2354"),        # reference_gaps_output.txt:680-684
    c("education", "trust_government", "-.003", ".858", "2354")     # reference_gaps_output.txt:685-689
  )
  for (s in ref) {
    row <- r[r$var1 == s[1] & r$var2 == s[2], ]
    expect_equal(nrow(row), 1L)
    lab <- sprintf("G4 %s x %s", s[1], s[2])
    assert_spss_printed(row$tau, s[3], paste(lab, "tau-b"))
    assert_spss_printed(row$p_value, s[4], paste(lab, "Sig."), what = "p_value")
    assert_spss_printed(row$n, s[5], paste(lab, "N"))
  }
})


# =============================================================================
# SPSS 32 S7: correlations under WEIGHT BY w_wide (weights_parity_output.txt)
# =============================================================================
# Every off-diagonal coefficient, Sig. (2-tailed) and N, and the N of the
# diagonal (pairwise deletion).
assert_cor32 <- function(res, coef_col, ref, diag_n, label) {
  r <- res$correlations
  for (s in ref) {
    row <- r[(r$var1 == s[1] & r$var2 == s[2]) | (r$var1 == s[2] & r$var2 == s[1]), ]
    expect_equal(nrow(row), 1L)
    lab <- sprintf("%s %s x %s", label, s[1], s[2])
    assert_spss_printed(row[[coef_col]], s[3], paste(lab, coef_col))
    assert_spss_printed(row$p_value, s[4], paste(lab, "Sig."), what = "p_value")
    assert_spss_printed(row$n, s[5], paste(lab, "N"))
  }
  for (v in names(diag_n)) {
    assert_spss_printed(res$n_obs[v, v], diag_n[[v]], paste(label, "N", v))
  }
}

test_that("SPSS 32 S7b: weighted Kendall's tau-b (rounded case weights)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  res <- suppressWarnings(kendall_tau(d, age, income, life_satisfaction, weights = w_wide))
  assert_cor32(res, "tau", list(
    c("age", "income", ".005", ".681", "3720"),                      # weights_parity_output.txt:2116-2120
    c("age", "life_satisfaction", "-.010", ".385", "4116"),          # weights_parity_output.txt:2116-2120
    c("income", "life_satisfaction", ".353", ".000", "3596")),       # weights_parity_output.txt:2121-2125
    c(age = "4250", income = "3720", life_satisfaction = "4116"),    # weights_parity_output.txt:2120, 2125, 2130
    "S7b Kendall")
})
