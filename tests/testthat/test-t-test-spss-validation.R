# =============================================================================
# t_test — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::t_test() against SPSS Statistics 32 T-TEST procedure.
# Reference syntax:  tests/spss_reference/syntax/t_test.sps
# Reference output:  tests/spss_reference/outputs/t_test_output.txt
#
# Charter reference: .claude/VALIDATION_CHARTER.md
#
# Scenario coverage (per Charter §8, all four scenarios required):
#   Scenario 1 — Unweighted / Ungrouped         (Tests 1a-d)
#   Scenario 2 — Weighted   / Ungrouped         (Tests 2a-d)
#   Scenario 3 — Unweighted / Grouped by region (Tests 3a-c)
#   Scenario 4 — Weighted   / Grouped by region (Tests 4a-c)
#
# Plus auxiliary scenarios from the SPSS reference:
#   Tests 5a-b — One-sample with non-zero mu (income, age)
#   Test  6    — Multiple variables at once
#   Tests 7a-b — Alternative confidence levels (90%, 99%)
#
# Asserted per SPSS row (Independent Samples Test: both the equal-variance
# and the Welch row; One-Sample Test and One-Sample Statistics):
#   t, df, one- and two-sided Sig., Mean Difference, Std. Error Difference,
#   CI bounds; N, Mean, SD, SE of the mean (One-Sample Statistics and the
#   Group Statistics of every two-sample test); the headline
#   columns of $results (Welch row by default); the one-sided p through
#   mariposa's own alternative = "less" / "greater" path.
#
# Tolerance tiers (Charter §4/§5):
#   N, unweighted integer df          — Spec (count) / Display(0)
#   t, Welch df, p                    — Display, 3 decimals (p: what = "p_value";
#                                       ".000" -> sentinel "<.001")
#   equal-variance df                 — Display(0): non-integer sum(w) - 2
#                                       when weighted (Charter §5.1)
#   Mean Difference, SE Difference,   — Display with the decimals SPSS printed,
#   CI bounds, Mean, SD, SE             cached per entry as `dp` (e.g. 3 for
#                                       the 1-5 scales, 5 for income/age)
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# =============================================================================
# SPSS REFERENCE VALUES (with citation comments per Charter §7)
# =============================================================================

# `dp` = the number of decimals SPSS printed for the Mean Difference,
# Std. Error Difference and CI columns (one-sample: per statistic).
spss_values <- list(

  # =========================================================================
  # SCENARIO 1: UNWEIGHTED / UNGROUPED
  # =========================================================================

  # ---- Test 1a: one-sample, life_satisfaction, mu = 3.0 -----------------
  test_1a_one_sample = list(
    dp = c(mean = 2L, sd = 3L, se = 3L, mean_diff = 3L, ci = 2L),  # decimals printed
    n           = 2421,        # t_test_output.txt:11
    mean        = 3.63,        # t_test_output.txt:11  (SPSS prints 2 decimals)
    sd          = 1.153,       # t_test_output.txt:11
    se          = 0.023,       # t_test_output.txt:11
    t_stat      = 26.809,      # t_test_output.txt:18
    df          = 2420,        # t_test_output.txt:18
    p_one_sided = "<.001",     # t_test_output.txt:18  (SPSS prints ".000")
    p_two_sided = "<.001",     # t_test_output.txt:18  (SPSS prints ".000")
    mean_diff   = 0.628,       # t_test_output.txt:18
    ci_lower    = 0.58,        # t_test_output.txt:18  (SPSS prints 2 decimals)
    ci_upper    = 0.67         # t_test_output.txt:18
  ),

  # ---- Test 1b: two-sample, life_satisfaction by gender -----------------
  test_1b_life_by_gender = list(
    dp = 3L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = -1.019,    # t_test_output.txt:36
      df          = 2419,      # t_test_output.txt:36
      p_one_sided = 0.154,     # t_test_output.txt:36
      p_two_sided = 0.308,     # t_test_output.txt:36
      mean_diff   = -0.048,    # t_test_output.txt:36
      se_diff     = 0.047,     # t_test_output.txt:36
      ci_lower    = -0.140,    # t_test_output.txt:36
      ci_upper    = 0.044      # t_test_output.txt:36
    ),
    welch = list(
      t_stat      = -1.018,    # t_test_output.txt:37
      df          = 2384.147,  # t_test_output.txt:37
      p_one_sided = 0.154,     # t_test_output.txt:37
      p_two_sided = 0.309,     # t_test_output.txt:37
      mean_diff   = -0.048,    # t_test_output.txt:37
      se_diff     = 0.047,     # t_test_output.txt:37
      ci_lower    = -0.140,    # t_test_output.txt:37
      ci_upper    = 0.044      # t_test_output.txt:37
    )
  ),

  # ---- Test 1c: two-sample, income by gender ----------------------------
  test_1c_income_by_gender = list(
    dp = 5L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = 0.690,     # t_test_output.txt:55
      df          = 2184,      # t_test_output.txt:55
      p_one_sided = 0.245,     # t_test_output.txt:55
      p_two_sided = 0.490,     # t_test_output.txt:55
      mean_diff   = 42.31961,  # t_test_output.txt:55  (5-decimal precision)
      se_diff     = 61.35430,  # t_test_output.txt:55
      ci_lower    = -77.99928, # t_test_output.txt:55
      ci_upper    = 162.63850  # t_test_output.txt:55
    ),
    welch = list(
      t_stat      = 0.690,     # t_test_output.txt:56
      df          = 2169.337,  # t_test_output.txt:56
      p_one_sided = 0.245,     # t_test_output.txt:56
      p_two_sided = 0.490,     # t_test_output.txt:56
      mean_diff   = 42.31961,  # t_test_output.txt:56
      se_diff     = 61.34398,  # t_test_output.txt:56
      ci_lower    = -77.97949, # t_test_output.txt:56
      ci_upper    = 162.61872  # t_test_output.txt:56
    )
  ),

  # ---- Test 1d: two-sample, age by gender -------------------------------
  test_1d_age_by_gender = list(
    dp = 5L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = -0.229,    # t_test_output.txt:74
      df          = 2498,      # t_test_output.txt:74
      p_one_sided = 0.409,     # t_test_output.txt:74
      p_two_sided = 0.819,     # t_test_output.txt:74
      mean_diff   = -0.15587,  # t_test_output.txt:74
      se_diff     = 0.67985,   # t_test_output.txt:74
      ci_lower    = -1.48900,  # t_test_output.txt:74
      ci_upper    = 1.17726    # t_test_output.txt:74
    ),
    welch = list(
      t_stat      = -0.229,    # t_test_output.txt:75
      df          = 2468.094,  # t_test_output.txt:75
      p_one_sided = 0.409,     # t_test_output.txt:75
      p_two_sided = 0.819,     # t_test_output.txt:75
      mean_diff   = -0.15587,  # t_test_output.txt:75
      se_diff     = 0.68047,   # t_test_output.txt:75
      ci_lower    = -1.49023,  # t_test_output.txt:75
      ci_upper    = 1.17849    # t_test_output.txt:75
    )
  ),

  # =========================================================================
  # SCENARIO 2: WEIGHTED / UNGROUPED
  # =========================================================================

  # ---- Test 2a: one-sample weighted, life_satisfaction, mu = 3.0 --------
  test_2a_one_sample_weighted = list(
    dp = c(mean = 2L, sd = 3L, se = 3L, mean_diff = 3L, ci = 2L),  # decimals printed
    n           = 2437,        # t_test_output.txt:87  (rounded sum of weights)
    mean        = 3.62,        # t_test_output.txt:87
    sd          = 1.152,       # t_test_output.txt:87
    se          = 0.023,       # t_test_output.txt:87
    t_stat      = 26.771,      # t_test_output.txt:94
    df          = 2436,        # t_test_output.txt:94
    p_one_sided = "<.001",     # t_test_output.txt:94
    p_two_sided = "<.001",     # t_test_output.txt:94
    mean_diff   = 0.625,       # t_test_output.txt:94
    ci_lower    = 0.58,        # t_test_output.txt:94
    ci_upper    = 0.67         # t_test_output.txt:94
  ),

  # ---- Test 2b: two-sample weighted, life_satisfaction by gender --------
  test_2b_life_by_gender_weighted = list(
    dp = 3L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = -1.070,    # t_test_output.txt:112
      df          = 2435,      # t_test_output.txt:112
      p_one_sided = 0.142,     # t_test_output.txt:112
      p_two_sided = 0.285,     # t_test_output.txt:112
      mean_diff   = -0.050,    # t_test_output.txt:112
      se_diff     = 0.047,     # t_test_output.txt:112
      ci_lower    = -0.142,    # t_test_output.txt:112
      ci_upper    = 0.042      # t_test_output.txt:112
    ),
    welch = list(
      t_stat      = -1.069,    # t_test_output.txt:113
      df          = 2391.291,  # t_test_output.txt:113
      p_one_sided = 0.143,     # t_test_output.txt:113
      p_two_sided = 0.285,     # t_test_output.txt:113
      mean_diff   = -0.050,    # t_test_output.txt:113
      se_diff     = 0.047,     # t_test_output.txt:113
      ci_lower    = -0.142,    # t_test_output.txt:113
      ci_upper    = 0.042      # t_test_output.txt:113
    )
  ),

  # ---- Test 2c: two-sample weighted, income by gender -------------------
  test_2c_income_by_gender_weighted = list(
    dp = 5L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = 0.751,     # t_test_output.txt:131
      df          = 2199,      # t_test_output.txt:131
      p_one_sided = 0.226,     # t_test_output.txt:131
      p_two_sided = 0.453,     # t_test_output.txt:131
      mean_diff   = 45.61972,  # t_test_output.txt:131
      se_diff     = 60.78060,  # t_test_output.txt:131
      ci_lower    = -73.57366, # t_test_output.txt:131
      ci_upper    = 164.81311  # t_test_output.txt:131
    ),
    welch = list(
      t_stat      = 0.751,     # t_test_output.txt:132
      df          = 2178.724,  # t_test_output.txt:132
      p_one_sided = 0.227,     # t_test_output.txt:132
      p_two_sided = 0.453,     # t_test_output.txt:132
      mean_diff   = 45.61972,  # t_test_output.txt:132
      se_diff     = 60.78235,  # t_test_output.txt:132
      ci_lower    = -73.57770, # t_test_output.txt:132
      ci_upper    = 164.81715  # t_test_output.txt:132
    )
  ),

  # ---- Test 2d: two-sample weighted, age by gender ----------------------
  test_2d_age_by_gender_weighted = list(
    dp = 5L,  # decimals printed: Mean/SE Difference, CI
    equal_var = list(
      t_stat      = 0.138,     # t_test_output.txt:150
      df          = 2514,      # t_test_output.txt:150
      p_one_sided = 0.445,     # t_test_output.txt:150
      p_two_sided = 0.890,     # t_test_output.txt:150
      mean_diff   = 0.09444,   # t_test_output.txt:150
      se_diff     = 0.68216,   # t_test_output.txt:150
      ci_lower    = -1.24322,  # t_test_output.txt:150
      ci_upper    = 1.43210    # t_test_output.txt:150
    ),
    welch = list(
      t_stat      = 0.138,     # t_test_output.txt:151
      df          = 2483.483,  # t_test_output.txt:151
      p_one_sided = 0.445,     # t_test_output.txt:151
      p_two_sided = 0.890,     # t_test_output.txt:151
      mean_diff   = 0.09444,   # t_test_output.txt:151
      se_diff     = 0.68251,   # t_test_output.txt:151
      ci_lower    = -1.24391,  # t_test_output.txt:151
      ci_upper    = 1.43279    # t_test_output.txt:151
    )
  ),

  # =========================================================================
  # SCENARIO 3: UNWEIGHTED / GROUPED by region
  # =========================================================================

  # ---- Test 3a: life_satisfaction by gender, grouped by region ----------
  test_3a_life_by_gender_grouped = list(
    East = list(
      dp = 3L,
      equal_var = list(
        t_stat      = 0.598,   # t_test_output.txt:173
        df          = 463,     # t_test_output.txt:173
        p_one_sided = 0.275,   # t_test_output.txt:173
        p_two_sided = 0.550,   # t_test_output.txt:173
        mean_diff   = 0.067,   # t_test_output.txt:173
        se_diff     = 0.112,   # t_test_output.txt:173
        ci_lower    = -0.153,  # t_test_output.txt:173
        ci_upper    = 0.287    # t_test_output.txt:173
      ),
      welch = list(
        t_stat      = 0.598,   # t_test_output.txt:174
        df          = 462.235, # t_test_output.txt:174
        p_one_sided = 0.275,   # t_test_output.txt:174
        p_two_sided = 0.550,   # t_test_output.txt:174
        mean_diff   = 0.067,   # t_test_output.txt:174
        se_diff     = 0.112,   # t_test_output.txt:174
        ci_lower    = -0.153,  # t_test_output.txt:174
        ci_upper    = 0.287    # t_test_output.txt:174
      )
    ),
    West = list(
      dp = 3L,
      equal_var = list(
        t_stat      = -1.453,  # t_test_output.txt:175
        df          = 1954,    # t_test_output.txt:175
        p_one_sided = 0.073,   # t_test_output.txt:175
        p_two_sided = 0.146,   # t_test_output.txt:175
        mean_diff   = -0.075,  # t_test_output.txt:175
        se_diff     = 0.052,   # t_test_output.txt:175
        ci_lower    = -0.176,  # t_test_output.txt:175
        ci_upper    = 0.026    # t_test_output.txt:175
      ),
      welch = list(
        t_stat      = -1.451,  # t_test_output.txt:176
        df          = 1916.526,# t_test_output.txt:176
        p_one_sided = 0.073,   # t_test_output.txt:176
        p_two_sided = 0.147,   # t_test_output.txt:176
        mean_diff   = -0.075,  # t_test_output.txt:176
        se_diff     = 0.052,   # t_test_output.txt:176
        ci_lower    = -0.176,  # t_test_output.txt:176
        ci_upper    = 0.026    # t_test_output.txt:176
      )
    )
  ),

  # ---- Test 3b: income by gender, grouped by region ---------------------
  test_3b_income_by_gender_grouped = list(
    East = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 1.426,        # t_test_output.txt:196
        df          = 427,          # t_test_output.txt:196
        p_one_sided = 0.077,        # t_test_output.txt:196
        p_two_sided = 0.155,        # t_test_output.txt:196
        mean_diff   = 190.84737,    # t_test_output.txt:196
        se_diff     = 133.83880,    # t_test_output.txt:196
        ci_lower    = -72.21751,    # t_test_output.txt:196
        ci_upper    = 453.91224     # t_test_output.txt:196
      ),
      welch = list(
        t_stat      = 1.420,        # t_test_output.txt:197
        df          = 412.750,      # t_test_output.txt:197
        p_one_sided = 0.078,        # t_test_output.txt:197
        p_two_sided = 0.156,        # t_test_output.txt:197
        mean_diff   = 190.84737,    # t_test_output.txt:197
        se_diff     = 134.38503,    # t_test_output.txt:197
        ci_lower    = -73.31706,    # t_test_output.txt:197
        ci_upper    = 455.01180     # t_test_output.txt:197
      )
    ),
    West = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 0.087,        # t_test_output.txt:198
        df          = 1755,         # t_test_output.txt:198
        p_one_sided = 0.465,        # t_test_output.txt:198
        p_two_sided = 0.930,        # t_test_output.txt:198
        mean_diff   = 6.03322,      # t_test_output.txt:198
        se_diff     = 68.99648,     # t_test_output.txt:198
        ci_lower    = -129.29072,   # t_test_output.txt:198
        ci_upper    = 141.35717     # t_test_output.txt:198
      ),
      welch = list(
        t_stat      = 0.088,        # t_test_output.txt:199
        df          = 1748.855,     # t_test_output.txt:199
        p_one_sided = 0.465,        # t_test_output.txt:199
        p_two_sided = 0.930,        # t_test_output.txt:199
        mean_diff   = 6.03322,      # t_test_output.txt:199
        se_diff     = 68.90101,     # t_test_output.txt:199
        ci_lower    = -129.10379,   # t_test_output.txt:199
        ci_upper    = 141.17024     # t_test_output.txt:199
      )
    )
  ),

  # ---- Test 3c: age by gender, grouped by region ------------------------
  test_3c_age_by_gender_grouped = list(
    East = list(
      dp = 5L,
      equal_var = list(
        t_stat      = -0.942,       # t_test_output.txt:219
        df          = 483,          # t_test_output.txt:219
        p_one_sided = 0.173,        # t_test_output.txt:219
        p_two_sided = 0.347,        # t_test_output.txt:219
        mean_diff   = -1.48995,     # t_test_output.txt:219
        se_diff     = 1.58249,      # t_test_output.txt:219
        ci_lower    = -4.59935,     # t_test_output.txt:219
        ci_upper    = 1.61946       # t_test_output.txt:219
      ),
      welch = list(
        t_stat      = -0.940,       # t_test_output.txt:220
        df          = 477.409,      # t_test_output.txt:220
        p_one_sided = 0.174,        # t_test_output.txt:220
        p_two_sided = 0.348,        # t_test_output.txt:220
        mean_diff   = -1.48995,     # t_test_output.txt:220
        se_diff     = 1.58458,      # t_test_output.txt:220
        ci_lower    = -4.60356,     # t_test_output.txt:220
        ci_upper    = 1.62367       # t_test_output.txt:220
      )
    ),
    West = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 0.193,        # t_test_output.txt:221
        df          = 2013,         # t_test_output.txt:221
        p_one_sided = 0.423,        # t_test_output.txt:221
        p_two_sided = 0.847,        # t_test_output.txt:221
        mean_diff   = 0.14522,      # t_test_output.txt:221
        se_diff     = 0.75219,      # t_test_output.txt:221
        ci_lower    = -1.32994,     # t_test_output.txt:221
        ci_upper    = 1.62037       # t_test_output.txt:221
      ),
      welch = list(
        t_stat      = 0.193,        # t_test_output.txt:222
        df          = 1988.415,     # t_test_output.txt:222
        p_one_sided = 0.424,        # t_test_output.txt:222
        p_two_sided = 0.847,        # t_test_output.txt:222
        mean_diff   = 0.14522,      # t_test_output.txt:222
        se_diff     = 0.75253,      # t_test_output.txt:222
        ci_lower    = -1.33061,     # t_test_output.txt:222
        ci_upper    = 1.62104       # t_test_output.txt:222
      )
    )
  ),

  # =========================================================================
  # SCENARIO 4: WEIGHTED / GROUPED by region
  # =========================================================================

  # ---- Test 4a: life_satisfaction by gender, weighted, grouped ----------
  test_4a_life_by_gender_weighted_grouped = list(
    East = list(
      dp = 3L,
      equal_var = list(
        t_stat      = 0.641,        # t_test_output.txt:244
        df          = 486,          # t_test_output.txt:244
        p_one_sided = 0.261,        # t_test_output.txt:244
        p_two_sided = 0.522,        # t_test_output.txt:244
        mean_diff   = 0.070,        # t_test_output.txt:244
        se_diff     = 0.109,        # t_test_output.txt:244
        ci_lower    = -0.144,       # t_test_output.txt:244
        ci_upper    = 0.284         # t_test_output.txt:244
      ),
      welch = list(
        t_stat      = 0.641,        # t_test_output.txt:245
        df          = 484.658,      # t_test_output.txt:245
        p_one_sided = 0.261,        # t_test_output.txt:245
        p_two_sided = 0.522,        # t_test_output.txt:245
        mean_diff   = 0.070,        # t_test_output.txt:245
        se_diff     = 0.109,        # t_test_output.txt:245
        ci_lower    = -0.144,       # t_test_output.txt:245
        ci_upper    = 0.284         # t_test_output.txt:245
      )
    ),
    West = list(
      dp = 3L,
      equal_var = list(
        t_stat      = -1.550,       # t_test_output.txt:246
        df          = 1947,         # t_test_output.txt:246
        p_one_sided = 0.061,        # t_test_output.txt:246
        p_two_sided = 0.121,        # t_test_output.txt:246
        mean_diff   = -0.080,       # t_test_output.txt:246
        se_diff     = 0.052,        # t_test_output.txt:246
        ci_lower    = -0.182,       # t_test_output.txt:246
        ci_upper    = 0.021         # t_test_output.txt:246
      ),
      welch = list(
        t_stat      = -1.548,       # t_test_output.txt:247
        df          = 1901.144,     # t_test_output.txt:247
        p_one_sided = 0.061,        # t_test_output.txt:247
        p_two_sided = 0.122,        # t_test_output.txt:247
        mean_diff   = -0.080,       # t_test_output.txt:247
        se_diff     = 0.052,        # t_test_output.txt:247
        ci_lower    = -0.182,       # t_test_output.txt:247
        ci_upper    = 0.021         # t_test_output.txt:247
      )
    )
  ),

  # ---- Test 4b: income by gender, weighted, grouped by region -----------
  test_4b_income_by_gender_weighted_grouped = list(
    East = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 1.681,        # t_test_output.txt:267
        df          = 447,          # t_test_output.txt:267
        p_one_sided = 0.047,        # t_test_output.txt:267
        p_two_sided = 0.093,        # t_test_output.txt:267
        mean_diff   = 219.82616,    # t_test_output.txt:267
        se_diff     = 130.76218,    # t_test_output.txt:267
        ci_lower    = -37.15804,    # t_test_output.txt:267
        ci_upper    = 476.81037     # t_test_output.txt:267
      ),
      welch = list(
        t_stat      = 1.674,        # t_test_output.txt:268
        df          = 431.197,      # t_test_output.txt:268
        p_one_sided = 0.047,        # t_test_output.txt:268
        p_two_sided = 0.095,        # t_test_output.txt:268
        mean_diff   = 219.82616,    # t_test_output.txt:268
        se_diff     = 131.30194,    # t_test_output.txt:268
        ci_lower    = -38.24528,    # t_test_output.txt:268
        ci_upper    = 477.89761     # t_test_output.txt:268
      )
    ),
    West = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 0.009,        # t_test_output.txt:269
        df          = 1749,         # t_test_output.txt:269
        p_one_sided = 0.496,        # t_test_output.txt:269
        p_two_sided = 0.993,        # t_test_output.txt:269
        mean_diff   = 0.64379,      # t_test_output.txt:269
        se_diff     = 68.61062,     # t_test_output.txt:269
        ci_lower    = -133.92366,   # t_test_output.txt:269
        ci_upper    = 135.21124     # t_test_output.txt:269
      ),
      welch = list(
        t_stat      = 0.009,        # t_test_output.txt:270
        df          = 1740.190,     # t_test_output.txt:270
        p_one_sided = 0.496,        # t_test_output.txt:270
        p_two_sided = 0.993,        # t_test_output.txt:270
        mean_diff   = 0.64379,      # t_test_output.txt:270
        se_diff     = 68.49794,     # t_test_output.txt:270
        ci_lower    = -133.70315,   # t_test_output.txt:270
        ci_upper    = 134.99072     # t_test_output.txt:270
      )
    )
  ),

  # ---- Test 4c: age by gender, weighted, grouped by region --------------
  test_4c_age_by_gender_weighted_grouped = list(
    East = list(
      dp = 5L,
      equal_var = list(
        t_stat      = -0.669,       # t_test_output.txt:290
        df          = 507,          # t_test_output.txt:290
        p_one_sided = 0.252,        # t_test_output.txt:290
        p_two_sided = 0.503,        # t_test_output.txt:290
        mean_diff   = -1.04503,     # t_test_output.txt:290
        se_diff     = 1.56092,      # t_test_output.txt:290
        ci_lower    = -4.11170,     # t_test_output.txt:290
        ci_upper    = 2.02163       # t_test_output.txt:290
      ),
      welch = list(
        t_stat      = -0.669,       # t_test_output.txt:291
        df          = 502.251,      # t_test_output.txt:291
        p_one_sided = 0.252,        # t_test_output.txt:291
        p_two_sided = 0.504,        # t_test_output.txt:291
        mean_diff   = -1.04503,     # t_test_output.txt:291
        se_diff     = 1.56272,      # t_test_output.txt:291
        ci_lower    = -4.11530,     # t_test_output.txt:291
        ci_upper    = 2.02524       # t_test_output.txt:291
      )
    ),
    West = list(
      dp = 5L,
      equal_var = list(
        t_stat      = 0.462,        # t_test_output.txt:292
        df          = 2005,         # t_test_output.txt:292
        p_one_sided = 0.322,        # t_test_output.txt:292
        p_two_sided = 0.644,        # t_test_output.txt:292
        mean_diff   = 0.34999,      # t_test_output.txt:292
        se_diff     = 0.75709,      # t_test_output.txt:292
        ci_lower    = -1.13478,     # t_test_output.txt:292
        ci_upper    = 1.83475       # t_test_output.txt:292
      ),
      welch = list(
        t_stat      = 0.462,        # t_test_output.txt:293
        df          = 1978.869,     # t_test_output.txt:293
        p_one_sided = 0.322,        # t_test_output.txt:293
        p_two_sided = 0.644,        # t_test_output.txt:293
        mean_diff   = 0.34999,      # t_test_output.txt:293
        se_diff     = 0.75702,      # t_test_output.txt:293
        ci_lower    = -1.13466,     # t_test_output.txt:293
        ci_upper    = 1.83463       # t_test_output.txt:293
      )
    )
  ),

  # =========================================================================
  # AUXILIARY SCENARIOS
  # =========================================================================

  # ---- Test 5a: one-sample, income, mu = 5000 ---------------------------
  test_5a_income_one_sample = list(
    dp = c(mean = 4L, sd = 5L, se = 5L, mean_diff = 5L, ci = 4L),  # decimals printed
    n           = 2186,                # t_test_output.txt:305
    mean        = 3753.9341,           # t_test_output.txt:305
    sd          = 1432.80161,          # t_test_output.txt:305
    se          = 30.64510,            # t_test_output.txt:305
    t_stat      = -40.661,             # t_test_output.txt:312
    df          = 2185,                # t_test_output.txt:312
    p_one_sided = "<.001",             # t_test_output.txt:312
    p_two_sided = "<.001",             # t_test_output.txt:312
    mean_diff   = -1246.06587,         # t_test_output.txt:312
    ci_lower    = -1306.1624,          # t_test_output.txt:312
    ci_upper    = -1185.9693           # t_test_output.txt:312
  ),

  # ---- Test 5b: one-sample, age, mu = 45 --------------------------------
  test_5b_age_one_sample = list(
    dp = c(mean = 4L, sd = 5L, se = 5L, mean_diff = 5L, ci = 4L),  # decimals printed
    n           = 2500,                # t_test_output.txt:322
    mean        = 50.5496,             # t_test_output.txt:322
    sd          = 16.97602,            # t_test_output.txt:322
    se          = 0.33952,             # t_test_output.txt:322
    t_stat      = 16.345,              # t_test_output.txt:329
    df          = 2499,                # t_test_output.txt:329
    p_one_sided = "<.001",             # t_test_output.txt:329
    p_two_sided = "<.001",             # t_test_output.txt:329
    mean_diff   = 5.54960,             # t_test_output.txt:329
    ci_lower    = 4.8838,              # t_test_output.txt:329
    ci_upper    = 6.2154               # t_test_output.txt:329
  ),

  # ---- Test 6: multiple variables at once -------------------------------
  # Only the additional rows (trust_government / trust_media / trust_science).
  # The life_satisfaction / income / age rows duplicate Tests 1b-d.
  test_6_multi_var_trust = list(
    trust_government = list(
      dp = 3L,
      equal_var = list(
        t_stat      = -0.673,           # t_test_output.txt:363
        df          = 2352,             # t_test_output.txt:363
        p_one_sided = 0.250,            # t_test_output.txt:363
        p_two_sided = 0.501,            # t_test_output.txt:363
        mean_diff   = -0.032,           # t_test_output.txt:363
        se_diff     = 0.048,            # t_test_output.txt:363
        ci_lower    = -0.126,           # t_test_output.txt:363
        ci_upper    = 0.062             # t_test_output.txt:363
      ),
      welch = list(
        t_stat      = -0.672,           # t_test_output.txt:364
        df          = 2313.961,         # t_test_output.txt:364
        p_one_sided = 0.251,            # t_test_output.txt:364
        p_two_sided = 0.501,            # t_test_output.txt:364
        mean_diff   = -0.032,           # t_test_output.txt:364
        se_diff     = 0.048,            # t_test_output.txt:364
        ci_lower    = -0.127,           # t_test_output.txt:364
        ci_upper    = 0.062             # t_test_output.txt:364
      )
    ),
    trust_media = list(
      dp = 3L,
      equal_var = list(
        t_stat      = -2.172,           # t_test_output.txt:365
        df          = 2365,             # t_test_output.txt:365
        p_one_sided = 0.015,            # t_test_output.txt:365
        p_two_sided = 0.030,            # t_test_output.txt:365
        mean_diff   = -0.104,           # t_test_output.txt:365
        se_diff     = 0.048,            # t_test_output.txt:365
        ci_lower    = -0.198,           # t_test_output.txt:365
        ci_upper    = -0.010            # t_test_output.txt:365
      ),
      welch = list(
        t_stat      = -2.172,           # t_test_output.txt:366
        df          = 2342.242,         # t_test_output.txt:366
        p_one_sided = 0.015,            # t_test_output.txt:366
        p_two_sided = 0.030,            # t_test_output.txt:366
        mean_diff   = -0.104,           # t_test_output.txt:366
        se_diff     = 0.048,            # t_test_output.txt:366
        ci_lower    = -0.198,           # t_test_output.txt:366
        ci_upper    = -0.010            # t_test_output.txt:366
      )
    ),
    trust_science = list(
      dp = 3L,
      equal_var = list(
        t_stat      = -1.490,           # t_test_output.txt:367
        df          = 2396,             # t_test_output.txt:367
        p_one_sided = 0.068,            # t_test_output.txt:367
        p_two_sided = 0.136,            # t_test_output.txt:367
        mean_diff   = -0.063,           # t_test_output.txt:367
        se_diff     = 0.042,            # t_test_output.txt:367
        ci_lower    = -0.145,           # t_test_output.txt:367
        ci_upper    = 0.020             # t_test_output.txt:367
      ),
      welch = list(
        t_stat      = -1.487,           # t_test_output.txt:368
        df          = 2350.552,         # t_test_output.txt:368
        p_one_sided = 0.069,            # t_test_output.txt:368
        p_two_sided = 0.137,            # t_test_output.txt:368
        mean_diff   = -0.063,           # t_test_output.txt:368
        se_diff     = 0.042,            # t_test_output.txt:368
        ci_lower    = -0.145,           # t_test_output.txt:368
        ci_upper    = 0.020             # t_test_output.txt:368
      )
    )
  ),

  # ---- Test 7a: alternative 90% CI --------------------------------------
  # t/df/p/mean_diff/se_diff are those of Test 1b; only the CI differs.
  test_7a_life_by_gender_90ci = list(
    dp = 3L,
    equal_var = list(
      t_stat      = -1.019,           # t_test_output.txt:386
      df          = 2419,             # t_test_output.txt:386
      p_one_sided = 0.154,            # t_test_output.txt:386
      p_two_sided = 0.308,            # t_test_output.txt:386
      mean_diff   = -0.048,           # t_test_output.txt:386
      se_diff     = 0.047,            # t_test_output.txt:386
      ci_lower    = -0.125,           # t_test_output.txt:386
      ci_upper    = 0.029             # t_test_output.txt:386
    ),
    welch = list(
      t_stat      = -1.018,           # t_test_output.txt:387
      df          = 2384.147,         # t_test_output.txt:387
      p_one_sided = 0.154,            # t_test_output.txt:387
      p_two_sided = 0.309,            # t_test_output.txt:387
      mean_diff   = -0.048,           # t_test_output.txt:387
      se_diff     = 0.047,            # t_test_output.txt:387
      ci_lower    = -0.125,           # t_test_output.txt:387
      ci_upper    = 0.029             # t_test_output.txt:387
    )
  ),

  # ---- Test 7b: alternative 99% CI --------------------------------------
  test_7b_life_by_gender_99ci = list(
    dp = 3L,
    equal_var = list(
      t_stat      = -1.019,           # t_test_output.txt:405
      df          = 2419,             # t_test_output.txt:405
      p_one_sided = 0.154,            # t_test_output.txt:405
      p_two_sided = 0.308,            # t_test_output.txt:405
      mean_diff   = -0.048,           # t_test_output.txt:405
      se_diff     = 0.047,            # t_test_output.txt:405
      ci_lower    = -0.169,           # t_test_output.txt:405
      ci_upper    = 0.073             # t_test_output.txt:405
    ),
    welch = list(
      t_stat      = -1.018,           # t_test_output.txt:406
      df          = 2384.147,         # t_test_output.txt:406
      p_one_sided = 0.154,            # t_test_output.txt:406
      p_two_sided = 0.309,            # t_test_output.txt:406
      mean_diff   = -0.048,           # t_test_output.txt:406
      se_diff     = 0.047,            # t_test_output.txt:406
      ci_lower    = -0.169,           # t_test_output.txt:406
      ci_upper    = 0.073             # t_test_output.txt:406
    )
  )
)


# =============================================================================
# COMPARISON HELPERS
# =============================================================================
# Per Charter §8: each helper internally calls assert_spss() for every
# numerical comparison. No tolerance literals, no NA-as-match defaulting.
#
# Each test passes a `run(alternative)` closure that calls t_test(); the
# helpers call it once two-sided and once with the one-sided alternative in
# the direction of the SPSS t ("less" for t < 0, "greater" otherwise), so the
# SPSS "One-Sided p" is compared with mariposa's own one-sided test.
# =============================================================================

# One-sided alternative in the direction of the observed (SPSS) t
one_sided_alternative <- function(t_spss) if (t_spss < 0) "less" else "greater"

# Row selector for grouped / multi-variable results (exactly one row)
row_where <- function(...) {
  crit <- list(...)
  function(res) {
    sel <- rep(TRUE, nrow(res))
    for (k in names(crit)) sel <- sel & as.character(res[[k]]) == crit[[k]]
    if (sum(sel) != 1L) {
      stop(sprintf("row_where(): expected exactly 1 row for %s; got %d",
                   paste(names(crit), crit, sep = "=", collapse = ", "),
                   sum(sel)), call. = FALSE)
    }
    res[sel, , drop = FALSE]
  }
}
first_row <- function(res) res[1, , drop = FALSE]


#' Compare a one-sample t-test against SPSS One-Sample Statistics / Test
#'
#' mariposa's one-sample $results row: t_stat, df, p_value, mean_diff
#' (observed mean - mu, as SPSS), conf_int_lower/upper (CI of the
#' difference, as SPSS), n1; group_stats: means, sd, se (SPSS "One-Sample
#' Statistics"). `spss$dp` holds the decimals SPSS printed for mean, sd,
#' se, mean_diff and the CI.
compare_one_sample <- function(run, spss, scenario) {
  r  <- run()$results[1, ]
  dp <- spss$dp

  assert_spss(r$t_stat, spss$t_stat, tier = "display", precision = 3,
              label = sprintf("[%s] t-statistic", scenario))
  # df = sum(w) - 1 is non-integer when weighted; SPSS prints an integer.
  assert_spss(r$df, spss$df, tier = "display", precision = 0,
              label = sprintf("[%s] df", scenario))
  assert_spss(r$p_value, spss$p_two_sided, tier = "display", precision = 3,
              what = "p_value", label = sprintf("[%s] two-sided p", scenario))

  alt <- one_sided_alternative(spss$t_stat)
  r1 <- run(alt)$results[1, ]
  assert_spss(r1$p_value, spss$p_one_sided, tier = "display", precision = 3,
              what = "p_value",
              label = sprintf("[%s] one-sided p (alternative = \"%s\")", scenario, alt))

  assert_spss(r$mean_diff, spss$mean_diff, tier = "display",
              precision = dp[["mean_diff"]],
              label = sprintf("[%s] Mean Difference", scenario))
  assert_spss(r$conf_int_lower, spss$ci_lower, tier = "display",
              precision = dp[["ci"]], label = sprintf("[%s] CI lower", scenario))
  assert_spss(r$conf_int_upper, spss$ci_upper, tier = "display",
              precision = dp[["ci"]], label = sprintf("[%s] CI upper", scenario))

  # N: exact for unweighted, the rounded sum of weights when weighted
  assert_spss_count(r$n1, spss$n, label = sprintf("[%s] N", scenario))

  # One-Sample Statistics
  st <- r$group_stats[[1]]
  assert_spss_count(st$n, spss$n, label = sprintf("[%s] Statistics N", scenario))
  assert_spss(st$means, spss$mean, tier = "display", precision = dp[["mean"]],
              label = sprintf("[%s] Mean", scenario))
  assert_spss(st$sd, spss$sd, tier = "display", precision = dp[["sd"]],
              label = sprintf("[%s] Std. Deviation", scenario))
  assert_spss(st$se, spss$se, tier = "display", precision = dp[["se"]],
              label = sprintf("[%s] Std. Error Mean", scenario))

  invisible(NULL)
}


#' Compare both rows of an SPSS Independent Samples Test
#'
#' mariposa keeps both rows: $equal_var_result (Student) and
#' $unequal_var_result (Welch) hold htest objects (statistic, parameter,
#' p.value, estimate, stderr, conf.int). The headline $results columns
#' report the Welch row (var.equal = FALSE by default). `spss$dp` holds the
#' decimals SPSS printed for Mean Difference, Std. Error Difference and CI.
#'
#' @param run    function(alternative = "two.sided") returning a t_test result
#' @param spss   spss_values entry with $dp, $equal_var and $welch
#' @param select picks the result row (grouped / multi-variable results)
compare_two_sample <- function(run, spss, scenario, select = first_row) {
  r  <- select(run()$results)
  dp <- spss$dp

  rows <- list(equal_var = r$equal_var_result[[1]],
               welch     = r$unequal_var_result[[1]])
  for (branch in names(rows)) {
    o <- rows[[branch]]
    s <- spss[[branch]]
    lab <- sprintf("[%s, %s]", scenario,
                   if (branch == "welch") "Welch" else "equal-var")
    if (is.null(o)) {
      stop(sprintf("%s R-side result row is NULL", lab), call. = FALSE)
    }

    assert_spss(as.numeric(o$statistic), s$t_stat, tier = "display",
                precision = 3, label = paste(lab, "t"))
    # Welch df: SPSS prints 3 decimals. Equal-variance df = sw1 + sw2 - 2
    # (non-integer when weighted; SPSS prints an integer).
    assert_spss(as.numeric(o$parameter), s$df, tier = "display",
                precision = if (branch == "welch") 3L else 0L,
                label = paste(lab, "df"))
    assert_spss(as.numeric(o$p.value), s$p_two_sided, tier = "display",
                precision = 3, what = "p_value", label = paste(lab, "two-sided p"))
    assert_spss(as.numeric(o$estimate[1] - o$estimate[2]), s$mean_diff,
                tier = "display", precision = dp,
                label = paste(lab, "Mean Difference"))
    assert_spss(as.numeric(o$stderr), s$se_diff, tier = "display",
                precision = dp, label = paste(lab, "Std. Error Difference"))
    assert_spss(as.numeric(o$conf.int[1]), s$ci_lower, tier = "display",
                precision = dp, label = paste(lab, "CI lower"))
    assert_spss(as.numeric(o$conf.int[2]), s$ci_upper, tier = "display",
                precision = dp, label = paste(lab, "CI upper"))
  }

  # ---- Headline columns of $results: the Welch row ---------------------
  w <- spss$welch
  lab <- sprintf("[%s, $results]", scenario)
  assert_spss(r$t_stat, w$t_stat, tier = "display", precision = 3,
              label = paste(lab, "t_stat"))
  assert_spss(r$df, w$df, tier = "display", precision = 3,
              label = paste(lab, "df"))
  assert_spss(r$p_value, w$p_two_sided, tier = "display", precision = 3,
              what = "p_value", label = paste(lab, "p_value"))
  assert_spss(r$mean_diff, w$mean_diff, tier = "display", precision = dp,
              label = paste(lab, "mean_diff"))
  assert_spss(r$conf_int_lower, w$ci_lower, tier = "display", precision = dp,
              label = paste(lab, "conf_int_lower"))
  assert_spss(r$conf_int_upper, w$ci_upper, tier = "display", precision = dp,
              label = paste(lab, "conf_int_upper"))

  # ---- One-sided p through alternative = "less" / "greater" ------------
  alt <- one_sided_alternative(spss$equal_var$t_stat)
  ro <- select(run(alt)$results)
  lab <- sprintf("[%s] one-sided p (alternative = \"%s\")", scenario, alt)
  assert_spss(as.numeric(ro$equal_var_result[[1]]$p.value),
              spss$equal_var$p_one_sided, tier = "display", precision = 3,
              what = "p_value", label = paste(lab, "equal-var"))
  assert_spss(as.numeric(ro$unequal_var_result[[1]]$p.value),
              spss$welch$p_one_sided, tier = "display", precision = 3,
              what = "p_value", label = paste(lab, "Welch"))
  assert_spss(ro$p_value, spss$welch$p_one_sided, tier = "display",
              precision = 3, what = "p_value", label = paste(lab, "$results"))

  # ---- Total N ---------------------------------------------------------
  # SPSS's equal-variance df is sw1 + sw2 - 2 (unrounded sum of weights),
  # printed as an integer; mariposa's n1/n2 are rounded per group, so the
  # total is recovered from the df instead.
  assert_spss(as.numeric(rows$equal_var$parameter) + 2, spss$equal_var$df + 2,
              tier = "display", precision = 0,
              label = sprintf("[%s] total N (via df+2)", scenario))

  invisible(NULL)
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: one-sample, life_satisfaction, mu = 3.0", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, mu = 3.0, alternative = alternative)
  }
  compare_one_sample(run, spss_values$test_1a_one_sample,
                     "1a: one-sample life_sat mu=3")
})

test_that("Test 1b: two-sample, life_satisfaction by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, group = gender,
           alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_1b_life_by_gender,
                     "1b: life_sat by gender")
})

test_that("Test 1c: two-sample, income by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, income, group = gender, alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_1c_income_by_gender,
                     "1c: income by gender")
})

test_that("Test 1d: two-sample, age by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, age, group = gender, alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_1d_age_by_gender,
                     "1d: age by gender")
})


# =============================================================================
# SCENARIO 2 — WEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 2a: one-sample weighted, life_satisfaction, mu = 3.0", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, mu = 3.0, weights = sampling_weight,
           alternative = alternative)
  }
  compare_one_sample(run, spss_values$test_2a_one_sample_weighted,
                     "2a: weighted one-sample life_sat mu=3")
})

test_that("Test 2b: two-sample weighted, life_satisfaction by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, group = gender,
           weights = sampling_weight, alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_2b_life_by_gender_weighted,
                     "2b: weighted life_sat by gender")
})

test_that("Test 2c: two-sample weighted, income by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, income, group = gender, weights = sampling_weight,
           alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_2c_income_by_gender_weighted,
                     "2c: weighted income by gender")
})

test_that("Test 2d: two-sample weighted, age by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, age, group = gender, weights = sampling_weight,
           alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_2d_age_by_gender_weighted,
                     "2d: weighted age by gender")
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: life_satisfaction by gender, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(life_satisfaction, group = gender, alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run, spss_values$test_3a_life_by_gender_grouped[[rg]],
                       sprintf("3a: life_sat by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})

test_that("Test 3b: income by gender, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(income, group = gender, alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run, spss_values$test_3b_income_by_gender_grouped[[rg]],
                       sprintf("3b: income by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})

test_that("Test 3c: age by gender, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(age, group = gender, alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run, spss_values$test_3c_age_by_gender_grouped[[rg]],
                       sprintf("3c: age by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})


# =============================================================================
# SCENARIO 4 — WEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 4a: life_satisfaction by gender, weighted, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(life_satisfaction, group = gender, weights = sampling_weight,
             alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run,
                       spss_values$test_4a_life_by_gender_weighted_grouped[[rg]],
                       sprintf("4a: weighted life_sat by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})

test_that("Test 4b: income by gender, weighted, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(income, group = gender, weights = sampling_weight,
             alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run,
                       spss_values$test_4b_income_by_gender_weighted_grouped[[rg]],
                       sprintf("4b: weighted income by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})

test_that("Test 4c: age by gender, weighted, grouped by region", {
  run <- function(alternative = "two.sided") {
    survey_data |>
      group_by(region) |>
      t_test(age, group = gender, weights = sampling_weight,
             alternative = alternative)
  }
  for (rg in c("East", "West")) {
    compare_two_sample(run,
                       spss_values$test_4c_age_by_gender_weighted_grouped[[rg]],
                       sprintf("4c: weighted age by gender [%s]", rg),
                       select = row_where(region = rg))
  }
})


# =============================================================================
# AUXILIARY SCENARIOS
# =============================================================================

test_that("Test 5a: one-sample, income, mu = 5000", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, income, mu = 5000, alternative = alternative)
  }
  compare_one_sample(run, spss_values$test_5a_income_one_sample,
                     "5a: one-sample income mu=5000")
})

test_that("Test 5b: one-sample, age, mu = 45", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, age, mu = 45, alternative = alternative)
  }
  compare_one_sample(run, spss_values$test_5b_age_one_sample,
                     "5b: one-sample age mu=45")
})

test_that("Test 6: multiple variables simultaneously", {
  # SPSS Test 6 runs t-tests on six DVs at once. The life_satisfaction /
  # income / age rows (t_test_output.txt:357-362) print exactly the values
  # of Tests 1b-1d and are compared with those entries; the trust_* rows
  # have their own entries.
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, income, age,
           trust_government, trust_media, trust_science,
           group = gender, alternative = alternative)
  }
  result <- run()
  # SPSS order of the rows
  expect_identical(result$results$Variable,
                   c("life_satisfaction", "income", "age",
                     "trust_government", "trust_media", "trust_science"))

  entries <- c(spss_values[c("test_1b_life_by_gender",
                             "test_1c_income_by_gender",
                             "test_1d_age_by_gender")],
               spss_values$test_6_multi_var_trust)
  names(entries) <- c("life_satisfaction", "income", "age",
                      names(spss_values$test_6_multi_var_trust))
  for (v in names(entries)) {
    compare_two_sample(run, entries[[v]], sprintf("6: %s by gender", v),
                       select = row_where(Variable = v))
  }
})

test_that("Test 7a: alternative CI level 90%, life_satisfaction by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, group = gender, conf.level = 0.90,
           alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_7a_life_by_gender_90ci,
                     "7a: life_sat by gender, 90% CI")
})

test_that("Test 7b: alternative CI level 99%, life_satisfaction by gender", {
  run <- function(alternative = "two.sided") {
    t_test(survey_data, life_satisfaction, group = gender, conf.level = 0.99,
           alternative = alternative)
  }
  compare_two_sample(run, spss_values$test_7b_life_by_gender_99ci,
                     "7b: life_sat by gender, 99% CI")
})


# =============================================================================
# EDGE CASES
# =============================================================================
# Per Charter §8: edge cases must produce value assertions, not just
# expect_no_error(). When SPSS has documented behavior, compare. When R-only,
# snapshot. When the behavior is purely structural (e.g., NA propagation),
# assert the specific structural property, not just absence-of-error.
# =============================================================================

test_that("Edge case: missing values reduce N exactly by the number of NAs", {
  test_data <- survey_data
  # Introduce exactly 10 NAs in life_satisfaction (above any pre-existing NAs)
  na_indices <- which(!is.na(test_data$life_satisfaction))[1:10]
  test_data$life_satisfaction[na_indices] <- NA

  baseline <- survey_data |> t_test(life_satisfaction, group = gender)
  reduced  <- test_data  |> t_test(life_satisfaction, group = gender)

  baseline_n <- baseline$results$n1[1] + baseline$results$n2[1]
  reduced_n  <- reduced$results$n1[1]  + reduced$results$n2[1]

  # Exactly 10 more NA cases should be excluded.
  assert_spss_count(reduced_n, baseline_n - 10L,
                    label = "missing-value edge case — N reduction")
})

test_that("Edge case: tidyselect helper selects three trust_* variables", {
  result <- survey_data |>
    t_test(starts_with("trust_"), group = gender)

  expect_equal(nrow(result$results), 3L)
  expect_setequal(result$results$Variable,
                  c("trust_government", "trust_media", "trust_science"))
})


# =============================================================================
# Effect sizes — SPSS 32 T-TEST /ES DISPLAY(TRUE)
# =============================================================================
# References: reference_gaps_output.txt S9b (unweighted, life_satisfaction
# and income by gender), audit_checks_output.txt X12 (integer weights
# wi = 1 + MOD(id, 3)). SPSS prints a standardizer (the denominator) and a
# point estimate for each effect size: Cohen's d (pooled SD), Hedges'
# correction (pooled SD / J, J = exact gamma-function factor) and Glass's
# delta (SD of the second, i.e. control, group). The standardizers are
# recovered as mean difference / effect size. SPSS's confidence intervals
# for the effect sizes are not computed by t_test() and not asserted.
# =============================================================================

# Per variable: standardizer d | g | delta, point estimate d | g | delta
effect_size_ref <- list(
  # reference_gaps_output.txt:156-163
  S9b_life_satisfaction = list(std = c(1.153, 1.153, 1.142), dec = 3,
                               est = c(-0.041, -0.041, -0.042)),
  S9b_income = list(std = c(1432.97352, 1433.46585, 1435.65121), dec = 5,
                    est = c(0.030, 0.030, 0.029)),
  # audit_checks_output.txt:903-909
  X12_life_satisfaction = list(std = c(1.159, 1.159, 1.152), dec = 3,
                               est = c(-0.022, -0.022, -0.022))
)

assert_effect_sizes <- function(row, ref, case) {
  es <- c(row$cohens_d, row$hedges_g, row$glass_delta)
  nm <- c("Cohen's d", "Hedges' correction", "Glass's delta")
  for (j in 1:3) {
    assert_spss(row$mean_diff / es[j], ref$std[j], tier = "display",
                precision = ref$dec, label = sprintf("%s %s standardizer", case, nm[j]))
    assert_spss(es[j], ref$est[j], tier = "display", precision = 3,
                label = sprintf("%s %s point estimate", case, nm[j]))
  }
}

test_that("S9b: Cohen's d, Hedges' correction and Glass's delta match SPSS 32", {
  r <- t_test(survey_data, life_satisfaction, income, group = gender)$results
  assert_effect_sizes(r[r$Variable == "life_satisfaction", ],
                      effect_size_ref$S9b_life_satisfaction, "S9b life_satisfaction")
  assert_effect_sizes(r[r$Variable == "income", ],
                      effect_size_ref$S9b_income, "S9b income")
})

test_that("X12: weighted effect sizes match SPSS 32 (frequency weights)", {
  d <- survey_data
  d$wi <- 1 + d$id %% 3
  r <- t_test(d, life_satisfaction, group = gender, weights = wi)$results
  assert_effect_sizes(r, effect_size_ref$X12_life_satisfaction,
                      "X12 life_satisfaction")
})

test_that("Hedges' correction uses the exact gamma-function factor", {
  # small samples, where the approximation 1 - 3/(4m - 1) differs visibly
  d <- data.frame(y = c(1, 3, 4, 2, 6, 5, 7, 9), g = rep(c("a", "b"), each = 4))
  r <- t_test(d, y, group = g)$results
  m <- 6
  J <- gamma(m / 2) / (sqrt(m / 2) * gamma((m - 1) / 2))
  expect_equal(r$hedges_g, r$cohens_d * J, tolerance = 1e-12)
  # Glass's delta: SD of the second group
  expect_equal(r$glass_delta, r$mean_diff / sd(d$y[d$g == "b"]), tolerance = 1e-12)
})

# =============================================================================
# GROUP STATISTICS (SPSS Statistics 32 prints them for every two-sample run)
# =============================================================================
# N, Mean, Std. Deviation and Std. Error Mean per gender, for every
# independent-samples test in t_test_output.txt (Tests 1b-1d, 2b-2d, 3a-3c,
# 4a-4c, 6, 7a-7b; 7a/7b repeat 1b with other CI levels). `dp` = decimals
# SPSS printed for mean, sd, se. Weighted N is the sum of weights, which
# SPSS prints rounded: Display precision 0 (Charter §5).
spss_group_stats <- list(
  `1b` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
         n = 1149, mean = 3.60, sd = 1.165, se = 0.034  # t_test_output.txt:28
    ),
    list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
         n = 1272, mean = 3.65, sd = 1.142, se = 0.032  # t_test_output.txt:29
    )
  )),
  `1c` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "income", group = "Male", dp = c(4, 5, 5),
         n = 1046, mean = 3776.0038, sd = 1430.04925, se = 44.21658  # t_test_output.txt:47
    ),
    list(variable = "income", group = "Female", dp = c(4, 5, 5),
         n = 1140, mean = 3733.6842, sd = 1435.65121, se = 42.52032  # t_test_output.txt:48
    )
  )),
  `1d` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "age", group = "Male", dp = c(4, 5, 5),
         n = 1194, mean = 50.4682, sd = 17.15931, se = 0.49659  # t_test_output.txt:66
    ),
    list(variable = "age", group = "Female", dp = c(4, 5, 5),
         n = 1306, mean = 50.6240, sd = 16.81293, se = 0.46523  # t_test_output.txt:67
    )
  )),
  `2b` = list(weighted = TRUE, grouped = FALSE, rows = list(
    list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
         n = 1149, mean = 3.60, sd = 1.165, se = 0.034  # t_test_output.txt:104
    ),
    list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
         n = 1287, mean = 3.65, sd = 1.141, se = 0.032  # t_test_output.txt:105
    )
  )),
  `2c` = list(weighted = TRUE, grouped = FALSE, rows = list(
    list(variable = "income", group = "Male", dp = c(4, 5, 5),
         n = 1048, mean = 3766.9992, sd = 1424.55589, se = 44.00713  # t_test_output.txt:123
    ),
    list(variable = "income", group = "Female", dp = c(4, 5, 5),
         n = 1153, mean = 3721.3795, sd = 1423.69881, se = 41.92691  # t_test_output.txt:124
    )
  )),
  `2d` = list(weighted = TRUE, grouped = FALSE, rows = list(
    list(variable = "age", group = "Male", dp = c(4, 5, 5),
         n = 1195, mean = 50.5640, sd = 17.17726, se = 0.49698  # t_test_output.txt:142
    ),
    list(variable = "age", group = "Female", dp = c(4, 5, 5),
         n = 1321, mean = 50.4696, sd = 17.00529, se = 0.46780  # t_test_output.txt:143
    )
  )),
  `3a` = list(weighted = FALSE, grouped = TRUE, rows = list(
    list(variable = "life_satisfaction", region = "East", group = "Male", dp = c(2, 3, 3),
         n = 228, mean = 3.65, sd = 1.209, se = 0.080  # t_test_output.txt:163
    ),
    list(variable = "life_satisfaction", region = "East", group = "Female", dp = c(2, 3, 3),
         n = 237, mean = 3.59, sd = 1.206, se = 0.078  # t_test_output.txt:164
    ),
    list(variable = "life_satisfaction", region = "West", group = "Male", dp = c(2, 3, 3),
         n = 921, mean = 3.59, sd = 1.154, se = 0.038  # t_test_output.txt:165
    ),
    list(variable = "life_satisfaction", region = "West", group = "Female", dp = c(2, 3, 3),
         n = 1035, mean = 3.67, sd = 1.127, se = 0.035  # t_test_output.txt:166
    )
  )),
  `3b` = list(weighted = FALSE, grouped = TRUE, rows = list(
    list(variable = "income", region = "East", group = "Male", dp = c(4, 5, 5),
         n = 207, mean = 3851.2077, sd = 1466.48182, se = 101.92753  # t_test_output.txt:186
    ),
    list(variable = "income", region = "East", group = "Female", dp = c(4, 5, 5),
         n = 222, mean = 3660.3604, sd = 1304.90056, se = 87.57919  # t_test_output.txt:187
    ),
    list(variable = "income", region = "West", group = "Male", dp = c(4, 5, 5),
         n = 839, mean = 3757.4493, sd = 1421.19607, se = 49.06514  # t_test_output.txt:188
    ),
    list(variable = "income", region = "West", group = "Female", dp = c(4, 5, 5),
         n = 918, mean = 3751.4161, sd = 1465.63438, se = 48.37314  # t_test_output.txt:189
    )
  )),
  `3c` = list(weighted = FALSE, grouped = TRUE, rows = list(
    list(variable = "age", region = "East", group = "Male", dp = c(4, 5, 5),
         n = 238, mean = 51.1092, sd = 18.04322, se = 1.16957  # t_test_output.txt:209
    ),
    list(variable = "age", region = "East", group = "Female", dp = c(4, 5, 5),
         n = 247, mean = 52.5992, sd = 16.80245, se = 1.06911  # t_test_output.txt:210
    ),
    list(variable = "age", region = "West", group = "Male", dp = c(4, 5, 5),
         n = 956, mean = 50.3086, sd = 16.93814, se = 0.54782  # t_test_output.txt:211
    ),
    list(variable = "age", region = "West", group = "Female", dp = c(4, 5, 5),
         n = 1059, mean = 50.1634, sd = 16.78989, se = 0.51594  # t_test_output.txt:212
    )
  )),
  `4a` = list(weighted = TRUE, grouped = TRUE, rows = list(
    list(variable = "life_satisfaction", region = "East", group = "Male", dp = c(2, 3, 3),
         n = 239, mean = 3.66, sd = 1.209, se = 0.078  # t_test_output.txt:234
    ),
    list(variable = "life_satisfaction", region = "East", group = "Female", dp = c(2, 3, 3),
         n = 249, mean = 3.59, sd = 1.199, se = 0.076  # t_test_output.txt:235
    ),
    list(variable = "life_satisfaction", region = "West", group = "Male", dp = c(2, 3, 3),
         n = 911, mean = 3.58, sd = 1.153, se = 0.038  # t_test_output.txt:236
    ),
    list(variable = "life_satisfaction", region = "West", group = "Female", dp = c(2, 3, 3),
         n = 1038, mean = 3.66, sd = 1.126, se = 0.035  # t_test_output.txt:237
    )
  )),
  `4b` = list(weighted = TRUE, grouped = TRUE, rows = list(
    list(variable = "income", region = "East", group = "Male", dp = c(4, 5, 5),
         n = 218, mean = 3873.9939, sd = 1477.87865, se = 100.13886  # t_test_output.txt:257
    ),
    list(variable = "income", region = "East", group = "Female", dp = c(4, 5, 5),
         n = 232, mean = 3654.1677, sd = 1292.68317, se = 84.92590  # t_test_output.txt:258
    ),
    list(variable = "income", region = "West", group = "Male", dp = c(4, 5, 5),
         n = 830, mean = 3738.9244, sd = 1409.80091, se = 48.93266  # t_test_output.txt:259
    ),
    list(variable = "income", region = "West", group = "Female", dp = c(4, 5, 5),
         n = 921, mean = 3738.2806, sd = 1454.95708, se = 47.93289  # t_test_output.txt:260
    )
  )),
  `4c` = list(weighted = TRUE, grouped = TRUE, rows = list(
    list(variable = "age", region = "East", group = "Male", dp = c(4, 5, 5),
         n = 249, mean = 51.7449, sd = 18.11707, se = 1.14707  # t_test_output.txt:280
    ),
    list(variable = "age", region = "East", group = "Female", dp = c(4, 5, 5),
         n = 260, mean = 52.7899, sd = 17.09863, se = 1.06128  # t_test_output.txt:281
    ),
    list(variable = "age", region = "West", group = "Male", dp = c(4, 5, 5),
         n = 945, mean = 50.2523, sd = 16.91676, se = 0.55025  # t_test_output.txt:282
    ),
    list(variable = "age", region = "West", group = "Female", dp = c(4, 5, 5),
         n = 1062, mean = 49.9024, sd = 16.94217, se = 0.51991  # t_test_output.txt:283
    )
  )),
  `6` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
         n = 1149, mean = 3.60, sd = 1.165, se = 0.034  # t_test_output.txt:339
    ),
    list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
         n = 1272, mean = 3.65, sd = 1.142, se = 0.032  # t_test_output.txt:340
    ),
    list(variable = "income", group = "Male", dp = c(4, 5, 5),
         n = 1046, mean = 3776.0038, sd = 1430.04925, se = 44.21658  # t_test_output.txt:341
    ),
    list(variable = "income", group = "Female", dp = c(4, 5, 5),
         n = 1140, mean = 3733.6842, sd = 1435.65121, se = 42.52032  # t_test_output.txt:342
    ),
    list(variable = "age", group = "Male", dp = c(4, 5, 5),
         n = 1194, mean = 50.4682, sd = 17.15931, se = 0.49659  # t_test_output.txt:343
    ),
    list(variable = "age", group = "Female", dp = c(4, 5, 5),
         n = 1306, mean = 50.6240, sd = 16.81293, se = 0.46523  # t_test_output.txt:344
    ),
    list(variable = "trust_government", group = "Male", dp = c(2, 3, 3),
         n = 1123, mean = 2.60, sd = 1.185, se = 0.035  # t_test_output.txt:345
    ),
    list(variable = "trust_government", group = "Female", dp = c(2, 3, 3),
         n = 1231, mean = 2.64, sd = 1.143, se = 0.033  # t_test_output.txt:346
    ),
    list(variable = "trust_media", group = "Male", dp = c(2, 3, 3),
         n = 1129, mean = 2.40, sd = 1.166, se = 0.035  # t_test_output.txt:347
    ),
    list(variable = "trust_media", group = "Female", dp = c(2, 3, 3),
         n = 1238, mean = 2.50, sd = 1.159, se = 0.033  # t_test_output.txt:348
    ),
    list(variable = "trust_science", group = "Male", dp = c(2, 3, 3),
         n = 1142, mean = 3.61, sd = 1.051, se = 0.031  # t_test_output.txt:349
    ),
    list(variable = "trust_science", group = "Female", dp = c(2, 3, 3),
         n = 1256, mean = 3.67, sd = 1.006, se = 0.028  # t_test_output.txt:350
    )
  )),
  `7a` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
         n = 1149, mean = 3.60, sd = 1.165, se = 0.034  # t_test_output.txt:378
    ),
    list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
         n = 1272, mean = 3.65, sd = 1.142, se = 0.032  # t_test_output.txt:379
    )
  )),
  `7b` = list(weighted = FALSE, grouped = FALSE, rows = list(
    list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
         n = 1149, mean = 3.60, sd = 1.165, se = 0.034  # t_test_output.txt:397
    ),
    list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
         n = 1272, mean = 3.65, sd = 1.142, se = 0.032  # t_test_output.txt:398
    )
  ))
)

assert_group_stats_row <- function(res, ref, weighted, label) {
  gs <- res$group_stats[[1]]
  st <- if (identical(gs$group1$name, ref$group)) gs$group1 else gs$group2
  expect_identical(st$name, ref$group, label = sprintf("%s group name", label))
  if (weighted) {
    assert_spss(st$n, ref$n, tier = "display", precision = 0,
                label = sprintf("%s N", label))
  } else {
    assert_spss_count(st$n, ref$n, label = sprintf("%s N", label))
  }
  assert_spss(st$mean, ref$mean, tier = "display", precision = ref$dp[1],
              label = sprintf("%s Mean", label))
  assert_spss(st$sd, ref$sd, tier = "display", precision = ref$dp[2],
              label = sprintf("%s Std. Deviation", label))
  assert_spss(st$se, ref$se, tier = "display", precision = ref$dp[3],
              label = sprintf("%s Std. Error Mean", label))
}

test_that("Group Statistics of every two-sample test match SPSS", {
  for (id in names(spss_group_stats)) {
    sc <- spss_group_stats[[id]]
    vars <- unique(vapply(sc$rows, `[[`, "", "variable"))
    d <- if (sc$grouped) group_by(survey_data, region) else survey_data
    r <- if (sc$weighted) {
      t_test(d, dplyr::all_of(vars), group = gender, weights = sampling_weight)
    } else {
      t_test(d, dplyr::all_of(vars), group = gender)
    }
    res <- r$results
    for (ref in sc$rows) {
      keep <- res$Variable == ref$variable
      if (!is.null(ref$region)) keep <- keep & as.character(res$region) == ref$region
      expect_equal(sum(keep), 1L, label = sprintf("[%s] %s result rows", id, ref$variable))
      assert_group_stats_row(res[keep, , drop = FALSE], ref, sc$weighted,
                             sprintf("[%s] %s %s%s", id, ref$variable, ref$group,
                                     if (is.null(ref$region)) "" else paste0(" ", ref$region)))
    }
  }
})


# =============================================================================
# SPSS 32 T-TEST runs of 2026-12-25 — the other tables
# =============================================================================
# Group Statistics, both rows of the Independent Samples Test (through
# compare_two_sample(), incl. the one-sided p) and Levene's F and Sig. of
# the Homogeneity of Variance Test. The effect sizes are asserted above;
# their confidence intervals are not computed by t_test().
spss_t32 <- list(
  S9b = list(
    weights = NULL,
    group_stats = list(
      list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
           n = 1149, mean = 3.60, sd = 1.165, se = 0.034),       # reference_gaps_output.txt:110
      list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
           n = 1272, mean = 3.65, sd = 1.142, se = 0.032),       # reference_gaps_output.txt:112
      list(variable = "income", group = "Male", dp = c(4, 5, 5),
           n = 1046, mean = 3776.0038, sd = 1430.04925, se = 44.21658),  # reference_gaps_output.txt:113
      list(variable = "income", group = "Female", dp = c(4, 5, 5),
           n = 1140, mean = 3733.6842, sd = 1435.65121, se = 42.52032)   # reference_gaps_output.txt:114
    ),
    tests = list(
      life_satisfaction = list(
        dp = 3L,
        # reference_gaps_output.txt:124
        equal_var = list(t_stat = -1.019, df = 2419, p_one_sided = 0.154,
                         p_two_sided = 0.308, mean_diff = -0.048, se_diff = 0.047,
                         ci_lower = -0.140, ci_upper = 0.044),
        # reference_gaps_output.txt:128
        welch = list(t_stat = -1.018, df = 2384.147, p_one_sided = 0.154,
                     p_two_sided = 0.309, mean_diff = -0.048, se_diff = 0.047,
                     ci_lower = -0.140, ci_upper = 0.044)
      ),
      income = list(
        dp = 5L,
        # reference_gaps_output.txt:132-133
        equal_var = list(t_stat = 0.690, df = 2184, p_one_sided = 0.245,
                         p_two_sided = 0.490, mean_diff = 42.31961,
                         se_diff = 61.35430, ci_lower = -77.99928,
                         ci_upper = 162.63850),
        # reference_gaps_output.txt:136-137
        welch = list(t_stat = 0.690, df = 2169.337, p_one_sided = 0.245,
                     p_two_sided = 0.490, mean_diff = 42.31961,
                     se_diff = 61.34398, ci_lower = -77.97949,
                     ci_upper = 162.61872)
      )
    ),
    # Levene F, Sig.: reference_gaps_output.txt:146, 149
    levene = list(life_satisfaction = c("1.277", ".258"),
                  income = c(".057", ".811"))
  ),
  # T-TEST under WEIGHT BY wi = 1 + MOD(id, 3)
  X12 = list(
    weights = "wi",
    group_stats = list(
      list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
           n = 2275, mean = 3.62, sd = 1.166, se = 0.024),       # audit_checks_output.txt:868
      list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
           n = 2559, mean = 3.64, sd = 1.152, se = 0.023)        # audit_checks_output.txt:869
    ),
    tests = list(
      life_satisfaction = list(
        dp = 3L,
        # audit_checks_output.txt:881
        equal_var = list(t_stat = -0.755, df = 4832, p_one_sided = 0.225,
                         p_two_sided = 0.450, mean_diff = -0.025, se_diff = 0.033,
                         ci_lower = -0.091, ci_upper = 0.040),
        # audit_checks_output.txt:885
        welch = list(t_stat = -0.754, df = 4752.170, p_one_sided = 0.225,
                     p_two_sided = 0.451, mean_diff = -0.025, se_diff = 0.033,
                     ci_lower = -0.091, ci_upper = 0.040)
      )
    ),
    levene = list(life_satisfaction = c("1.086", ".298"))   # audit_checks_output.txt:895
  ),
  # T-TEST under WEIGHT BY w_wide = 0.35 + MOD(id, 10) * 0.30
  S4b = list(
    weights = "w_wide",
    group_stats = list(
      list(variable = "life_satisfaction", group = "Male", dp = c(2, 3, 3),
           n = 1967, mean = 3.61, sd = 1.160, se = 0.026),       # weights_parity_output.txt:1034
      list(variable = "life_satisfaction", group = "Female", dp = c(2, 3, 3),
           n = 2147, mean = 3.64, sd = 1.151, se = 0.025)        # weights_parity_output.txt:1035
    ),
    tests = list(
      life_satisfaction = list(
        dp = 3L,
        # weights_parity_output.txt:1047
        equal_var = list(t_stat = -0.797, df = 4112, p_one_sided = 0.213,
                         p_two_sided = 0.426, mean_diff = -0.029, se_diff = 0.036,
                         ci_lower = -0.099, ci_upper = 0.042),
        # weights_parity_output.txt:1051
        welch = list(t_stat = -0.796, df = 4074.388, p_one_sided = 0.213,
                     p_two_sided = 0.426, mean_diff = -0.029, se_diff = 0.036,
                     ci_lower = -0.099, ci_upper = 0.042)
      )
    ),
    levene = list(life_satisfaction = c("1.163", ".281"))   # weights_parity_output.txt:1061
  )
)

t32_data <- function() {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  d$wi <- 1 + d$id %% 3
  d
}

assert_t32 <- function(id) {
  s <- spss_t32[[id]]
  d <- t32_data()
  weighted <- !is.null(s$weights)
  for (v in names(s$tests)) {
    run <- function(alternative = "two.sided") {
      args <- list(d, as.name(v), group = quote(gender), alternative = alternative)
      if (weighted) args$weights <- as.name(s$weights)
      do.call(t_test, args)
    }
    compare_two_sample(run, s$tests[[v]], sprintf("%s %s", id, v))
    res <- run()
    for (ref in s$group_stats) {
      if (ref$variable != v) next
      assert_group_stats_row(res$results, ref, weighted,
                             sprintf("[%s] %s %s", id, v, ref$group))
    }
    lv <- levene_test(res)$results
    assert_spss_printed(lv$F_statistic, s$levene[[v]][1], sprintf("[%s] %s Levene F", id, v))
    assert_spss_printed(lv$p_value, s$levene[[v]][2], sprintf("[%s] %s Levene Sig.", id, v),
                        what = "p_value")
  }
}

test_that("SPSS 32 S9b: group statistics, t-tests and Levene, unweighted", {
  assert_t32("S9b")
})

test_that("SPSS 32 X12: group statistics, t-tests and Levene, integer weights", {
  assert_t32("X12")
})

test_that("SPSS 32 S4b: group statistics, t-tests and Levene under WEIGHT BY w_wide", {
  assert_t32("S4b")
})
