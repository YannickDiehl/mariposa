# =============================================================================
# oneway_anova — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::oneway_anova() against SPSS Statistics 32 ONEWAY procedure.
# Reference syntax:  tests/spss_reference/syntax/oneway_anova_test.sps
# Reference output:  tests/spss_reference/outputs/oneway_anova_output.txt
#
# Charter reference: .claude/VALIDATION_CHARTER.md
#
# Scenario coverage (per Charter §8) — every section of the reference output:
#   Scenario 1 — Unweighted / Ungrouped         (Tests 1a-c: life_sat / income / age by
#                education; 1d: three trust variables at once; 1e/1f: life_sat /
#                income by employment, 5 groups)
#   Scenario 2 — Weighted   / Ungrouped         (Tests 2a-f, as 1a-f)
#   Scenario 3 — Unweighted / Grouped by region (Tests 3a-c by education, 3d by employment)
#   Scenario 4 — Weighted   / Grouped by region (Tests 4a-d, as 3a-d)
#
# Plus auxiliary scenarios:
#   Test  5a     — the ONEWAY of the /POSTHOC=TUKEY run (Descriptives + ANOVA;
#                  its Multiple Comparisons table: test-tukey-test-spss-validation.R)
#   Tests 6a, 6b — alternative CI levels (90%, 99%)
#   Test  7      — multiple variables at once
#
# Not asserted: the Descriptives "Total" rows and Minimum/Maximum columns and
# the Brown-Forsythe rows (mariposa does not compute them).
#
# Tolerance tier assignments (per Charter §5):
#   N (unweighted)            — Spec (count, exact integer)
#   N (weighted, displayed)   — Display(0), tol ±0.5
#   Mean                      — Display(2) for 1-5 scales, Display(4) for income/age
#   SD                        — Display(3) for 1-5 scales, Display(5) for income/age
#   SE                        — Display(3) for 1-5 scales, Display(5) for income/age
#   CI bounds                 — Display(2) for 1-5 scales, Display(4) for income/age
#   ANOVA SS                  — Display(3)
#   ANOVA MS                  — Display(3)
#   F-statistic               — Display(3)
#   p-value                   — Display(3) p_value (one unit), sentinel "<.001"
#   df_between                — Spec (integer)
#   df_within (unweighted)    — Spec (integer, n - k)
#   df_within (weighted)      — Spec (integer, floor(sum(w)) - k as SPSS ONEWAY)
#   Welch F, df2              — Display(3)
#
# History (R/oneway_anova.R): the weighted df_within was once round(sum(w)) - k
# (same pattern as the t_test bug); it is floor(sum(w)) - k like SPSS ONEWAY.
# The weighted descriptives SE uses sum(w) (SPSS), asserted in Tests 2/4.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# =============================================================================
# SPSS REFERENCE VALUES (with citation comments per Charter §7)
# =============================================================================

spss_values <- list(

  # =========================================================================
  # SCENARIO 1: UNWEIGHTED / UNGROUPED
  # =========================================================================

  # ---- Test 1a: life_satisfaction by education --------------------------
  test_1a_life_by_education = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 809,  mean = 3.20, sd = 1.243, se = 0.044, ci_lower = 3.12, ci_upper = 3.29),   # oneway_anova_output.txt:13
      "Intermediate Secondary" = list(n = 618,  mean = 3.70, sd = 1.112, se = 0.045, ci_lower = 3.61, ci_upper = 3.79),   # oneway_anova_output.txt:14
      "Academic Secondary"     = list(n = 607,  mean = 3.85, sd = 0.998, se = 0.041, ci_lower = 3.77, ci_upper = 3.93),   # oneway_anova_output.txt:15
      "University"             = list(n = 387,  mean = 4.05, sd = 0.957, se = 0.049, ci_lower = 3.95, ci_upper = 4.14)    # oneway_anova_output.txt:16
    ),
    anova = list(
      ss_between = 247.347,    # oneway_anova_output.txt:23
      df_between = 3,          # oneway_anova_output.txt:23
      ms_between = 82.449,     # oneway_anova_output.txt:23
      f_stat     = 67.096,     # oneway_anova_output.txt:23
      p_value    = "<.001",    # oneway_anova_output.txt:23  (SPSS prints ".000")
      ss_within  = 2970.080,   # oneway_anova_output.txt:24
      df_within  = 2417,       # oneway_anova_output.txt:24
      ms_within  = 1.229,      # oneway_anova_output.txt:24
      ss_total   = 3217.428,   # oneway_anova_output.txt:25
      df_total   = 2420        # oneway_anova_output.txt:25
    ),
    welch = list(
      f_stat = 64.489,         # oneway_anova_output.txt:32
      df1    = 3,              # oneway_anova_output.txt:32
      df2    = 1229.456,       # oneway_anova_output.txt:32
      p      = "<.001"         # oneway_anova_output.txt:32
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),

  # ---- Test 1b: income by education -------------------------------------
  test_1b_income_by_education = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 735, mean = 2759.0476, sd = 786.56752,  se = 29.01298, ci_lower = 2702.0893, ci_upper = 2816.0059),   # oneway_anova_output.txt:47
      "Intermediate Secondary" = list(n = 548, mean = 3592.5182, sd = 995.63887,  se = 42.53158, ci_lower = 3508.9730, ci_upper = 3676.0635),   # oneway_anova_output.txt:48
      "Academic Secondary"     = list(n = 548, mean = 4224.0876, sd = 1178.63526, se = 50.34880, ci_lower = 4125.1869, ci_upper = 4322.9883),   # oneway_anova_output.txt:49
      "University"             = list(n = 355, mean = 5337.1831, sd = 1660.95846, se = 88.15452, ci_lower = 5163.8107, ci_upper = 5510.5555)    # oneway_anova_output.txt:50
    ),
    anova = list(
      ss_between = 1752783281.470,  # oneway_anova_output.txt:57
      df_between = 3,                # oneway_anova_output.txt:57
      ms_between = 584261093.824,    # oneway_anova_output.txt:57
      f_stat     = 466.494,          # oneway_anova_output.txt:57
      p_value    = "<.001",          # oneway_anova_output.txt:57
      ss_within  = 2732847885.046,   # oneway_anova_output.txt:58
      df_within  = 2182,             # oneway_anova_output.txt:58
      ms_within  = 1252450.910,      # oneway_anova_output.txt:58
      ss_total   = 4485631166.515,   # oneway_anova_output.txt:59
      df_total   = 2185              # oneway_anova_output.txt:59
    ),
    welch = list(
      f_stat = 418.250,    # oneway_anova_output.txt:66
      df1    = 3,          # oneway_anova_output.txt:66
      df2    = 978.181,    # oneway_anova_output.txt:66
      p      = "<.001"     # oneway_anova_output.txt:66
    ),
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),

  # ---- Test 1c: age by education ----------------------------------------
  test_1c_age_by_education = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 841, mean = 50.1165, sd = 16.86658, se = 0.58161, ci_lower = 48.9750, ci_upper = 51.2581),   # oneway_anova_output.txt:81
      "Intermediate Secondary" = list(n = 629, mean = 51.1924, sd = 17.23894, se = 0.68736, ci_lower = 49.8426, ci_upper = 52.5422),   # oneway_anova_output.txt:82
      "Academic Secondary"     = list(n = 631, mean = 51.2266, sd = 17.04358, se = 0.67849, ci_lower = 49.8942, ci_upper = 52.5590),   # oneway_anova_output.txt:83
      "University"             = list(n = 399, mean = 49.3784, sd = 16.64904, se = 0.83349, ci_lower = 47.7398, ci_upper = 51.0170)    # oneway_anova_output.txt:84
    ),
    anova = list(
      ss_between = 1254.099,     # oneway_anova_output.txt:91
      df_between = 3,             # oneway_anova_output.txt:91
      ms_between = 418.033,       # oneway_anova_output.txt:91
      f_stat     = 1.451,         # oneway_anova_output.txt:91
      p_value    = 0.226,         # oneway_anova_output.txt:91
      ss_within  = 718920.751,    # oneway_anova_output.txt:92
      df_within  = 2496,          # oneway_anova_output.txt:92
      ms_within  = 288.029,       # oneway_anova_output.txt:92
      ss_total   = 720174.850,    # oneway_anova_output.txt:93
      df_total   = 2499           # oneway_anova_output.txt:93
    ),
    welch = list(
      f_stat = 1.464,     # oneway_anova_output.txt:100
      df1    = 3,         # oneway_anova_output.txt:100
      df2    = 1228.520,  # oneway_anova_output.txt:100
      p      = 0.223      # oneway_anova_output.txt:100
    ),
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),

  # =========================================================================
  # SCENARIO 2: WEIGHTED / UNGROUPED
  # =========================================================================

  # ---- Test 2a: life_satisfaction by education, weighted ----------------
  test_2a_life_by_education_weighted = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 816, mean = 3.21, sd = 1.243, se = 0.044, ci_lower = 3.12, ci_upper = 3.29),   # oneway_anova_output.txt:238
      "Intermediate Secondary" = list(n = 630, mean = 3.70, sd = 1.110, se = 0.044, ci_lower = 3.61, ci_upper = 3.78),   # oneway_anova_output.txt:239
      "Academic Secondary"     = list(n = 618, mean = 3.85, sd = 0.997, se = 0.040, ci_lower = 3.77, ci_upper = 3.93),   # oneway_anova_output.txt:240
      "University"             = list(n = 373, mean = 4.04, sd = 0.962, se = 0.050, ci_lower = 3.94, ci_upper = 4.14)    # oneway_anova_output.txt:241
    ),
    anova = list(
      ss_between = 241.130,    # oneway_anova_output.txt:248
      df_between = 3,           # oneway_anova_output.txt:248
      ms_between = 80.377,      # oneway_anova_output.txt:248
      f_stat     = 65.333,      # oneway_anova_output.txt:248
      p_value    = "<.001",     # oneway_anova_output.txt:248
      ss_within  = 2992.019,    # oneway_anova_output.txt:249
      df_within  = 2432,        # oneway_anova_output.txt:249  (SPSS rounds display)
      ms_within  = 1.230,       # oneway_anova_output.txt:249
      ss_total   = 3233.149,    # oneway_anova_output.txt:250
      df_total   = 2435         # oneway_anova_output.txt:250
    ),
    welch = list(
      f_stat = 62.636,    # oneway_anova_output.txt:257
      df1    = 3,         # oneway_anova_output.txt:257
      df2    = 1216.114,  # oneway_anova_output.txt:257
      p      = "<.001"    # oneway_anova_output.txt:257
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),

  # ---- Test 2b: income by education, weighted ---------------------------
  test_2b_income_by_education_weighted = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 741, mean = 2759.2606, sd = 787.77480,  se = 28.93759, ci_lower = 2702.4511, ci_upper = 2816.0701),   # oneway_anova_output.txt:272
      "Intermediate Secondary" = list(n = 558, mean = 3590.2177, sd = 994.46762,  se = 42.08720, ci_lower = 3507.5488, ci_upper = 3672.8867),   # oneway_anova_output.txt:273
      "Academic Secondary"     = list(n = 558, mean = 4225.3255, sd = 1180.12280, se = 49.95106, ci_lower = 4127.2101, ci_upper = 4323.4409),   # oneway_anova_output.txt:274
      "University"             = list(n = 343, mean = 5331.3370, sd = 1664.10362, se = 89.80740, ci_lower = 5154.6932, ci_upper = 5507.9807)    # oneway_anova_output.txt:275
    ),
    anova = list(
      ss_between = 1726289512.505,   # oneway_anova_output.txt:282
      df_between = 3,                 # oneway_anova_output.txt:282
      ms_between = 575429837.502,     # oneway_anova_output.txt:282
      f_stat     = 462.115,           # oneway_anova_output.txt:282
      p_value    = "<.001",           # oneway_anova_output.txt:282
      ss_within  = 2734479255.792,    # oneway_anova_output.txt:283
      df_within  = 2196,              # oneway_anova_output.txt:283
      ms_within  = 1245209.133,       # oneway_anova_output.txt:283
      ss_total   = 4460768768.296,    # oneway_anova_output.txt:284
      df_total   = 2199               # oneway_anova_output.txt:284
    ),
    welch = list(
      f_stat = 413.705,    # oneway_anova_output.txt:291
      df1    = 3,          # oneway_anova_output.txt:291
      df2    = 969.609,    # oneway_anova_output.txt:291
      p      = "<.001"     # oneway_anova_output.txt:291
    ),
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),

  # ---- Test 2c: age by education, weighted ------------------------------
  test_2c_age_by_education_weighted = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 848, mean = 50.1260, sd = 16.94224, se = 0.58176, ci_lower = 48.9842, ci_upper = 51.2679),   # oneway_anova_output.txt:306
      "Intermediate Secondary" = list(n = 641, mean = 50.9696, sd = 17.33275, se = 0.68466, ci_lower = 49.6252, ci_upper = 52.3141),   # oneway_anova_output.txt:307
      "Academic Secondary"     = list(n = 642, mean = 51.1916, sd = 17.17437, se = 0.67786, ci_lower = 49.8605, ci_upper = 52.5227),   # oneway_anova_output.txt:308
      "University"             = list(n = 385, mean = 49.4834, sd = 16.81672, se = 0.85687, ci_lower = 47.7987, ci_upper = 51.1682)    # oneway_anova_output.txt:309
    ),
    anova = list(
      ss_between = 964.501,        # oneway_anova_output.txt:316
      df_between = 3,               # oneway_anova_output.txt:316
      ms_between = 321.500,         # oneway_anova_output.txt:316
      f_stat     = 1.102,           # oneway_anova_output.txt:316
      p_value    = 0.347,           # oneway_anova_output.txt:316
      ss_within  = 733082.646,      # oneway_anova_output.txt:317
      df_within  = 2512,            # oneway_anova_output.txt:317
      ms_within  = 291.832,         # oneway_anova_output.txt:317
      ss_total   = 734047.147,      # oneway_anova_output.txt:318
      df_total   = 2515             # oneway_anova_output.txt:318
    ),
    welch = list(
      f_stat = 1.109,     # oneway_anova_output.txt:325
      df1    = 3,         # oneway_anova_output.txt:325
      df2    = 1215.388,  # oneway_anova_output.txt:325
      p      = 0.344      # oneway_anova_output.txt:325
    ),
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),

  # =========================================================================
  # SCENARIO 3: UNWEIGHTED / GROUPED by region (East/West)
  # =========================================================================

  # ---- Test 3a: life_satisfaction by education, grouped by region -------
  test_3a_life_by_education_grouped = list(
    East = list(
      descriptives = list(
        "Basic Secondary"        = list(n = 161, mean = 3.30, sd = 1.337, se = 0.105, ci_lower = 3.10, ci_upper = 3.51),   # oneway_anova_output.txt:463
        "Intermediate Secondary" = list(n = 119, mean = 3.64, sd = 1.140, se = 0.105, ci_lower = 3.43, ci_upper = 3.85),   # oneway_anova_output.txt:464
        "Academic Secondary"     = list(n = 110, mean = 3.84, sd = 1.088, se = 0.104, ci_lower = 3.63, ci_upper = 4.04),   # oneway_anova_output.txt:465
        "University"             = list(n = 75,  mean = 3.95, sd = 1.025, se = 0.118, ci_lower = 3.71, ci_upper = 4.18)    # oneway_anova_output.txt:466
      ),
      anova = list(
        ss_between = 29.235,     # oneway_anova_output.txt:478
        df_between = 3,           # oneway_anova_output.txt:478
        ms_between = 9.745,       # oneway_anova_output.txt:478
        f_stat     = 6.950,       # oneway_anova_output.txt:478
        p_value    = "<.001",     # oneway_anova_output.txt:478
        ss_within  = 646.390,     # oneway_anova_output.txt:479
        df_within  = 461,         # oneway_anova_output.txt:479
        ms_within  = 1.402,       # oneway_anova_output.txt:479
        ss_total   = 675.626,     # oneway_anova_output.txt:480
        df_total   = 464          # oneway_anova_output.txt:480
      ),
      welch = list(
        f_stat = 6.682,    # oneway_anova_output.txt:490
        df1    = 3,        # oneway_anova_output.txt:490
        df2    = 233.415,  # oneway_anova_output.txt:490
        p      = "<.001"   # oneway_anova_output.txt:490
      ),
      var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
    ),
    West = list(
      descriptives = list(
        "Basic Secondary"        = list(n = 648, mean = 3.18, sd = 1.219, se = 0.048, ci_lower = 3.08, ci_upper = 3.27),   # oneway_anova_output.txt:468
        "Intermediate Secondary" = list(n = 499, mean = 3.72, sd = 1.106, se = 0.050, ci_lower = 3.62, ci_upper = 3.81),   # oneway_anova_output.txt:469
        "Academic Secondary"     = list(n = 497, mean = 3.86, sd = 0.978, se = 0.044, ci_lower = 3.77, ci_upper = 3.94),   # oneway_anova_output.txt:470
        "University"             = list(n = 312, mean = 4.07, sd = 0.939, se = 0.053, ci_lower = 3.97, ci_upper = 4.18)    # oneway_anova_output.txt:471
      ),
      anova = list(
        ss_between = 221.625,     # oneway_anova_output.txt:481
        df_between = 3,            # oneway_anova_output.txt:481
        ms_between = 73.875,       # oneway_anova_output.txt:481
        f_stat     = 62.153,       # oneway_anova_output.txt:481
        p_value    = "<.001",      # oneway_anova_output.txt:481
        ss_within  = 2320.132,     # oneway_anova_output.txt:482
        df_within  = 1952,         # oneway_anova_output.txt:482
        ms_within  = 1.189,        # oneway_anova_output.txt:482
        ss_total   = 2541.756,     # oneway_anova_output.txt:483
        df_total   = 1955          # oneway_anova_output.txt:483
      ),
      welch = list(
        f_stat = 59.852,    # oneway_anova_output.txt:492
        df1    = 3,         # oneway_anova_output.txt:492
        df2    = 992.905,   # oneway_anova_output.txt:492
        p      = "<.001"    # oneway_anova_output.txt:492
      ),
      var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
    )
  ),

  # =========================================================================
  # SCENARIO 4: WEIGHTED / GROUPED by region
  # =========================================================================

  # ---- Test 4a: life_satisfaction by education, weighted, grouped -------
  test_4a_life_by_education_weighted_grouped = list(
    East = list(
      descriptives = list(
        "Basic Secondary"        = list(n = 165, mean = 3.31, sd = 1.334, se = 0.104, ci_lower = 3.11, ci_upper = 3.52),   # oneway_anova_output.txt:643
        "Intermediate Secondary" = list(n = 127, mean = 3.64, sd = 1.134, se = 0.101, ci_lower = 3.44, ci_upper = 3.84),   # oneway_anova_output.txt:644
        "Academic Secondary"     = list(n = 118, mean = 3.82, sd = 1.100, se = 0.101, ci_lower = 3.62, ci_upper = 4.02),   # oneway_anova_output.txt:645
        "University"             = list(n = 78,  mean = 3.95, sd = 1.024, se = 0.116, ci_lower = 3.72, ci_upper = 4.18)    # oneway_anova_output.txt:646
      ),
      anova = list(
        ss_between = 28.855,     # oneway_anova_output.txt:658
        df_between = 3,           # oneway_anova_output.txt:658
        ms_between = 9.618,       # oneway_anova_output.txt:658
        f_stat     = 6.868,       # oneway_anova_output.txt:658
        p_value    = "<.001",     # oneway_anova_output.txt:658
        ss_within  = 676.447,     # oneway_anova_output.txt:659
        df_within  = 483,         # oneway_anova_output.txt:659
        ms_within  = 1.401,       # oneway_anova_output.txt:659
        ss_total   = 705.302,     # oneway_anova_output.txt:660
        df_total   = 486          # oneway_anova_output.txt:660
      ),
      welch = list(
        f_stat = 6.621,    # oneway_anova_output.txt:670
        df1    = 3,        # oneway_anova_output.txt:670
        df2    = 245.073,  # oneway_anova_output.txt:670
        p      = "<.001"   # oneway_anova_output.txt:670
      ),
      var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
    ),
    West = list(
      descriptives = list(
        "Basic Secondary"        = list(n = 650, mean = 3.18, sd = 1.219, se = 0.048, ci_lower = 3.09, ci_upper = 3.27),   # oneway_anova_output.txt:648
        "Intermediate Secondary" = list(n = 503, mean = 3.71, sd = 1.104, se = 0.049, ci_lower = 3.62, ci_upper = 3.81),   # oneway_anova_output.txt:649
        "Academic Secondary"     = list(n = 500, mean = 3.86, sd = 0.973, se = 0.043, ci_lower = 3.77, ci_upper = 3.94),   # oneway_anova_output.txt:650
        "University"             = list(n = 295, mean = 4.06, sd = 0.946, se = 0.055, ci_lower = 3.95, ci_upper = 4.17)    # oneway_anova_output.txt:651
      ),
      anova = list(
        ss_between = 216.014,     # oneway_anova_output.txt:661
        df_between = 3,            # oneway_anova_output.txt:661
        ms_between = 72.005,       # oneway_anova_output.txt:661
        f_stat     = 60.548,       # oneway_anova_output.txt:661
        p_value    = "<.001",      # oneway_anova_output.txt:661
        ss_within  = 2311.831,     # oneway_anova_output.txt:662
        df_within  = 1944,         # oneway_anova_output.txt:662  (display; internal non-integer)
        ms_within  = 1.189,        # oneway_anova_output.txt:662
        ss_total   = 2527.845,     # oneway_anova_output.txt:663
        df_total   = 1947          # oneway_anova_output.txt:663
      ),
      welch = list(
        f_stat = 58.124,    # oneway_anova_output.txt:672
        df1    = 3,         # oneway_anova_output.txt:672
        df2    = 967.680,   # oneway_anova_output.txt:672
        p      = "<.001"    # oneway_anova_output.txt:672
      ),
      var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
    )
  ),

  # =========================================================================
  # AUXILIARY: alternative CI levels and multi-variable
  # =========================================================================

  # ---- Test 6a: 90% CI for life_sat by education (unweighted) -----------
  # ANOVA table identical to Test 1a; only CI bounds change.
  test_6a_life_by_education_90ci = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 809, mean = 3.20, sd = 1.243, se = 0.044, ci_lower = 3.13, ci_upper = 3.28),   # oneway_anova_output.txt:869
      "Intermediate Secondary" = list(n = 618, mean = 3.70, sd = 1.112, se = 0.045, ci_lower = 3.63, ci_upper = 3.77),   # oneway_anova_output.txt:870
      "Academic Secondary"     = list(n = 607, mean = 3.85, sd = 0.998, se = 0.041, ci_lower = 3.79, ci_upper = 3.92),   # oneway_anova_output.txt:871
      "University"             = list(n = 387, mean = 4.05, sd = 0.957, se = 0.049, ci_lower = 3.97, ci_upper = 4.13)    # oneway_anova_output.txt:872
    ),
    anova = list(
      ss_between = 247.347, df_between = 3, ms_between = 82.449, f_stat = 67.096, p_value = "<.001",  # oneway_anova_output.txt:879
      ss_within  = 2970.080, df_within  = 2417, ms_within  = 1.229,  # oneway_anova_output.txt:880
      ss_total   = 3217.428, df_total   = 2420   # oneway_anova_output.txt:881
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),

  # ---- Test 6b: 99% CI for life_sat by education (unweighted) -----------
  test_6b_life_by_education_99ci = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 809, mean = 3.20, sd = 1.243, se = 0.044, ci_lower = 3.09, ci_upper = 3.32),   # oneway_anova_output.txt:894
      "Intermediate Secondary" = list(n = 618, mean = 3.70, sd = 1.112, se = 0.045, ci_lower = 3.59, ci_upper = 3.82),   # oneway_anova_output.txt:895
      "Academic Secondary"     = list(n = 607, mean = 3.85, sd = 0.998, se = 0.041, ci_lower = 3.75, ci_upper = 3.96),   # oneway_anova_output.txt:896
      "University"             = list(n = 387, mean = 4.05, sd = 0.957, se = 0.049, ci_lower = 3.92, ci_upper = 4.17)    # oneway_anova_output.txt:897
    ),
    anova = list(
      ss_between = 247.347, df_between = 3, ms_between = 82.449, f_stat = 67.096, p_value = "<.001",  # oneway_anova_output.txt:904
      ss_within  = 2970.080, df_within  = 2417, ms_within  = 1.229,  # oneway_anova_output.txt:905
      ss_total   = 3217.428, df_total   = 2420   # oneway_anova_output.txt:906
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),

  # ---- Test 7: multiple variables (selected additions, not duplicates) -
  # The first three variables (life_sat, income, age) duplicate Tests
  # 1a-c (already validated). Test 7 adds political_orientation and
  # environmental_concern: their descriptives, ANOVA and Welch rows.
  test_7_political = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 768, mean = 2.72, sd = 1.074, se = 0.039, ci_lower = 2.65, ci_upper = 2.80),  # oneway_anova_output.txt:933
      "Intermediate Secondary" = list(n = 582, mean = 2.75, sd = 1.078, se = 0.045, ci_lower = 2.66, ci_upper = 2.84),  # oneway_anova_output.txt:934
      "Academic Secondary"     = list(n = 582, mean = 2.74, sd = 1.096, se = 0.045, ci_lower = 2.65, ci_upper = 2.83),  # oneway_anova_output.txt:935
      "University"             = list(n = 367, mean = 2.65, sd = 1.108, se = 0.058, ci_lower = 2.53, ci_upper = 2.76)   # oneway_anova_output.txt:936
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2),
    anova = list(
      ss_between = 2.632,         # oneway_anova_output.txt:956
      df_between = 3,              # oneway_anova_output.txt:956
      ms_between = 0.877,          # oneway_anova_output.txt:956
      f_stat     = 0.744,          # oneway_anova_output.txt:956
      p_value    = 0.526,          # oneway_anova_output.txt:956
      ss_within  = 2707.203,       # oneway_anova_output.txt:957
      df_within  = 2295,           # oneway_anova_output.txt:957
      ms_within  = 1.180,          # oneway_anova_output.txt:957
      ss_total   = 2709.836,       # oneway_anova_output.txt:958
      df_total   = 2298            # oneway_anova_output.txt:958
    ),
    welch = list(
      f_stat = 0.722,     # oneway_anova_output.txt:970
      df1    = 3,         # oneway_anova_output.txt:970
      df2    = 1124.261,  # oneway_anova_output.txt:970
      p      = 0.539      # oneway_anova_output.txt:970
    )
  ),
  test_7_environmental = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 808, mean = 3.60, sd = 1.188, se = 0.042, ci_lower = 3.52, ci_upper = 3.68),  # oneway_anova_output.txt:938
      "Intermediate Secondary" = list(n = 606, mean = 3.55, sd = 1.218, se = 0.049, ci_lower = 3.45, ci_upper = 3.65),  # oneway_anova_output.txt:939
      "Academic Secondary"     = list(n = 606, mean = 3.53, sd = 1.158, se = 0.047, ci_lower = 3.43, ci_upper = 3.62),  # oneway_anova_output.txt:940
      "University"             = list(n = 380, mean = 3.63, sd = 1.223, se = 0.063, ci_lower = 3.51, ci_upper = 3.75)   # oneway_anova_output.txt:941
    ),
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2),
    anova = list(
      ss_between = 3.550,          # oneway_anova_output.txt:959
      df_between = 3,               # oneway_anova_output.txt:959
      ms_between = 1.183,           # oneway_anova_output.txt:959
      f_stat     = 0.830,           # oneway_anova_output.txt:959
      p_value    = 0.477,           # oneway_anova_output.txt:959
      ss_within  = 3413.690,        # oneway_anova_output.txt:960
      df_within  = 2396,            # oneway_anova_output.txt:960
      ms_within  = 1.425,           # oneway_anova_output.txt:960
      ss_total   = 3417.240,        # oneway_anova_output.txt:961
      df_total   = 2399             # oneway_anova_output.txt:961
    ),
    welch = list(
      f_stat = 0.832,     # oneway_anova_output.txt:971
      df1    = 3,         # oneway_anova_output.txt:971
      df2    = 1168.306,  # oneway_anova_output.txt:971
      p      = 0.476      # oneway_anova_output.txt:971
    )
  )
)


# =============================================================================
# SPSS REFERENCE VALUES — remaining sections (0.7.4 audit)
# =============================================================================
# Same layout as above. Several dependent variables in one ONEWAY (1d/2d) are
# keyed by variable, SPLIT FILE sections by region. Test 5a is the ONEWAY of
# the /POSTHOC=TUKEY run (no Robust Tests requested).

spss_values$test_1d_trust_by_education <- list(
  trust_government = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 791, mean = 2.65, sd = 1.149, se = 0.041, ci_lower = 2.57, ci_upper = 2.73),  # oneway_anova_output.txt:114
      "Intermediate Secondary" = list(n = 592, mean = 2.58, sd = 1.175, se = 0.048, ci_lower = 2.49, ci_upper = 2.68),  # oneway_anova_output.txt:115
      "Academic Secondary"     = list(n = 595, mean = 2.61, sd = 1.183, se = 0.049, ci_lower = 2.51, ci_upper = 2.71),  # oneway_anova_output.txt:116
      "University"             = list(n = 376, mean = 2.64, sd = 1.146, se = 0.059, ci_lower = 2.53, ci_upper = 2.76)   # oneway_anova_output.txt:117
    ),
    anova = list(
      ss_between = 1.753, df_between = 3, ms_between = 0.584, f_stat = 0.431, p_value = 0.731,  # oneway_anova_output.txt:133
      ss_within  = 3182.484, df_within  = 2350, ms_within  = 1.354,  # oneway_anova_output.txt:134
      ss_total   = 3184.237, df_total   = 2353   # oneway_anova_output.txt:135
    ),
    welch = list(f_stat = 0.431, df1 = 3, df2 = 1155.612, p = 0.731),  # oneway_anova_output.txt:147
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  trust_media = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 797, mean = 2.44, sd = 1.163, se = 0.041, ci_lower = 2.36, ci_upper = 2.52),  # oneway_anova_output.txt:119
      "Intermediate Secondary" = list(n = 594, mean = 2.50, sd = 1.188, se = 0.049, ci_lower = 2.40, ci_upper = 2.60),  # oneway_anova_output.txt:120
      "Academic Secondary"     = list(n = 599, mean = 2.46, sd = 1.149, se = 0.047, ci_lower = 2.37, ci_upper = 2.56),  # oneway_anova_output.txt:121
      "University"             = list(n = 377, mean = 2.38, sd = 1.149, se = 0.059, ci_lower = 2.26, ci_upper = 2.49)   # oneway_anova_output.txt:122
    ),
    anova = list(
      ss_between = 3.662, df_between = 3, ms_between = 1.221, f_stat = 0.902, p_value = 0.439,  # oneway_anova_output.txt:136
      ss_within  = 3198.645, df_within  = 2363, ms_within  = 1.354,  # oneway_anova_output.txt:137
      ss_total   = 3202.308, df_total   = 2366   # oneway_anova_output.txt:138
    ),
    welch = list(f_stat = 0.901, df1 = 3, df2 = 1161.543, p = 0.440),  # oneway_anova_output.txt:149
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  trust_science = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 807, mean = 3.64, sd = 1.051, se = 0.037, ci_lower = 3.57, ci_upper = 3.71),  # oneway_anova_output.txt:124
      "Intermediate Secondary" = list(n = 610, mean = 3.61, sd = 1.005, se = 0.041, ci_lower = 3.53, ci_upper = 3.69),  # oneway_anova_output.txt:125
      "Academic Secondary"     = list(n = 597, mean = 3.69, sd = 1.040, se = 0.043, ci_lower = 3.60, ci_upper = 3.77),  # oneway_anova_output.txt:126
      "University"             = list(n = 384, mean = 3.63, sd = 0.996, se = 0.051, ci_lower = 3.53, ci_upper = 3.73)   # oneway_anova_output.txt:127
    ),
    anova = list(
      ss_between = 1.918, df_between = 3, ms_between = 0.639, f_stat = 0.605, p_value = 0.612,  # oneway_anova_output.txt:139
      ss_within  = 2529.658, df_within  = 2394, ms_within  = 1.057,  # oneway_anova_output.txt:140
      ss_total   = 2531.576, df_total   = 2397   # oneway_anova_output.txt:141
    ),
    welch = list(f_stat = 0.605, df1 = 3, df2 = 1185.828, p = 0.612),  # oneway_anova_output.txt:151
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  )
)

spss_values$test_1e_life_by_employment <- list(
  descriptives = list(
    "Student"    = list(n = 75, mean = 3.95, sd = 0.943, se = 0.109, ci_lower = 3.73, ci_upper = 4.16),  # oneway_anova_output.txt:166
    "Employed"   = list(n = 1545, mean = 3.63, sd = 1.173, se = 0.030, ci_lower = 3.57, ci_upper = 3.68),  # oneway_anova_output.txt:167
    "Unemployed" = list(n = 178, mean = 3.66, sd = 1.099, se = 0.082, ci_lower = 3.50, ci_upper = 3.83),  # oneway_anova_output.txt:168
    "Retired"    = list(n = 511, mean = 3.56, sd = 1.146, se = 0.051, ci_lower = 3.46, ci_upper = 3.66),  # oneway_anova_output.txt:169
    "Other"      = list(n = 112, mean = 3.71, sd = 1.094, se = 0.103, ci_lower = 3.51, ci_upper = 3.92)   # oneway_anova_output.txt:170
  ),
  anova = list(
    ss_between = 11.197, df_between = 4, ms_between = 2.799, f_stat = 2.109, p_value = 0.077,  # oneway_anova_output.txt:177
    ss_within  = 3206.230, df_within  = 2416, ms_within  = 1.327,  # oneway_anova_output.txt:178
    ss_total   = 3217.428, df_total   = 2420   # oneway_anova_output.txt:179
  ),
  welch = list(f_stat = 2.809, df1 = 4, df2 = 301.749, p = 0.026),  # oneway_anova_output.txt:186
  var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
)

spss_values$test_1f_income_by_employment <- list(
  descriptives = list(
    "Student"    = list(n = 65, mean = 4632.3077, sd = 1397.77811, se = 173.37304, ci_lower = 4285.9552, ci_upper = 4978.6602),  # oneway_anova_output.txt:201
    "Employed"   = list(n = 1390, mean = 3724.6763, sd = 1446.05011, se = 38.78608, ci_lower = 3648.5906, ci_upper = 3800.7619),  # oneway_anova_output.txt:202
    "Unemployed" = list(n = 159, mean = 3644.6541, sd = 1220.58545, se = 96.79872, ci_lower = 3453.4677, ci_upper = 3835.8405),  # oneway_anova_output.txt:203
    "Retired"    = list(n = 471, mean = 3746.2845, sd = 1435.81173, se = 66.15871, ci_lower = 3616.2810, ci_upper = 3876.2880),  # oneway_anova_output.txt:204
    "Other"      = list(n = 101, mean = 3799.0099, sd = 1408.22548, se = 140.12367, ci_lower = 3521.0085, ci_upper = 4077.0113)   # oneway_anova_output.txt:205
  ),
  anova = list(
    ss_between = 53471553.510, df_between = 4, ms_between = 13367888.377, f_stat = 6.578, p_value = "<.001",  # oneway_anova_output.txt:212
    ss_within  = 4432159613.005, df_within  = 2181, ms_within  = 2032168.553,  # oneway_anova_output.txt:213
    ss_total   = 4485631166.515, df_total   = 2185   # oneway_anova_output.txt:214
  ),
  welch = list(f_stat = 6.855, df1 = 4, df2 = 263.672, p = "<.001"),  # oneway_anova_output.txt:221
  var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
)

spss_values$test_2d_trust_by_education_weighted <- list(
  trust_government = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 799, mean = 2.65, sd = 1.146, se = 0.041, ci_lower = 2.57, ci_upper = 2.73),  # oneway_anova_output.txt:339
      "Intermediate Secondary" = list(n = 603, mean = 2.58, sd = 1.178, se = 0.048, ci_lower = 2.49, ci_upper = 2.68),  # oneway_anova_output.txt:340
      "Academic Secondary"     = list(n = 606, mean = 2.61, sd = 1.188, se = 0.048, ci_lower = 2.51, ci_upper = 2.70),  # oneway_anova_output.txt:341
      "University"             = list(n = 363, mean = 2.64, sd = 1.139, se = 0.060, ci_lower = 2.52, ci_upper = 2.76)   # oneway_anova_output.txt:342
    ),
    anova = list(
      ss_between = 1.649, df_between = 3, ms_between = 0.550, f_stat = 0.406, p_value = 0.749,  # oneway_anova_output.txt:358
      ss_within  = 3206.580, df_within  = 2366, ms_within  = 1.355,  # oneway_anova_output.txt:359
      ss_total   = 3208.229, df_total   = 2369   # oneway_anova_output.txt:360
    ),
    welch = list(f_stat = 0.406, df1 = 3, df2 = 1145.159, p = 0.749),  # oneway_anova_output.txt:372
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  trust_media = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 803, mean = 2.44, sd = 1.166, se = 0.041, ci_lower = 2.36, ci_upper = 2.53),  # oneway_anova_output.txt:344
      "Intermediate Secondary" = list(n = 606, mean = 2.50, sd = 1.184, se = 0.048, ci_lower = 2.41, ci_upper = 2.60),  # oneway_anova_output.txt:345
      "Academic Secondary"     = list(n = 609, mean = 2.46, sd = 1.155, se = 0.047, ci_lower = 2.37, ci_upper = 2.55),  # oneway_anova_output.txt:346
      "University"             = list(n = 364, mean = 2.39, sd = 1.156, se = 0.061, ci_lower = 2.27, ci_upper = 2.51)   # oneway_anova_output.txt:347
    ),
    anova = list(
      ss_between = 3.233, df_between = 3, ms_between = 1.078, f_stat = 0.792, p_value = 0.498,  # oneway_anova_output.txt:361
      ss_within  = 3235.507, df_within  = 2377, ms_within  = 1.361,  # oneway_anova_output.txt:362
      ss_total   = 3238.740, df_total   = 2380   # oneway_anova_output.txt:363
    ),
    welch = list(f_stat = 0.788, df1 = 3, df2 = 1149.996, p = 0.501),  # oneway_anova_output.txt:374
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  trust_science = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 813, mean = 3.64, sd = 1.048, se = 0.037, ci_lower = 3.57, ci_upper = 3.71),  # oneway_anova_output.txt:349
      "Intermediate Secondary" = list(n = 622, mean = 3.61, sd = 1.010, se = 0.040, ci_lower = 3.53, ci_upper = 3.69),  # oneway_anova_output.txt:350
      "Academic Secondary"     = list(n = 608, mean = 3.68, sd = 1.037, se = 0.042, ci_lower = 3.60, ci_upper = 3.77),  # oneway_anova_output.txt:351
      "University"             = list(n = 370, mean = 3.62, sd = 0.994, se = 0.052, ci_lower = 3.52, ci_upper = 3.72)   # oneway_anova_output.txt:352
    ),
    anova = list(
      ss_between = 1.777, df_between = 3, ms_between = 0.592, f_stat = 0.561, p_value = 0.641,  # oneway_anova_output.txt:364
      ss_within  = 2543.405, df_within  = 2409, ms_within  = 1.056,  # oneway_anova_output.txt:365
      ss_total   = 2545.183, df_total   = 2412   # oneway_anova_output.txt:366
    ),
    welch = list(f_stat = 0.563, df1 = 3, df2 = 1174.013, p = 0.639),  # oneway_anova_output.txt:376
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  )
)

spss_values$test_2e_life_by_employment_weighted <- list(
  descriptives = list(
    "Student"    = list(n = 77, mean = 3.93, sd = 0.949, se = 0.108, ci_lower = 3.71, ci_upper = 4.14),  # oneway_anova_output.txt:391
    "Employed"   = list(n = 1548, mean = 3.62, sd = 1.171, se = 0.030, ci_lower = 3.56, ci_upper = 3.68),  # oneway_anova_output.txt:392
    "Unemployed" = list(n = 180, mean = 3.67, sd = 1.095, se = 0.082, ci_lower = 3.50, ci_upper = 3.83),  # oneway_anova_output.txt:393
    "Retired"    = list(n = 519, mean = 3.55, sd = 1.149, se = 0.050, ci_lower = 3.45, ci_upper = 3.65),  # oneway_anova_output.txt:394
    "Other"      = list(n = 112, mean = 3.72, sd = 1.093, se = 0.103, ci_lower = 3.52, ci_upper = 3.92)   # oneway_anova_output.txt:395
  ),
  anova = list(
    ss_between = 11.176, df_between = 4, ms_between = 2.794, f_stat = 2.108, p_value = 0.077,  # oneway_anova_output.txt:402
    ss_within  = 3221.973, df_within  = 2431, ms_within  = 1.325,  # oneway_anova_output.txt:403
    ss_total   = 3233.149, df_total   = 2435   # oneway_anova_output.txt:404
  ),
  welch = list(f_stat = 2.737, df1 = 4, df2 = 305.915, p = 0.029),  # oneway_anova_output.txt:411
  var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
)

spss_values$test_2f_income_by_employment_weighted <- list(
  descriptives = list(
    "Student"    = list(n = 66, mean = 4648.7778, sd = 1388.26184, se = 170.31453, ci_lower = 4308.6796, ci_upper = 4988.8759),  # oneway_anova_output.txt:426
    "Employed"   = list(n = 1393, mean = 3709.5855, sd = 1434.35369, se = 38.42651, ci_lower = 3634.2054, ci_upper = 3784.9656),  # oneway_anova_output.txt:427
    "Unemployed" = list(n = 161, mean = 3634.6663, sd = 1196.23529, se = 94.31317, ci_lower = 3448.4060, ci_upper = 3820.9267),  # oneway_anova_output.txt:428
    "Retired"    = list(n = 479, mean = 3742.6560, sd = 1433.91694, se = 65.52860, ci_lower = 3613.8962, ci_upper = 3871.4158),  # oneway_anova_output.txt:429
    "Other"      = list(n = 101, mean = 3784.2688, sd = 1413.51332, se = 140.32491, ci_lower = 3505.8840, ci_upper = 4062.6535)   # oneway_anova_output.txt:430
  ),
  anova = list(
    ss_between = 58127400.293, df_between = 4, ms_between = 14531850.073, f_stat = 7.245, p_value = "<.001",  # oneway_anova_output.txt:437
    ss_within  = 4402641368.002, df_within  = 2195, ms_within  = 2005759.165,  # oneway_anova_output.txt:438
    ss_total   = 4460768768.296, df_total   = 2199   # oneway_anova_output.txt:439
  ),
  welch = list(f_stat = 7.555, df1 = 4, df2 = 267.828, p = "<.001"),  # oneway_anova_output.txt:446
  var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
)

spss_values$test_3b_income_by_education_grouped <- list(
  East = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 154, mean = 2897.4026, sd = 782.56726, se = 63.06107, ci_lower = 2772.8198, ci_upper = 3021.9854),  # oneway_anova_output.txt:507
      "Intermediate Secondary" = list(n = 107, mean = 3609.3458, sd = 981.29032, se = 94.86492, ci_lower = 3421.2669, ci_upper = 3797.4247),  # oneway_anova_output.txt:508
      "Academic Secondary"     = list(n = 98, mean = 4200.0000, sd = 1264.66653, se = 127.75061, ci_lower = 3946.4504, ci_upper = 4453.5496),  # oneway_anova_output.txt:509
      "University"             = list(n = 70, mean = 5225.7143, sd = 1641.72812, se = 196.22404, ci_lower = 4834.2580, ci_upper = 5617.1705)   # oneway_anova_output.txt:510
    ),
    anova = list(
      ss_between = 286346600.540, df_between = 3, ms_between = 95448866.847, f_stat = 75.558, p_value = "<.001",  # oneway_anova_output.txt:522
      ss_within  = 536883329.531, df_within  = 425, ms_within  = 1263254.893,  # oneway_anova_output.txt:523
      ss_total   = 823229930.070, df_total   = 428   # oneway_anova_output.txt:524
    ),
    welch = list(f_stat = 64.226, df1 = 3, df2 = 183.963, p = "<.001"),  # oneway_anova_output.txt:534
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),
  West = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 581, mean = 2722.3752, sd = 784.20740, se = 32.53441, ci_lower = 2658.4756, ci_upper = 2786.2748),  # oneway_anova_output.txt:512
      "Intermediate Secondary" = list(n = 441, mean = 3588.4354, sd = 1000.14888, se = 47.62614, ci_lower = 3494.8324, ci_upper = 3682.0384),  # oneway_anova_output.txt:513
      "Academic Secondary"     = list(n = 450, mean = 4229.3333, sd = 1160.47836, se = 54.70547, ci_lower = 4121.8228, ci_upper = 4336.8439),  # oneway_anova_output.txt:514
      "University"             = list(n = 285, mean = 5364.5614, sd = 1667.36706, se = 98.76630, ci_lower = 5170.1545, ci_upper = 5558.9683)   # oneway_anova_output.txt:515
    ),
    anova = list(
      ss_between = 1471355044.129, df_between = 3, ms_between = 490451681.376, f_stat = 392.398, p_value = "<.001",  # oneway_anova_output.txt:525
      ss_within  = 2191045012.787, df_within  = 1753, ms_within  = 1249883.065,  # oneway_anova_output.txt:526
      ss_total   = 3662400056.916, df_total   = 1756   # oneway_anova_output.txt:527
    ),
    welch = list(f_stat = 356.580, df1 = 3, df2 = 790.232, p = "<.001"),  # oneway_anova_output.txt:536
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  )
)

spss_values$test_3c_age_by_education_grouped <- list(
  East = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 170, mean = 50.9529, sd = 16.76281, se = 1.28565, ci_lower = 48.4149, ci_upper = 53.4909),  # oneway_anova_output.txt:551
      "Intermediate Secondary" = list(n = 121, mean = 50.9091, sd = 18.19295, se = 1.65390, ci_lower = 47.6345, ci_upper = 54.1837),  # oneway_anova_output.txt:552
      "Academic Secondary"     = list(n = 115, mean = 54.1739, sd = 17.59349, se = 1.64060, ci_lower = 50.9239, ci_upper = 57.4239),  # oneway_anova_output.txt:553
      "University"             = list(n = 79, mean = 51.9494, sd = 17.36479, se = 1.95369, ci_lower = 48.0599, ci_upper = 55.8389)   # oneway_anova_output.txt:554
    ),
    anova = list(
      ss_between = 865.612, df_between = 3, ms_between = 288.537, f_stat = 0.951, p_value = 0.416,  # oneway_anova_output.txt:566
      ss_within  = 146011.943, df_within  = 481, ms_within  = 303.559,  # oneway_anova_output.txt:567
      ss_total   = 146877.555, df_total   = 484   # oneway_anova_output.txt:568
    ),
    welch = list(f_stat = 0.935, df1 = 3, df2 = 233.459, p = 0.425),  # oneway_anova_output.txt:578
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),
  West = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 671, mean = 49.9046, sd = 16.89864, se = 0.65236, ci_lower = 48.6237, ci_upper = 51.1855),  # oneway_anova_output.txt:556
      "Intermediate Secondary" = list(n = 508, mean = 51.2598, sd = 17.02184, se = 0.75522, ci_lower = 49.7761, ci_upper = 52.7436),  # oneway_anova_output.txt:557
      "Academic Secondary"     = list(n = 516, mean = 50.5698, sd = 16.86592, se = 0.74248, ci_lower = 49.1111, ci_upper = 52.0284),  # oneway_anova_output.txt:558
      # mean 15598 / 320 = 48.74375 exactly, printed half up by SPSS
      "University"             = list(n = 320, mean = 48.7438, sd = 16.43368, se = 0.91867, ci_lower = 46.9363, ci_upper = 50.5512)   # oneway_anova_output.txt:559
    ),
    anova = list(
      ss_between = 1376.231, df_between = 3, ms_between = 458.744, f_stat = 1.616, p_value = 0.184,  # oneway_anova_output.txt:569
      ss_within  = 570875.072, df_within  = 2011, ms_within  = 283.876,  # oneway_anova_output.txt:570
      ss_total   = 572251.303, df_total   = 2014   # oneway_anova_output.txt:571
    ),
    welch = list(f_stat = 1.642, df1 = 3, df2 = 992.155, p = 0.178),  # oneway_anova_output.txt:580
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  )
)

spss_values$test_3d_life_by_employment_grouped <- list(
  East = list(
    descriptives = list(
      "Student"    = list(n = 10, mean = 3.70, sd = 1.418, se = 0.448, ci_lower = 2.69, ci_upper = 4.71),  # oneway_anova_output.txt:595
      "Employed"   = list(n = 299, mean = 3.63, sd = 1.198, se = 0.069, ci_lower = 3.49, ci_upper = 3.76),  # oneway_anova_output.txt:596
      "Unemployed" = list(n = 30, mean = 3.63, sd = 1.351, se = 0.247, ci_lower = 3.13, ci_upper = 4.14),  # oneway_anova_output.txt:597
      "Retired"    = list(n = 105, mean = 3.51, sd = 1.186, se = 0.116, ci_lower = 3.28, ci_upper = 3.74),  # oneway_anova_output.txt:598
      "Other"      = list(n = 21, mean = 4.00, sd = 1.140, se = 0.249, ci_lower = 3.48, ci_upper = 4.52)   # oneway_anova_output.txt:599
    ),
    anova = list(
      ss_between = 4.284, df_between = 4, ms_between = 1.071, f_stat = 0.734, p_value = 0.569,  # oneway_anova_output.txt:612
      ss_within  = 671.342, df_within  = 460, ms_within  = 1.459,  # oneway_anova_output.txt:613
      ss_total   = 675.626, df_total   = 464   # oneway_anova_output.txt:614
    ),
    welch = list(f_stat = 0.766, df1 = 4, df2 = 42.132, p = 0.554),  # oneway_anova_output.txt:624
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  West = list(
    descriptives = list(
      "Student"    = list(n = 65, mean = 3.98, sd = 0.857, se = 0.106, ci_lower = 3.77, ci_upper = 4.20),  # oneway_anova_output.txt:601
      "Employed"   = list(n = 1246, mean = 3.63, sd = 1.167, se = 0.033, ci_lower = 3.56, ci_upper = 3.69),  # oneway_anova_output.txt:602
      "Unemployed" = list(n = 148, mean = 3.67, sd = 1.046, se = 0.086, ci_lower = 3.50, ci_upper = 3.84),  # oneway_anova_output.txt:603
      "Retired"    = list(n = 406, mean = 3.57, sd = 1.137, se = 0.056, ci_lower = 3.46, ci_upper = 3.68),  # oneway_anova_output.txt:604
      "Other"      = list(n = 91, mean = 3.65, sd = 1.079, se = 0.113, ci_lower = 3.42, ci_upper = 3.87)   # oneway_anova_output.txt:605
    ),
    anova = list(
      ss_between = 9.961, df_between = 4, ms_between = 2.490, f_stat = 1.919, p_value = 0.105,  # oneway_anova_output.txt:615
      ss_within  = 2531.795, df_within  = 1951, ms_within  = 1.298,  # oneway_anova_output.txt:616
      ss_total   = 2541.756, df_total   = 1955   # oneway_anova_output.txt:617
    ),
    welch = list(f_stat = 3.075, df1 = 4, df2 = 256.259, p = 0.017),  # oneway_anova_output.txt:626
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  )
)

spss_values$test_4b_income_by_education_weighted_grouped <- list(
  East = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 158, mean = 2899.6797, sd = 789.33868, se = 62.73662, ci_lower = 2775.7648, ci_upper = 3023.5945),  # oneway_anova_output.txt:687
      "Intermediate Secondary" = list(n = 114, mean = 3626.2774, sd = 970.29703, se = 90.99553, ci_lower = 3445.9937, ci_upper = 3806.5611),  # oneway_anova_output.txt:688
      "Academic Secondary"     = list(n = 105, mean = 4190.4290, sd = 1269.96243, se = 123.91044, ci_lower = 3944.7111, ci_upper = 4436.1469),  # oneway_anova_output.txt:689
      "University"             = list(n = 72, mean = 5229.8556, sd = 1661.94283, se = 195.25394, ci_lower = 4840.5727, ci_upper = 5619.1385)   # oneway_anova_output.txt:690
    ),
    anova = list(
      ss_between = 295185395.664, df_between = 3, ms_between = 98395131.888, f_stat = 76.917, p_value = "<.001",  # oneway_anova_output.txt:702
      ss_within  = 569260669.071, df_within  = 445, ms_within  = 1279237.459,  # oneway_anova_output.txt:703
      ss_total   = 864446064.734, df_total   = 448   # oneway_anova_output.txt:704
    ),
    welch = list(f_stat = 65.650, df1 = 3, df2 = 194.051, p = "<.001"),  # oneway_anova_output.txt:714
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),
  West = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 583, mean = 2721.1199, sd = 783.68799, se = 32.46252, ci_lower = 2657.3619, ci_upper = 2784.8779),  # oneway_anova_output.txt:692
      "Intermediate Secondary" = list(n = 445, mean = 3580.9961, sd = 1001.41978, se = 47.49240, ci_lower = 3487.6581, ci_upper = 3674.3342),  # oneway_anova_output.txt:693
      "Academic Secondary"     = list(n = 453, mean = 4233.4151, sd = 1159.64176, se = 54.47719, ci_lower = 4126.3552, ci_upper = 4340.4750),  # oneway_anova_output.txt:694
      "University"             = list(n = 271, mean = 5358.4769, sd = 1666.70330, se = 101.26360, ci_lower = 5159.1099, ci_upper = 5557.8439)   # oneway_anova_output.txt:695
    ),
    anova = list(
      ss_between = 1436187402.137, df_between = 3, ms_between = 478729134.046, f_stat = 387.201, p_value = "<.001",  # oneway_anova_output.txt:705
      ss_within  = 2159960586.534, df_within  = 1747, ms_within  = 1236382.706,  # oneway_anova_output.txt:706
      ss_total   = 3596147988.671, df_total   = 1750   # oneway_anova_output.txt:707
    ),
    welch = list(f_stat = 351.163, df1 = 3, df2 = 771.507, p = "<.001"),  # oneway_anova_output.txt:716
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  )
)

spss_values$test_4c_age_by_education_weighted_grouped <- list(
  East = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 175, mean = 51.2003, sd = 16.88029, se = 1.27606, ci_lower = 48.6817, ci_upper = 53.7189),  # oneway_anova_output.txt:731
      "Intermediate Secondary" = list(n = 129, mean = 51.0399, sd = 18.37052, se = 1.61840, ci_lower = 47.8376, ci_upper = 54.2422),  # oneway_anova_output.txt:732
      "Academic Secondary"     = list(n = 123, mean = 54.7787, sd = 17.60817, se = 1.58752, ci_lower = 51.6360, ci_upper = 57.9213),  # oneway_anova_output.txt:733
      "University"             = list(n = 82, mean = 52.7692, sd = 17.73869, se = 1.95687, ci_lower = 48.8758, ci_upper = 56.6626)   # oneway_anova_output.txt:734
    ),
    anova = list(
      ss_between = 1189.911, df_between = 3, ms_between = 396.637, f_stat = 1.283, p_value = 0.279,  # oneway_anova_output.txt:746
      ss_within  = 156097.339, df_within  = 505, ms_within  = 309.104,  # oneway_anova_output.txt:747
      ss_total   = 157287.250, df_total   = 508   # oneway_anova_output.txt:748
    ),
    welch = list(f_stat = 1.274, df1 = 3, df2 = 245.463, p = 0.284),  # oneway_anova_output.txt:758
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  ),
  West = list(
    descriptives = list(
      "Basic Secondary"        = list(n = 673, mean = 49.8468, sd = 16.95967, se = 0.65369, ci_lower = 48.5632, ci_upper = 51.1303),  # oneway_anova_output.txt:736
      "Intermediate Secondary" = list(n = 512, mean = 50.9520, sd = 17.08045, se = 0.75482, ci_lower = 49.4690, ci_upper = 52.4349),  # oneway_anova_output.txt:737
      "Academic Secondary"     = list(n = 519, mean = 50.3411, sd = 16.97622, se = 0.74525, ci_lower = 48.8771, ci_upper = 51.8052),  # oneway_anova_output.txt:738
      "University"             = list(n = 303, mean = 48.5924, sd = 16.47548, se = 0.94649, ci_lower = 46.7298, ci_upper = 50.4549)   # oneway_anova_output.txt:739
    ),
    anova = list(
      ss_between = 1131.554, df_between = 3, ms_between = 377.185, f_stat = 1.317, p_value = 0.267,  # oneway_anova_output.txt:749
      ss_within  = 573644.048, df_within  = 2003, ms_within  = 286.392,  # oneway_anova_output.txt:750
      ss_total   = 574775.602, df_total   = 2006   # oneway_anova_output.txt:751
    ),
    welch = list(f_stat = 1.348, df1 = 3, df2 = 967.532, p = 0.257),  # oneway_anova_output.txt:760
    var_precision = list(mean = 4, sd = 5, se = 5, ci = 4)
  )
)

spss_values$test_4d_life_by_employment_weighted_grouped <- list(
  East = list(
    descriptives = list(
      "Student"    = list(n = 10, mean = 3.65, sd = 1.431, se = 0.442, ci_lower = 2.65, ci_upper = 4.64),  # oneway_anova_output.txt:775
      "Employed"   = list(n = 308, mean = 3.64, sd = 1.189, se = 0.068, ci_lower = 3.50, ci_upper = 3.77),  # oneway_anova_output.txt:776
      "Unemployed" = list(n = 32, mean = 3.66, sd = 1.342, se = 0.238, ci_lower = 3.17, ci_upper = 4.14),  # oneway_anova_output.txt:777
      "Retired"    = list(n = 116, mean = 3.50, sd = 1.196, se = 0.111, ci_lower = 3.28, ci_upper = 3.72),  # oneway_anova_output.txt:778
      "Other"      = list(n = 21, mean = 4.04, sd = 1.120, se = 0.243, ci_lower = 3.54, ci_upper = 4.55)   # oneway_anova_output.txt:779
    ),
    anova = list(
      ss_between = 5.568, df_between = 4, ms_between = 1.392, f_stat = 0.959, p_value = 0.430,  # oneway_anova_output.txt:792
      ss_within  = 699.734, df_within  = 482, ms_within  = 1.452,  # oneway_anova_output.txt:793
      ss_total   = 705.302, df_total   = 486   # oneway_anova_output.txt:794
    ),
    welch = list(f_stat = 1.017, df1 = 4, df2 = 44.066, p = 0.409),  # oneway_anova_output.txt:804
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  ),
  West = list(
    descriptives = list(
      "Student"    = list(n = 66, mean = 3.97, sd = 0.856, se = 0.105, ci_lower = 3.76, ci_upper = 4.18),  # oneway_anova_output.txt:781
      "Employed"   = list(n = 1240, mean = 3.62, sd = 1.167, se = 0.033, ci_lower = 3.55, ci_upper = 3.68),  # oneway_anova_output.txt:782
      "Unemployed" = list(n = 148, mean = 3.67, sd = 1.039, se = 0.085, ci_lower = 3.50, ci_upper = 3.84),  # oneway_anova_output.txt:783
      "Retired"    = list(n = 404, mean = 3.57, sd = 1.136, se = 0.057, ci_lower = 3.46, ci_upper = 3.68),  # oneway_anova_output.txt:784
      "Other"      = list(n = 91, mean = 3.64, sd = 1.079, se = 0.113, ci_lower = 3.42, ci_upper = 3.87)   # oneway_anova_output.txt:785
    ),
    anova = list(
      ss_between = 9.778, df_between = 4, ms_between = 2.444, f_stat = 1.886, p_value = 0.110,  # oneway_anova_output.txt:795
      ss_within  = 2518.068, df_within  = 1943, ms_within  = 1.296,  # oneway_anova_output.txt:796
      ss_total   = 2527.845, df_total   = 1947   # oneway_anova_output.txt:797
    ),
    welch = list(f_stat = 3.028, df1 = 4, df2 = 258.609, p = 0.018),  # oneway_anova_output.txt:806
    var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
  )
)

spss_values$test_5a_life_by_education_posthoc_run <- list(
  descriptives = list(
    "Basic Secondary"        = list(n = 809, mean = 3.20, sd = 1.243, se = 0.044, ci_lower = 3.12, ci_upper = 3.29),  # oneway_anova_output.txt:823
    "Intermediate Secondary" = list(n = 618, mean = 3.70, sd = 1.112, se = 0.045, ci_lower = 3.61, ci_upper = 3.79),  # oneway_anova_output.txt:824
    "Academic Secondary"     = list(n = 607, mean = 3.85, sd = 0.998, se = 0.041, ci_lower = 3.77, ci_upper = 3.93),  # oneway_anova_output.txt:825
    "University"             = list(n = 387, mean = 4.05, sd = 0.957, se = 0.049, ci_lower = 3.95, ci_upper = 4.14)   # oneway_anova_output.txt:826
  ),
  anova = list(
    ss_between = 247.347, df_between = 3, ms_between = 82.449, f_stat = 67.096, p_value = "<.001",  # oneway_anova_output.txt:833
    ss_within  = 2970.080, df_within  = 2417, ms_within  = 1.229,  # oneway_anova_output.txt:834
    ss_total   = 3217.428, df_total   = 2420   # oneway_anova_output.txt:835
  ),
  var_precision = list(mean = 2, sd = 3, se = 3, ci = 2)
)


# =============================================================================
# COMPARISON HELPERS
# =============================================================================

#' Compare per-group descriptives (n, mean, sd, se, ci_lower, ci_upper)
#'
#' @param group_stats Per-group named list from result$results$group_stats[[i]].
#' @param spss_desc Named list (group_label = list(n, mean, sd, se, ci_lower,
#'   ci_upper)). Entries with missing fields are skipped.
#' @param var_precision list(mean=, sd=, se=, ci=) of SPSS print precisions.
#' @param scenario Scenario label for failure messages.
#' @param is_weighted Whether this is a weighted scenario; determines N tier.
compare_descriptives <- function(group_stats, spss_desc, var_precision,
                                  scenario, is_weighted = FALSE) {
  for (lvl in names(spss_desc)) {
    expected <- spss_desc[[lvl]]
    actual   <- group_stats[[lvl]]
    if (is.null(actual)) {
      stop(sprintf("[%s] missing R-side group: %s", scenario, lvl), call. = FALSE)
    }

    # N: Spec(count) for unweighted; Display(0) for weighted
    if (!is.null(expected$n)) {
      actual_n <- if (is_weighted && !is.null(actual$weighted_n)) {
        actual$weighted_n
      } else {
        actual$n
      }
      if (is_weighted) {
        assert_spss(actual_n, expected$n,
                    tier = "display", precision = 0,
                    label = sprintf("[%s | %s] N (weighted, displayed)", scenario, lvl))
      } else {
        assert_spss_count(actual_n, expected$n,
                          label = sprintf("[%s | %s] N", scenario, lvl))
      }
    }

    if (!is.null(expected$mean)) {
      assert_spss(actual$mean, expected$mean,
                  tier = "display", precision = var_precision$mean,
                  label = sprintf("[%s | %s] mean", scenario, lvl))
    }
    if (!is.null(expected$sd)) {
      assert_spss(actual$sd, expected$sd,
                  tier = "display", precision = var_precision$sd,
                  label = sprintf("[%s | %s] sd", scenario, lvl))
    }
    if (!is.null(expected$se)) {
      assert_spss(actual$se, expected$se,
                  tier = "display", precision = var_precision$se,
                  label = sprintf("[%s | %s] se", scenario, lvl))
    }
    if (!is.null(expected$ci_lower)) {
      assert_spss(actual$ci_lower, expected$ci_lower,
                  tier = "display", precision = var_precision$ci,
                  label = sprintf("[%s | %s] CI lower", scenario, lvl))
    }
    if (!is.null(expected$ci_upper)) {
      assert_spss(actual$ci_upper, expected$ci_upper,
                  tier = "display", precision = var_precision$ci,
                  label = sprintf("[%s | %s] CI upper", scenario, lvl))
    }
  }
}


#' Compare the ANOVA table (SS / df / MS / F / p, three sources)
#'
#' @param anova_table Data frame from result$results$anova_table[[i]].
#'   Columns: Source, Sum_Squares, df, Mean_Square, F, p_value.
#' @param spss_anova Expected list with ss_between, df_between, ms_between,
#'   f_stat, p_value, ss_within, df_within, ms_within, ss_total, df_total.
#' @param scenario Label.
#' @param is_weighted Whether to treat df_within as Display(0) vs Spec.
compare_anova_table <- function(anova_table, spss_anova, scenario,
                                 is_weighted = FALSE) {

  # Between Groups
  bg <- anova_table[anova_table$Source == "Between Groups", , drop = FALSE]
  assert_spss(as.numeric(bg$Sum_Squares), spss_anova$ss_between,
              tier = "display", precision = 3,
              label = sprintf("[%s] SS Between", scenario))
  assert_spss_count(as.numeric(bg$df), spss_anova$df_between,
                    label = sprintf("[%s] df Between", scenario))
  assert_spss(as.numeric(bg$Mean_Square), spss_anova$ms_between,
              tier = "display", precision = 3,
              label = sprintf("[%s] MS Between", scenario))
  assert_spss(as.numeric(bg$F), spss_anova$f_stat,
              tier = "display", precision = 3,
              label = sprintf("[%s] F-statistic", scenario))
  assert_spss(as.numeric(bg$p_value), spss_anova$p_value,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] p-value", scenario))

  # Within Groups
  wg <- anova_table[anova_table$Source == "Within Groups", , drop = FALSE]
  assert_spss(as.numeric(wg$Sum_Squares), spss_anova$ss_within,
              tier = "display", precision = 3,
              label = sprintf("[%s] SS Within", scenario))
  # df_within: exact integer in both unweighted (n - k) and weighted
  # (floor(sum(w)) - k, SPSS ONEWAY convention).
  assert_spss_count(as.numeric(wg$df), spss_anova$df_within,
                    label = sprintf("[%s] df Within", scenario))
  assert_spss(as.numeric(wg$Mean_Square), spss_anova$ms_within,
              tier = "display", precision = 3,
              label = sprintf("[%s] MS Within", scenario))

  # Total row
  tot <- anova_table[anova_table$Source == "Total", , drop = FALSE]
  assert_spss(as.numeric(tot$Sum_Squares), spss_anova$ss_total,
              tier = "display", precision = 3,
              label = sprintf("[%s] SS Total", scenario))
  # df_total = df_between + df_within (integer in both cases).
  assert_spss_count(as.numeric(tot$df), spss_anova$df_total,
                    label = sprintf("[%s] df Total", scenario))
}


#' Compare Welch test (F, df1, df2, p)
compare_welch <- function(welch_result, spss_welch, scenario) {
  if (is.null(welch_result)) {
    stop(sprintf("[%s] R-side welch_result is NULL", scenario), call. = FALSE)
  }
  assert_spss(as.numeric(welch_result$statistic), spss_welch$f_stat,
              tier = "display", precision = 3,
              label = sprintf("[%s, Welch] F", scenario))
  assert_spss_count(as.numeric(welch_result$parameter[1]), spss_welch$df1,
                    label = sprintf("[%s, Welch] df1", scenario))
  assert_spss(as.numeric(welch_result$parameter[2]), spss_welch$df2,
              tier = "display", precision = 3,
              label = sprintf("[%s, Welch] df2", scenario))
  assert_spss(as.numeric(welch_result$p.value), spss_welch$p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s, Welch] p-value", scenario))
}


#' Convenience: extract the single-variable result row and helpers
extract_single <- function(result, var_name = NULL) {
  r <- result$results
  if (!is.null(var_name)) {
    r <- r[r$Variable == var_name, , drop = FALSE]
  } else if (nrow(r) > 1L) {
    r <- r[1, , drop = FALSE]
  }
  list(
    row         = r,
    group_stats = r$group_stats[[1]],
    anova_table = r$anova_table[[1]],
    welch       = r$welch_result[[1]]
  )
}

#' Extract one (region, variable) cell from a grouped result
extract_grouped_cell <- function(result, region, var_name = NULL) {
  r <- result$results
  sel <- r$region == region
  if (!is.null(var_name)) sel <- sel & r$Variable == var_name
  r <- r[sel, , drop = FALSE]
  if (nrow(r) != 1L) {
    stop(sprintf("extract_grouped_cell: expected 1 row, got %d", nrow(r)),
         call. = FALSE)
  }
  list(
    row         = r,
    group_stats = r$group_stats[[1]],
    anova_table = r$anova_table[[1]],
    welch       = r$welch_result[[1]]
  )
}

#' Compare one SPSS cell (descriptives, ANOVA table, Welch row if printed)
compare_oneway_cell <- function(cell, spss, scenario, is_weighted = FALSE) {
  compare_descriptives(cell$group_stats, spss$descriptives, spss$var_precision,
                       scenario, is_weighted = is_weighted)
  compare_anova_table(cell$anova_table, spss$anova, scenario,
                      is_weighted = is_weighted)
  if (!is.null(spss$welch)) compare_welch(cell$welch, spss$welch, scenario)
}

#' Compare every cell of a result; `spss` is keyed by region (SPLIT FILE) or,
#' for several dependent variables, by variable
compare_oneway_cells <- function(result, spss, scenario,
                                 by = c("region", "Variable"),
                                 is_weighted = FALSE) {
  by <- match.arg(by)
  for (key in names(spss)) {
    cell <- if (by == "region") {
      extract_grouped_cell(result, key)
    } else {
      extract_single(result, key)
    }
    compare_oneway_cell(cell, spss[[key]], sprintf("%s [%s]", scenario, key),
                        is_weighted = is_weighted)
  }
}


# =============================================================================
# DATA SETUP
# =============================================================================

data(survey_data, envir = environment())


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: life_satisfaction by education — matches SPSS", {
  result <- survey_data |> oneway_anova(life_satisfaction, group = education)
  s <- extract_single(result, "life_satisfaction")
  spss <- spss_values$test_1a_life_by_education

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "1a: life_sat by education", is_weighted = FALSE)
  compare_anova_table(s$anova_table, spss$anova,
                      "1a: life_sat by education", is_weighted = FALSE)
  compare_welch(s$welch, spss$welch, "1a: life_sat by education")
})

test_that("Test 1b: income by education — matches SPSS", {
  result <- survey_data |> oneway_anova(income, group = education)
  s <- extract_single(result, "income")
  spss <- spss_values$test_1b_income_by_education

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "1b: income by education", is_weighted = FALSE)
  compare_anova_table(s$anova_table, spss$anova,
                      "1b: income by education", is_weighted = FALSE)
  compare_welch(s$welch, spss$welch, "1b: income by education")
})

test_that("Test 1c: age by education — matches SPSS", {
  result <- survey_data |> oneway_anova(age, group = education)
  s <- extract_single(result, "age")
  spss <- spss_values$test_1c_age_by_education

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "1c: age by education", is_weighted = FALSE)
  compare_anova_table(s$anova_table, spss$anova,
                      "1c: age by education", is_weighted = FALSE)
  compare_welch(s$welch, spss$welch, "1c: age by education")
})

test_that("Test 1d: three trust variables by education — matches SPSS", {
  result <- survey_data |>
    oneway_anova(trust_government, trust_media, trust_science, group = education)
  compare_oneway_cells(result, spss_values$test_1d_trust_by_education,
                       "1d: trust by education", by = "Variable")
})

test_that("Tests 1e/1f: life_satisfaction and income by employment — matches SPSS", {
  r1e <- survey_data |> oneway_anova(life_satisfaction, group = employment)
  compare_oneway_cell(extract_single(r1e, "life_satisfaction"),
                      spss_values$test_1e_life_by_employment,
                      "1e: life_sat by employment")

  r1f <- survey_data |> oneway_anova(income, group = employment)
  compare_oneway_cell(extract_single(r1f, "income"),
                      spss_values$test_1f_income_by_employment,
                      "1f: income by employment")
})


# =============================================================================
# SCENARIO 2 — WEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 2a: life_satisfaction by education, weighted — matches SPSS", {
  result <- survey_data |>
    oneway_anova(life_satisfaction, group = education, weights = sampling_weight)
  s <- extract_single(result, "life_satisfaction")
  spss <- spss_values$test_2a_life_by_education_weighted

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "2a: weighted life_sat by education", is_weighted = TRUE)
  compare_anova_table(s$anova_table, spss$anova,
                      "2a: weighted life_sat by education", is_weighted = TRUE)
  compare_welch(s$welch, spss$welch, "2a: weighted life_sat by education")
})

test_that("Test 2b: income by education, weighted — matches SPSS", {
  result <- survey_data |>
    oneway_anova(income, group = education, weights = sampling_weight)
  s <- extract_single(result, "income")
  spss <- spss_values$test_2b_income_by_education_weighted

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "2b: weighted income by education", is_weighted = TRUE)
  compare_anova_table(s$anova_table, spss$anova,
                      "2b: weighted income by education", is_weighted = TRUE)
  compare_welch(s$welch, spss$welch, "2b: weighted income by education")
})

test_that("Test 2c: age by education, weighted — matches SPSS", {
  result <- survey_data |>
    oneway_anova(age, group = education, weights = sampling_weight)
  s <- extract_single(result, "age")
  spss <- spss_values$test_2c_age_by_education_weighted

  compare_descriptives(s$group_stats, spss$descriptives, spss$var_precision,
                       "2c: weighted age by education", is_weighted = TRUE)
  compare_anova_table(s$anova_table, spss$anova,
                      "2c: weighted age by education", is_weighted = TRUE)
  compare_welch(s$welch, spss$welch, "2c: weighted age by education")
})

test_that("Test 2d: three trust variables by education, weighted — matches SPSS", {
  result <- survey_data |>
    oneway_anova(trust_government, trust_media, trust_science, group = education,
                 weights = sampling_weight)
  compare_oneway_cells(result, spss_values$test_2d_trust_by_education_weighted,
                       "2d: weighted trust by education", by = "Variable",
                       is_weighted = TRUE)
})

test_that("Tests 2e/2f: life_satisfaction and income by employment, weighted — matches SPSS", {
  r2e <- survey_data |>
    oneway_anova(life_satisfaction, group = employment, weights = sampling_weight)
  compare_oneway_cell(extract_single(r2e, "life_satisfaction"),
                      spss_values$test_2e_life_by_employment_weighted,
                      "2e: weighted life_sat by employment", is_weighted = TRUE)

  r2f <- survey_data |>
    oneway_anova(income, group = employment, weights = sampling_weight)
  compare_oneway_cell(extract_single(r2f, "income"),
                      spss_values$test_2f_income_by_employment_weighted,
                      "2f: weighted income by employment", is_weighted = TRUE)
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: life_satisfaction by education, grouped by region — matches SPSS", {
  result <- survey_data |>
    group_by(region) |>
    oneway_anova(life_satisfaction, group = education)

  spss <- spss_values$test_3a_life_by_education_grouped
  for (rg in c("East", "West")) {
    cell <- extract_grouped_cell(result, rg)
    compare_descriptives(cell$group_stats, spss[[rg]]$descriptives,
                         spss[[rg]]$var_precision,
                         sprintf("3a: life_sat by education [%s]", rg),
                         is_weighted = FALSE)
    compare_anova_table(cell$anova_table, spss[[rg]]$anova,
                        sprintf("3a: life_sat by education [%s]", rg),
                        is_weighted = FALSE)
    compare_welch(cell$welch, spss[[rg]]$welch,
                  sprintf("3a: life_sat by education [%s]", rg))
  }
})

test_that("Tests 3b-3d: income, age by education and life_satisfaction by employment, grouped by region — matches SPSS", {
  by_region <- survey_data |> group_by(region)

  compare_oneway_cells(by_region |> oneway_anova(income, group = education),
                       spss_values$test_3b_income_by_education_grouped,
                       "3b: income by education")
  compare_oneway_cells(by_region |> oneway_anova(age, group = education),
                       spss_values$test_3c_age_by_education_grouped,
                       "3c: age by education")
  compare_oneway_cells(by_region |> oneway_anova(life_satisfaction, group = employment),
                       spss_values$test_3d_life_by_employment_grouped,
                       "3d: life_sat by employment")
})


# =============================================================================
# SCENARIO 4 — WEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 4a: life_satisfaction by education, weighted, grouped by region — matches SPSS", {
  result <- survey_data |>
    group_by(region) |>
    oneway_anova(life_satisfaction, group = education, weights = sampling_weight)

  spss <- spss_values$test_4a_life_by_education_weighted_grouped
  for (rg in c("East", "West")) {
    cell <- extract_grouped_cell(result, rg)
    compare_descriptives(cell$group_stats, spss[[rg]]$descriptives,
                         spss[[rg]]$var_precision,
                         sprintf("4a: weighted life_sat by education [%s]", rg),
                         is_weighted = TRUE)
    compare_anova_table(cell$anova_table, spss[[rg]]$anova,
                        sprintf("4a: weighted life_sat by education [%s]", rg),
                        is_weighted = TRUE)
    compare_welch(cell$welch, spss[[rg]]$welch,
                  sprintf("4a: weighted life_sat by education [%s]", rg))
  }
})

test_that("Tests 4b-4d: income, age by education and life_satisfaction by employment, weighted, grouped by region — matches SPSS", {
  by_region <- survey_data |> group_by(region)

  compare_oneway_cells(
    by_region |> oneway_anova(income, group = education, weights = sampling_weight),
    spss_values$test_4b_income_by_education_weighted_grouped,
    "4b: weighted income by education", is_weighted = TRUE)
  compare_oneway_cells(
    by_region |> oneway_anova(age, group = education, weights = sampling_weight),
    spss_values$test_4c_age_by_education_weighted_grouped,
    "4c: weighted age by education", is_weighted = TRUE)
  compare_oneway_cells(
    by_region |> oneway_anova(life_satisfaction, group = employment,
                              weights = sampling_weight),
    spss_values$test_4d_life_by_employment_weighted_grouped,
    "4d: weighted life_sat by employment", is_weighted = TRUE)
})


# =============================================================================
# AUXILIARY SCENARIOS
# =============================================================================

test_that("Test 5a: ONEWAY of the Tukey post-hoc run — matches SPSS", {
  # /STATISTICS DESCRIPTIVES HOMOGENEITY /POSTHOC=TUKEY: no Robust Tests
  result <- survey_data |> oneway_anova(life_satisfaction, group = education)
  compare_oneway_cell(extract_single(result, "life_satisfaction"),
                      spss_values$test_5a_life_by_education_posthoc_run,
                      "5a: life_sat by education (post-hoc run)")
})

test_that("Test 6a: 90% CI for life_satisfaction by education — matches SPSS", {
  result <- survey_data |>
    oneway_anova(life_satisfaction, group = education, conf.level = 0.90)
  compare_oneway_cell(extract_single(result, "life_satisfaction"),
                      spss_values$test_6a_life_by_education_90ci,
                      "6a: 90% CI life_sat")
})

test_that("Test 6b: 99% CI for life_satisfaction by education — matches SPSS", {
  result <- survey_data |>
    oneway_anova(life_satisfaction, group = education, conf.level = 0.99)
  compare_oneway_cell(extract_single(result, "life_satisfaction"),
                      spss_values$test_6b_life_by_education_99ci,
                      "6b: 99% CI life_sat")
})

test_that("Test 7: multiple variables (political_orientation, environmental_concern) — matches SPSS", {
  result <- survey_data |>
    oneway_anova(life_satisfaction, income, age,
                 political_orientation, environmental_concern,
                 group = education)

  # One row per variable, in the syntax order SPSS lists them in
  expect_identical(result$results$Variable,
                   c("life_satisfaction", "income", "age",
                     "political_orientation", "environmental_concern"))

  # Validate the two NEW variables (the other three duplicate Tests 1a-c)
  compare_oneway_cell(extract_single(result, "political_orientation"),
                      spss_values$test_7_political, "7: political_orientation")
  compare_oneway_cell(extract_single(result, "environmental_concern"),
                      spss_values$test_7_environmental, "7: environmental_concern")
})


# =============================================================================
# EDGE CASES
# =============================================================================

test_that("Edge case: error when grouping variable has < 2 levels", {
  d <- survey_data[survey_data$education == "Basic Secondary", , drop = FALSE]
  expect_error(
    oneway_anova(d, life_satisfaction, group = education),
    regexp = "at least 2"
  )
})

test_that("Edge case: missing values reduce per-group N exactly by the NAs", {
  d <- survey_data
  # Inject 5 NAs into "Basic Secondary" rows for life_satisfaction
  basic_idx <- which(d$education == "Basic Secondary" & !is.na(d$life_satisfaction))
  d$life_satisfaction[basic_idx[1:5]] <- NA

  base <- survey_data |> oneway_anova(life_satisfaction, group = education)
  red  <- d            |> oneway_anova(life_satisfaction, group = education)

  base_n <- base$results$group_stats[[1]][["Basic Secondary"]]$n
  red_n  <- red$results$group_stats[[1]][["Basic Secondary"]]$n
  assert_spss_count(red_n, base_n - 5L,
                    label = "missing-value edge case: N reduction by 5")
})


# =============================================================================
# S4a: ONEWAY under WEIGHT BY w_wide (SPSS 32, weights_parity_output.txt)
# =============================================================================
# w_wide = 0.35 + (id %% 10) * 0.30 (0.35-3.05) separates the weighted N from
# the number of cases. SPSS ONEWAY reports the weighted N per group; summary()
# did, but the Descriptives table of write_xlsx() exported the number of
# cases (809 instead of 1406). Not asserted: Levene df2 (SPSS
# 4110, levene_test() 4109.75), the Levene median / trimmed variants, the
# Total row, Minimum/Maximum and the homogeneous subsets.

spss_s4a <- list(
  # Descriptives: group, N, Mean, Std. Deviation, Std. Error, CI lower, CI upper
  desc = list(
    c("Basic Secondary", "1406", "3.20", "1.235", ".033", "3.14", "3.27"),  # weights_parity_output.txt:904
    c("Intermediate Secondary", "1027", "3.72", "1.107", ".035", "3.66", "3.79"),  # weights_parity_output.txt:906
    c("Academic Secondary", "1035", "3.83", "1.022", ".032", "3.77", "3.89"),  # weights_parity_output.txt:909
    c("University", "646", "4.03", ".960", ".038", "3.96", "4.11")   # weights_parity_output.txt:911
  ),
  levene_mean = c("45.255", "3", ".000"),  # weights_parity_output.txt:918 (df2 not asserted)
  # ANOVA: source, SS, df, MS, F, Sig.
  anova = list(
    c("Between Groups", "410.418", "3", "136.806", "110.720", ".000"),  # weights_parity_output.txt:929
    c("Within Groups", "5077.093", "4109", "1.236"),  # weights_parity_output.txt:930
    c("Total", "5487.511", "4112")   # weights_parity_output.txt:931
  ),
  welch = c("106.587", "3", "2067.945", ".000"),  # weights_parity_output.txt:938
  # Tukey HSD: I, J, Mean Difference, Std. Error, Sig., Lower, Upper
  tukey = list(
    c("Basic Secondary", "Intermediate Secondary", "-.521", ".046", ".000", "-.64", "-.40"),  # weights_parity_output.txt:950
    c("Basic Secondary", "Academic Secondary", "-.627", ".046", ".000", "-.74", "-.51"),  # weights_parity_output.txt:952
    c("Basic Secondary", "University", "-.829", ".053", ".000", "-.96", "-.69"),  # weights_parity_output.txt:954
    c("Intermediate Secondary", "Basic Secondary", ".521", ".046", ".000", ".40", ".64"),  # weights_parity_output.txt:955
    c("Intermediate Secondary", "Academic Secondary", "-.106", ".049", ".132", "-.23", ".02"),  # weights_parity_output.txt:957
    c("Intermediate Secondary", "University", "-.308", ".056", ".000", "-.45", "-.16"),  # weights_parity_output.txt:959
    c("Academic Secondary", "Basic Secondary", ".627", ".046", ".000", ".51", ".74"),  # weights_parity_output.txt:960
    c("Academic Secondary", "Intermediate Secondary", ".106", ".049", ".132", "-.02", ".23"),  # weights_parity_output.txt:962
    c("Academic Secondary", "University", "-.202", ".056", ".002", "-.35", "-.06"),  # weights_parity_output.txt:964
    c("University", "Basic Secondary", ".829", ".053", ".000", ".69", ".96"),  # weights_parity_output.txt:965
    c("University", "Intermediate Secondary", ".308", ".056", ".000", ".16", ".45"),  # weights_parity_output.txt:967
    c("University", "Academic Secondary", ".202", ".056", ".002", ".06", ".35")   # weights_parity_output.txt:969
  )
)

# Assert `actual` against the string SPSS printed (Display tier with the
# printed decimals; a printed ".000" p-value is the Spec sentinel "<.001")
assert_printed_s4a <- function(actual, printed, label, p_value = FALSE) {
  if (p_value && identical(printed, ".000")) {
    return(assert_spss(actual, "<.001", tier = "display", precision = 3,
                       what = "p_value", label = label))
  }
  decimals <- if (grepl(".", printed, fixed = TRUE)) {
    nchar(sub("^[^.]*[.]", "", printed))
  } else {
    0L
  }
  assert_spss(actual, as.numeric(printed), tier = "display",
              precision = decimals, what = if (p_value) "p_value" else NULL,
              label = label)
}

test_that("S4a: weighted ONEWAY matches SPSS WEIGHT BY, export included", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  ow <- oneway_anova(d, life_satisfaction, group = education, weights = w_wide)

  # Descriptives: the exported table (write_xlsx() sheet) and the
  # group statistics summary() prints
  exported <- .xp_tables(ow)$Descriptives
  gs <- ow$results$group_stats[[1]]
  cols <- c("n", "mean", "sd", "se", "ci_lower", "ci_upper")
  for (row in spss_s4a$desc) {
    x <- exported[exported$group == row[1], , drop = FALSE]
    expect_identical(nrow(x), 1L, label = sprintf("[S4a] export row %s", row[1]))
    for (j in seq_along(cols)) {
      lab <- sprintf("[S4a %s] %s", row[1], cols[j])
      if (cols[j] == "n") {
        assert_spss_count(x$n, as.integer(row[2]), paste(lab, "(export)"))
        assert_spss_count(gs[[row[1]]]$weighted_n, as.integer(row[2]),
                          paste(lab, "(summary)"))
      } else {
        assert_printed_s4a(x[[cols[j]]], row[j + 1], paste(lab, "(export)"))
        assert_printed_s4a(gs[[row[1]]][[cols[j]]], row[j + 1],
                           paste(lab, "(summary)"))
      }
    }
  }
  # the summary prints the same N
  out <- capture.output(print(summary(ow)))
  expect_true(any(grepl("Basic Secondary +1406", out)))

  lv <- levene_test(ow)$results
  assert_printed_s4a(lv$F_statistic, spss_s4a$levene_mean[1], "[S4a] Levene statistic")
  assert_spss_count(lv$df1, as.integer(spss_s4a$levene_mean[2]), "[S4a] Levene df1")
  assert_printed_s4a(lv$p_value, spss_s4a$levene_mean[3], "[S4a] Levene Sig.",
                     p_value = TRUE)

  at <- ow$results$anova_table[[1]]
  at_cols <- c("Sum_Squares", "df", "Mean_Square", "F", "p_value")
  for (row in spss_s4a$anova) {
    x <- at[at$Source == row[1], , drop = FALSE]
    for (j in seq_along(row)[-1]) {
      col <- at_cols[j - 1L]
      lab <- sprintf("[S4a %s] %s", row[1], col)
      if (col == "df") {
        assert_spss_count(as.numeric(x$df), as.integer(row[j]), lab)
      } else {
        assert_printed_s4a(as.numeric(x[[col]]), row[j], lab, p_value = col == "p_value")
      }
    }
  }

  wr <- ow$results$welch_result[[1]]
  assert_printed_s4a(unname(wr$statistic), spss_s4a$welch[1], "[S4a] Welch statistic")
  assert_spss_count(unname(wr$parameter[1]), as.integer(spss_s4a$welch[2]), "[S4a] Welch df1")
  assert_printed_s4a(unname(wr$parameter[2]), spss_s4a$welch[3], "[S4a] Welch df2")
  assert_printed_s4a(wr$p.value, spss_s4a$welch[4], "[S4a] Welch Sig.", p_value = TRUE)

  tk <- tukey_test(ow)$results
  for (row in spss_s4a$tukey) {
    fwd <- tk$Comparison == paste(row[1], "-", row[2])
    rev <- tk$Comparison == paste(row[2], "-", row[1])
    lab <- sprintf("[S4a Tukey %s vs %s]", row[1], row[2])
    x <- tk[fwd | rev, , drop = FALSE]
    expect_identical(nrow(x), 1L, label = paste(lab, "one row"))
    sign <- if (any(fwd)) 1 else -1
    assert_printed_s4a(sign * x$Estimate, row[3], paste(lab, "Mean Difference"))
    assert_printed_s4a(x$SE, row[4], paste(lab, "Std. Error"))
    assert_printed_s4a(x$p_adjusted, row[5], paste(lab, "Sig."), p_value = TRUE)
    assert_printed_s4a(if (any(fwd)) x$conf_low else -x$conf_high, row[6],
                       paste(lab, "Lower Bound"))
    assert_printed_s4a(if (any(fwd)) x$conf_high else -x$conf_low, row[7],
                       paste(lab, "Upper Bound"))
  }
})

test_that("unweighted oneway_anova export keeps the number of cases as N", {
  ow <- oneway_anova(survey_data, life_satisfaction, group = education)
  exported <- .xp_tables(ow)$Descriptives
  expect_identical(as.integer(exported$n), c(809L, 618L, 607L, 387L))
})


# =============================================================================
# NOTE — VALIDATION GAPS
# =============================================================================
# 1. Brown-Forsythe statistic: SPSS prints it; mariposa does not expose it
#    on result$results. Adding it to the output (and to welch_result or a new
#    brown_forsythe field) would close this gap. Phase 2 work.
# 2. Effect sizes (eta², epsilon², omega²): the reference ONEWAY syntax does
#    not request them, so SPSS does not print them; mariposa computes them.
#    They are R-only here and not validated against SPSS. The values are
#    exposed on result$results$eta_squared / epsilon_squared / omega_squared
#    if needed for Tier-4 snapshot tests later.
# 3. ANOVA Total Mean_Square: SPSS leaves blank; mariposa likewise stores "".
#    No assertion needed.
# =============================================================================


# =============================================================================
# SPSS 32 ONEWAY runs of 2026-12-25 — data-driven
# =============================================================================
# Every value of the Descriptives (per group), Tests of Homogeneity of
# Variances (based on mean and on median), ANOVA and Welch tables, as
# printed (strings; Display tier with the printed decimals). Not computed
# by oneway_anova() / levene_test(): the Total row and Minimum / Maximum of
# the Descriptives, Levene "based on median and with adjusted df" and
# "based on trimmed mean", the Brown-Forsythe robust test and the
# homogeneous subsets.
#
# desc: group, N, Mean, SD, SE, CI lower, CI upper
# levene: center -> F, df1, df2, Sig.
# anova: source, SS, df, MS, F, Sig.
spss_oneway32 <- list(
  S9a = list(
    data = "survey_data", dv = "life_satisfaction", group = "education",
    weights = NULL,
    desc = list(
      c("Basic Secondary", "809", "3.20", "1.243", ".044", "3.12", "3.29"),       # reference_gaps_output.txt:38
      c("Intermediate Secondary", "618", "3.70", "1.112", ".045", "3.61", "3.79"), # reference_gaps_output.txt:40
      c("Academic Secondary", "607", "3.85", ".998", ".041", "3.77", "3.93"),     # reference_gaps_output.txt:43
      c("University", "387", "4.05", ".957", ".049", "3.95", "4.14")              # reference_gaps_output.txt:45
    ),
    levene = list(mean = c("31.634", "3", "2417", ".000"),    # reference_gaps_output.txt:52
                  median = c("22.625", "3", "2417", ".000")), # reference_gaps_output.txt:53
    anova = list(
      c("Between Groups", "247.347", "3", "82.449", "67.096", ".000"),  # reference_gaps_output.txt:63
      c("Within Groups", "2970.080", "2417", "1.229"),                  # reference_gaps_output.txt:64
      c("Total", "3217.428", "2420")                                    # reference_gaps_output.txt:65
    ),
    welch = c("64.489", "3", "1229.456", ".000")                        # reference_gaps_output.txt:72
  ),
  # ONEWAY y BY g /STATISTICS=HOMOGENEITY under WEIGHT BY w (integer weights)
  X7 = list(
    data = "levene_med", dv = "y", group = "g", weights = "w",
    desc = list(),
    levene = list(mean = c("15.279", "2", "181", ".000"),     # audit_checks_output.txt:436
                  median = c("13.399", "2", "181", ".000")),  # audit_checks_output.txt:437
    anova = list(
      c("Between Groups", "2190.828", "2", "1095.414", "41.620", ".000"),  # audit_checks_output.txt:446
      c("Within Groups", "4763.762", "181", "26.319"),                     # audit_checks_output.txt:447
      c("Total", "6954.590", "183")                                        # audit_checks_output.txt:448
    ),
    welch = NULL
  ),
  # S4a (asserted above) adds here the Levene df2 and the median-based row
  S4a = list(
    data = "survey_data", dv = "life_satisfaction", group = "education",
    weights = "w_wide",
    desc = list(),
    levene = list(mean = c("45.255", "3", "4110", ".000"),     # weights_parity_output.txt:918
                  median = c("32.501", "3", "4110", ".000")),  # weights_parity_output.txt:919
    anova = list(),
    welch = NULL
  )
)

oneway32_data <- function(name) {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  if (name == "levene_med") {
    d <- read.csv(test_path("..", "spss_reference", "data", "audit", "levene_med.csv"))
  }
  d
}

assert_oneway32 <- function(id) {
  s <- spss_oneway32[[id]]
  d <- oneway32_data(s$data)
  args <- list(d, as.name(s$dv), group = as.name(s$group))
  if (!is.null(s$weights)) args$weights <- as.name(s$weights)
  ow <- do.call(oneway_anova, args)

  gs <- ow$results$group_stats[[1]]
  cols <- c("n", "mean", "sd", "se", "ci_lower", "ci_upper")
  for (row in s$desc) {
    st <- gs[[row[1]]]
    for (j in seq_along(cols)) {
      v <- if (cols[j] == "n" && !is.null(st$weighted_n)) st$weighted_n else st[[cols[j]]]
      assert_spss_printed(v, row[j + 1], sprintf("[%s %s] %s", id, row[1], cols[j]))
    }
  }

  for (ctr in names(s$levene)) {
    lv <- levene_test(ow, center = ctr)$results
    e <- s$levene[[ctr]]
    lab <- sprintf("[%s] Levene based on %s", id, ctr)
    assert_spss_printed(lv$F_statistic, e[1], paste(lab, "statistic"))
    assert_spss_printed(lv$df1, e[2], paste(lab, "df1"))
    assert_spss_printed(lv$df2, e[3], paste(lab, "df2"))
    assert_spss_printed(lv$p_value, e[4], paste(lab, "Sig."), what = "p_value")
  }

  at <- ow$results$anova_table[[1]]
  at_cols <- c("Sum_Squares", "df", "Mean_Square", "F", "p_value")
  for (row in s$anova) {
    x <- at[at$Source == row[1], , drop = FALSE]
    for (j in seq_along(row)[-1]) {
      col <- at_cols[j - 1L]
      assert_spss_printed(as.numeric(x[[col]]), row[j],
                          sprintf("[%s %s] %s", id, row[1], col),
                          what = if (col == "p_value") "p_value")
    }
  }

  if (!is.null(s$welch)) {
    wr <- ow$results$welch_result[[1]]
    assert_spss_printed(unname(wr$statistic), s$welch[1], sprintf("[%s] Welch statistic", id))
    assert_spss_printed(unname(wr$parameter[1]), s$welch[2], sprintf("[%s] Welch df1", id))
    assert_spss_printed(unname(wr$parameter[2]), s$welch[3], sprintf("[%s] Welch df2", id))
    assert_spss_printed(wr$p.value, s$welch[4], sprintf("[%s] Welch Sig.", id),
                        what = "p_value")
  }
  invisible(ow)
}

test_that("SPSS 32 S9a: unweighted ONEWAY with Levene (k = 4) and Welch", {
  assert_oneway32("S9a")
})

test_that("SPSS 32 X7: weighted ONEWAY (integer weights) Levene and ANOVA", {
  assert_oneway32("X7")
})

test_that("SPSS 32 S4a: weighted Levene df2 and the median-based Levene test", {
  assert_oneway32("S4a")
})
