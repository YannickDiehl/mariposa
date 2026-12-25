# =============================================================================
# chi_square — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::chi_square() against SPSS Statistics 32
#          CROSSTABS /STATISTICS=CHISQ PHI GAMMA.
# Reference syntax:  tests/spss_reference/syntax/chi_squared_test.sps
# Reference output:  tests/spss_reference/outputs/chi_squared_output.txt
#
# Scenarios: Tests 1a-1c unweighted, 2a-2c weighted (WEIGHT BY
# sampling_weight), 3a-3b SPLIT FILE by region, 4a-4b weighted and split.
#
# Asserted per table, every value SPSS prints that mariposa reports:
#   Crosstabulation  every cell, the row and column totals, the grand total
#   Chi-Square Tests Pearson chi-square, df, Sig.; Continuity Correction and
#                    its Sig. (2 x 2); Fisher's Exact Test two-sided Sig.
#                    (2 x 2, via fisher_test()); N of Valid Cases; the minimum
#                    expected count (footnote a)
#   Symmetric        Phi, Cramer's V and their Sig.; Gamma, its Approximate T
#   Measures         and Sig. (T = gamma / ASE0, recovered from mariposa's
#                    ASE0-based p-value)
# Not asserted (mariposa does not report them): Likelihood Ratio,
# Linear-by-Linear Association, the one-sided Fisher Sig. and the gamma
# Asymptotic Standard Error not assuming the null hypothesis (ASE1).
#
# Weighted cells: CROSSTABS with WEIGHT BY rounds every cell (/COUNT ROUND
# CELL), so the observed table, the totals, N, the expected counts and every
# statistic are computed from the rounded cells. Weighted counts are asserted
# at Display precision 0 (Charter §5, n from weighted data). Statistics and
# p-values at the 3 decimals SPSS prints, the minimum expected count at 2.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


spss_values <- list(

  # ---- Test 1a: unweighted gender x region (2 x 2) --------------------------
  t1a = list(
    observed = rbind(
      Male = c(East = 238, West = 956),  # chi_squared_output.txt:13
      Female = c(East = 247, West = 1059)),  # chi_squared_output.txt:14
    row_totals = c(Male = 1194, Female = 1306),  # chi_squared_output.txt:13-14
    col_totals = c(East = 485, West = 2015),  # chi_squared_output.txt:15
    total = 2500L,  # chi_squared_output.txt:15
    chi_squared = 0.415, df = 1L, p = 0.519,  # chi_squared_output.txt:20
    continuity = 0.353, continuity_p = 0.553,  # chi_squared_output.txt:21
    fisher_p = 0.544,  # chi_squared_output.txt:23 (two-sided; one-sided .276 not asserted)
    n = 2500L,  # chi_squared_output.txt:25
    min_expected = 231.64,  # chi_squared_output.txt:26
    phi = 0.013, phi_p = 0.519,  # chi_squared_output.txt:32
    cramers_v = 0.013, cramers_v_p = 0.519,  # chi_squared_output.txt:33
    gamma = 0.033, gamma_t = 0.644, gamma_p = 0.520  # chi_squared_output.txt:34 (ASE .051 not asserted)
  ),

  # ---- Test 1b: unweighted education x employment (4 x 5) -------------------
  t1b = list(
    observed = rbind(
      `Basic Secondary` = c(Student = 0, Employed = 571, Unemployed = 65, Retired = 171, Other = 34),  # chi_squared_output.txt:49
      `Intermediate Secondary` = c(Student = 0, Employed = 412, Unemployed = 51, Retired = 137, Other = 29),  # chi_squared_output.txt:50
      `Academic Secondary` = c(Student = 44, Employed = 366, Unemployed = 44, Retired = 145, Other = 32),  # chi_squared_output.txt:51
      University = c(Student = 34, Employed = 251, Unemployed = 22, Retired = 72, Other = 20)),  # chi_squared_output.txt:52
    row_totals = c(`Basic Secondary` = 841, `Intermediate Secondary` = 629, `Academic Secondary` = 631, University = 399),  # chi_squared_output.txt:49-52
    col_totals = c(Student = 78, Employed = 1600, Unemployed = 182, Retired = 525, Other = 115),  # chi_squared_output.txt:53
    total = 2500L,  # chi_squared_output.txt:53
    chi_squared = 125.867, df = 12L, p = "<.001",  # chi_squared_output.txt:58
    n = 2500L,  # chi_squared_output.txt:61
    min_expected = 12.45,  # chi_squared_output.txt:62
    phi = 0.224, phi_p = "<.001",  # chi_squared_output.txt:67
    cramers_v = 0.130, cramers_v_p = "<.001",  # chi_squared_output.txt:68
    gamma = -0.065, gamma_t = -2.321, gamma_p = 0.020  # chi_squared_output.txt:69 (ASE .028 not asserted)
  ),

  # ---- Test 1c: unweighted gender x education (2 x 4) -----------------------
  t1c = list(
    observed = rbind(
      Male = c(`Basic Secondary` = 401, `Intermediate Secondary` = 289, `Academic Secondary` = 320, University = 184),  # chi_squared_output.txt:84
      Female = c(`Basic Secondary` = 440, `Intermediate Secondary` = 340, `Academic Secondary` = 311, University = 215)),  # chi_squared_output.txt:85
    row_totals = c(Male = 1194, Female = 1306),  # chi_squared_output.txt:84-85
    col_totals = c(`Basic Secondary` = 841, `Intermediate Secondary` = 629, `Academic Secondary` = 631, University = 399),  # chi_squared_output.txt:86
    total = 2500L,  # chi_squared_output.txt:86
    chi_squared = 3.470, df = 3L, p = 0.325,  # chi_squared_output.txt:91
    n = 2500L,  # chi_squared_output.txt:94
    min_expected = 190.56,  # chi_squared_output.txt:95
    phi = 0.037, phi_p = 0.325,  # chi_squared_output.txt:100
    cramers_v = 0.037, cramers_v_p = 0.325,  # chi_squared_output.txt:101
    gamma = -0.008, gamma_t = -0.272, gamma_p = 0.786  # chi_squared_output.txt:102 (ASE .030 not asserted)
  ),

  # ---- Test 2a: weighted gender x region ------------------------------------
  t2a = list(
    observed = rbind(
      Male = c(East = 249, West = 945),  # chi_squared_output.txt:119
      Female = c(East = 260, West = 1062)),  # chi_squared_output.txt:120
    row_totals = c(Male = 1194, Female = 1322),  # chi_squared_output.txt:119-120
    col_totals = c(East = 509, West = 2007),  # chi_squared_output.txt:121
    total = 2516L,  # chi_squared_output.txt:121
    chi_squared = 0.548, df = 1L, p = 0.459,  # chi_squared_output.txt:126
    continuity = 0.477, continuity_p = 0.490,  # chi_squared_output.txt:127
    fisher_p = 0.487,  # chi_squared_output.txt:129 (two-sided; one-sided .245 not asserted)
    n = 2516L,  # chi_squared_output.txt:131
    min_expected = 241.55,  # chi_squared_output.txt:132
    phi = 0.015, phi_p = 0.459,  # chi_squared_output.txt:138
    cramers_v = 0.015, cramers_v_p = 0.459,  # chi_squared_output.txt:139
    gamma = 0.037, gamma_t = 0.739, gamma_p = 0.460  # chi_squared_output.txt:140 (ASE .050 not asserted)
  ),

  # ---- Test 2b: weighted education x employment -----------------------------
  t2b = list(
    observed = rbind(
      `Basic Secondary` = c(Student = 0, Employed = 573, Unemployed = 66, Retired = 175, Other = 34),  # chi_squared_output.txt:155
      `Intermediate Secondary` = c(Student = 0, Employed = 420, Unemployed = 52, Retired = 139, Other = 29),  # chi_squared_output.txt:156
      `Academic Secondary` = c(Student = 46, Employed = 370, Unemployed = 45, Retired = 149, Other = 33),  # chi_squared_output.txt:157
      University = c(Student = 34, Employed = 240, Unemployed = 21, Retired = 72, Other = 20)),  # chi_squared_output.txt:158
    row_totals = c(`Basic Secondary` = 848, `Intermediate Secondary` = 640, `Academic Secondary` = 643, University = 387),  # chi_squared_output.txt:155-158
    col_totals = c(Student = 80, Employed = 1603, Unemployed = 184, Retired = 535, Other = 116),  # chi_squared_output.txt:159
    total = 2518L,  # chi_squared_output.txt:159
    chi_squared = 130.696, df = 12L, p = "<.001",  # chi_squared_output.txt:164
    n = 2518L,  # chi_squared_output.txt:167
    min_expected = 12.30,  # chi_squared_output.txt:168
    phi = 0.228, phi_p = "<.001",  # chi_squared_output.txt:173
    cramers_v = 0.132, cramers_v_p = "<.001",  # chi_squared_output.txt:174
    gamma = -0.062, gamma_t = -2.212, gamma_p = 0.027  # chi_squared_output.txt:175 (ASE .028 not asserted)
  ),

  # ---- Test 2c: weighted gender x education ---------------------------------
  t2c = list(
    observed = rbind(
      Male = c(`Basic Secondary` = 402, `Intermediate Secondary` = 291, `Academic Secondary` = 326, University = 176),  # chi_squared_output.txt:190
      Female = c(`Basic Secondary` = 447, `Intermediate Secondary` = 350, `Academic Secondary` = 316, University = 209)),  # chi_squared_output.txt:191
    row_totals = c(Male = 1195, Female = 1322),  # chi_squared_output.txt:190-191
    col_totals = c(`Basic Secondary` = 849, `Intermediate Secondary` = 641, `Academic Secondary` = 642, University = 385),  # chi_squared_output.txt:192
    total = 2517L,  # chi_squared_output.txt:192
    chi_squared = 4.403, df = 3L, p = 0.221,  # chi_squared_output.txt:197
    n = 2517L,  # chi_squared_output.txt:200
    min_expected = 182.79,  # chi_squared_output.txt:201
    phi = 0.042, phi_p = 0.221,  # chi_squared_output.txt:206
    cramers_v = 0.042, cramers_v_p = 0.221,  # chi_squared_output.txt:207
    gamma = -0.011, gamma_t = -0.375, gamma_p = 0.708  # chi_squared_output.txt:208 (ASE .030 not asserted)
  ),

  # ---- Test 3a: unweighted gender x education, SPLIT FILE region ------------
  t3a = list(
    East = list(
      observed = rbind(
        Male = c(`Basic Secondary` = 82, `Intermediate Secondary` = 60, `Academic Secondary` = 59, University = 37),  # chi_squared_output.txt:225
        Female = c(`Basic Secondary` = 88, `Intermediate Secondary` = 61, `Academic Secondary` = 56, University = 42)),  # chi_squared_output.txt:226
      row_totals = c(Male = 238, Female = 247),  # chi_squared_output.txt:225-226
      col_totals = c(`Basic Secondary` = 170, `Intermediate Secondary` = 121, `Academic Secondary` = 115, University = 79),  # chi_squared_output.txt:227
      total = 485L,  # chi_squared_output.txt:227
      chi_squared = 0.448, df = 3L, p = 0.930,  # chi_squared_output.txt:235
      n = 485L,  # chi_squared_output.txt:238
      min_expected = 38.77,  # chi_squared_output.txt:243
      phi = 0.030, phi_p = 0.930,  # chi_squared_output.txt:249
      cramers_v = 0.030, cramers_v_p = 0.930,  # chi_squared_output.txt:250
      gamma = -0.006, gamma_t = -0.088, gamma_p = 0.930  # chi_squared_output.txt:251 (ASE .069 not asserted)
    ),
    West = list(
      observed = rbind(
        Male = c(`Basic Secondary` = 319, `Intermediate Secondary` = 229, `Academic Secondary` = 261, University = 147),  # chi_squared_output.txt:228
        Female = c(`Basic Secondary` = 352, `Intermediate Secondary` = 279, `Academic Secondary` = 255, University = 173)),  # chi_squared_output.txt:229
      row_totals = c(Male = 956, Female = 1059),  # chi_squared_output.txt:228-229
      col_totals = c(`Basic Secondary` = 671, `Intermediate Secondary` = 508, `Academic Secondary` = 516, University = 320),  # chi_squared_output.txt:230
      total = 2015L,  # chi_squared_output.txt:230
      chi_squared = 3.471, df = 3L, p = 0.325,  # chi_squared_output.txt:239
      n = 2015L,  # chi_squared_output.txt:242
      min_expected = 151.82,  # chi_squared_output.txt:244
      phi = 0.042, phi_p = 0.325,  # chi_squared_output.txt:253
      cramers_v = 0.042, cramers_v_p = 0.325,  # chi_squared_output.txt:254
      gamma = -0.009, gamma_t = -0.273, gamma_p = 0.785  # chi_squared_output.txt:255 (ASE .034 not asserted)
    )
  ),

  # ---- Test 3b: unweighted gender x employment, SPLIT FILE region -----------
  t3b = list(
    East = list(
      observed = rbind(
        Male = c(Student = 7, Employed = 145, Unemployed = 16, Retired = 55, Other = 15),  # chi_squared_output.txt:270
        Female = c(Student = 4, Employed = 166, Unemployed = 15, Retired = 56, Other = 6)),  # chi_squared_output.txt:271
      row_totals = c(Male = 238, Female = 247),  # chi_squared_output.txt:270-271
      col_totals = c(Student = 11, Employed = 311, Unemployed = 31, Retired = 111, Other = 21),  # chi_squared_output.txt:272
      total = 485L,  # chi_squared_output.txt:272
      chi_squared = 5.970, df = 4L, p = 0.201,  # chi_squared_output.txt:280
      n = 485L,  # chi_squared_output.txt:283
      min_expected = 5.40,  # chi_squared_output.txt:288
      phi = 0.111, phi_p = 0.201,  # chi_squared_output.txt:294
      cramers_v = 0.111, cramers_v_p = 0.201,  # chi_squared_output.txt:295
      gamma = -0.093, gamma_t = -1.105, gamma_p = 0.269  # chi_squared_output.txt:296 (ASE .084 not asserted)
    ),
    West = list(
      observed = rbind(
        Male = c(Student = 29, Employed = 605, Unemployed = 68, Retired = 201, Other = 53),  # chi_squared_output.txt:273
        Female = c(Student = 38, Employed = 684, Unemployed = 83, Retired = 213, Other = 41)),  # chi_squared_output.txt:274
      row_totals = c(Male = 956, Female = 1059),  # chi_squared_output.txt:273-274
      col_totals = c(Student = 67, Employed = 1289, Unemployed = 151, Retired = 414, Other = 94),  # chi_squared_output.txt:275
      total = 2015L,  # chi_squared_output.txt:275
      chi_squared = 4.166, df = 4L, p = 0.384,  # chi_squared_output.txt:284
      n = 2015L,  # chi_squared_output.txt:287
      min_expected = 31.79,  # chi_squared_output.txt:289
      phi = 0.045, phi_p = 0.384,  # chi_squared_output.txt:298
      cramers_v = 0.045, cramers_v_p = 0.384,  # chi_squared_output.txt:299
      gamma = -0.053, gamma_t = -1.294, gamma_p = 0.196  # chi_squared_output.txt:300 (ASE .041 not asserted)
    )
  ),

  # ---- Test 4a: weighted gender x education, SPLIT FILE region --------------
  t4a = list(
    East = list(
      observed = rbind(
        Male = c(`Basic Secondary` = 83, `Intermediate Secondary` = 63, `Academic Secondary` = 64, University = 39),  # chi_squared_output.txt:317
        Female = c(`Basic Secondary` = 92, `Intermediate Secondary` = 66, `Academic Secondary` = 59, University = 43)),  # chi_squared_output.txt:318
      row_totals = c(Male = 249, Female = 260),  # chi_squared_output.txt:317-318
      col_totals = c(`Basic Secondary` = 175, `Intermediate Secondary` = 129, `Academic Secondary` = 123, University = 82),  # chi_squared_output.txt:319
      total = 509L,  # chi_squared_output.txt:319
      chi_squared = 0.694, df = 3L, p = 0.875,  # chi_squared_output.txt:327
      n = 509L,  # chi_squared_output.txt:330
      min_expected = 40.11,  # chi_squared_output.txt:335
      phi = 0.037, phi_p = 0.875,  # chi_squared_output.txt:341
      cramers_v = 0.037, cramers_v_p = 0.875,  # chi_squared_output.txt:342
      gamma = -0.026, gamma_t = -0.392, gamma_p = 0.695  # chi_squared_output.txt:343 (ASE .067 not asserted)
    ),
    West = list(
      observed = rbind(
        Male = c(`Basic Secondary` = 318, `Intermediate Secondary` = 228, `Academic Secondary` = 262, University = 137),  # chi_squared_output.txt:320
        Female = c(`Basic Secondary` = 355, `Intermediate Secondary` = 284, `Academic Secondary` = 257, University = 166)),  # chi_squared_output.txt:321
      row_totals = c(Male = 945, Female = 1062),  # chi_squared_output.txt:320-321
      col_totals = c(`Basic Secondary` = 673, `Intermediate Secondary` = 512, `Academic Secondary` = 519, University = 303),  # chi_squared_output.txt:322
      total = 2007L,  # chi_squared_output.txt:322
      chi_squared = 4.176, df = 3L, p = 0.243,  # chi_squared_output.txt:331
      n = 2007L,  # chi_squared_output.txt:334
      min_expected = 142.67,  # chi_squared_output.txt:336
      phi = 0.046, phi_p = 0.243,  # chi_squared_output.txt:345
      cramers_v = 0.046, cramers_v_p = 0.243,  # chi_squared_output.txt:346
      gamma = -0.009, gamma_t = -0.255, gamma_p = 0.799  # chi_squared_output.txt:347 (ASE .034 not asserted)
    )
  ),

  # ---- Test 4b: weighted gender x employment, SPLIT FILE region -------------
  t4b = list(
    East = list(
      observed = rbind(
        Male = c(Student = 7, Employed = 149, Unemployed = 17, Retired = 61, Other = 15),  # chi_squared_output.txt:362
        Female = c(Student = 4, Employed = 172, Unemployed = 16, Retired = 61, Other = 6)),  # chi_squared_output.txt:363
      row_totals = c(Male = 249, Female = 259),  # chi_squared_output.txt:362-363
      col_totals = c(Student = 11, Employed = 321, Unemployed = 33, Retired = 122, Other = 21),  # chi_squared_output.txt:364
      total = 508L,  # chi_squared_output.txt:364
      chi_squared = 6.159, df = 4L, p = 0.188,  # chi_squared_output.txt:372
      n = 508L,  # chi_squared_output.txt:375
      min_expected = 5.39,  # chi_squared_output.txt:380
      phi = 0.110, phi_p = 0.188,  # chi_squared_output.txt:386
      cramers_v = 0.110, cramers_v_p = 0.188,  # chi_squared_output.txt:387
      gamma = -0.099, gamma_t = -1.214, gamma_p = 0.225  # chi_squared_output.txt:388 (ASE .081 not asserted)
    ),
    West = list(
      observed = rbind(
        Male = c(Student = 29, Employed = 599, Unemployed = 66, Retired = 199, Other = 53),  # chi_squared_output.txt:365
        Female = c(Student = 40, Employed = 683, Unemployed = 85, Retired = 212, Other = 41)),  # chi_squared_output.txt:366
      row_totals = c(Male = 946, Female = 1061),  # chi_squared_output.txt:365-366
      col_totals = c(Student = 69, Employed = 1282, Unemployed = 151, Retired = 411, Other = 94),  # chi_squared_output.txt:367
      total = 2007L,  # chi_squared_output.txt:367
      chi_squared = 5.018, df = 4L, p = 0.285,  # chi_squared_output.txt:376
      n = 2007L,  # chi_squared_output.txt:379
      min_expected = 32.52,  # chi_squared_output.txt:381
      phi = 0.050, phi_p = 0.285,  # chi_squared_output.txt:390
      cramers_v = 0.050, cramers_v_p = 0.285,  # chi_squared_output.txt:391
      gamma = -0.054, gamma_t = -1.336, gamma_p = 0.182  # chi_squared_output.txt:392 (ASE .041 not asserted)
    )
  )
)


data(survey_data, envir = environment())


# -----------------------------------------------------------------------------
# Helper: assert one chi_square() result row against one SPSS block.
# Every field present in `spss` is asserted; `weighted` switches counts from
# exact (Spec) to Display precision 0 (Charter §5: n from weighted data).
# -----------------------------------------------------------------------------
assert_chi_row <- function(res, spss, label, weighted = FALSE) {
  assert_n <- function(actual, expected, what) {
    if (weighted) {
      assert_spss(actual, expected, tier = "display", precision = 0,
                  label = sprintf("%s %s", label, what))
    } else {
      assert_spss_count(actual, expected, label = sprintf("%s %s", label, what))
    }
  }

  obs <- res$observed[[1]]
  expect_identical(dimnames(obs)[[1]], rownames(spss$observed),
                   label = sprintf("%s row category order", label))
  expect_identical(dimnames(obs)[[2]], colnames(spss$observed),
                   label = sprintf("%s column category order", label))
  for (i in seq_len(nrow(spss$observed))) {
    for (j in seq_len(ncol(spss$observed))) {
      assert_n(as.numeric(obs[i, j]), spss$observed[i, j],
               sprintf("observed [%s, %s]", rownames(spss$observed)[i],
                       colnames(spss$observed)[j]))
    }
  }
  for (rn in names(spss$row_totals)) {
    assert_n(sum(obs[rn, ]), spss$row_totals[[rn]], sprintf("row total %s", rn))
  }
  for (cn in names(spss$col_totals)) {
    assert_n(sum(obs[, cn]), spss$col_totals[[cn]], sprintf("column total %s", cn))
  }
  assert_n(sum(obs), spss$total, "grand total")

  assert_n(as.numeric(res$n), spss$n, "N of valid cases")
  assert_spss_count(as.numeric(res$df), spss$df, label = sprintf("%s df", label))

  assert_spss(min(res$expected[[1]]), spss$min_expected,
              tier = "display", precision = 2,
              label = sprintf("%s minimum expected count", label))

  stats <- c(chi_squared = "chi_squared", phi = "phi",
             cramers_v = "cramers_v", gamma = "gamma")
  for (key in names(stats)) {
    assert_spss(as.numeric(res[[stats[[key]]]]), spss[[key]],
                tier = "display", precision = 3,
                label = sprintf("%s %s", label, key))
  }

  pvals <- c(p = "p_value", phi_p = "phi_p_value",
             cramers_v_p = "cramers_v_p_value", gamma_p = "gamma_p_value")
  for (key in names(pvals)) {
    assert_spss(as.numeric(res[[pvals[[key]]]]), spss[[key]],
                tier = "display", precision = 3, what = "p_value",
                label = sprintf("%s %s", label, key))
  }

  # Approximate T of gamma = gamma / ASE0; the p-value is 2 * pnorm(-|T|).
  gamma_t <- sign(as.numeric(res$gamma)) *
    stats::qnorm(as.numeric(res$gamma_p_value) / 2, lower.tail = FALSE)
  assert_spss(gamma_t, spss$gamma_t, tier = "display", precision = 3,
              label = sprintf("%s gamma approximate T", label))
}

# Continuity Correction and Fisher's Exact Test rows (2 x 2 tables only).
assert_chi_2x2_rows <- function(data, spss, label, weighted = FALSE) {
  cc <- if (weighted) {
    chi_square(data, gender, region, weights = sampling_weight, correct = TRUE)
  } else {
    chi_square(data, gender, region, correct = TRUE)
  }
  cc <- cc$results[1, ]
  assert_spss(as.numeric(cc$chi_squared), spss$continuity, tier = "display",
              precision = 3, label = sprintf("%s continuity correction", label))
  assert_spss(as.numeric(cc$p_value), spss$continuity_p, tier = "display",
              precision = 3, what = "p_value",
              label = sprintf("%s continuity correction p", label))

  ft <- if (weighted) {
    fisher_test(data, gender, region, weights = sampling_weight)
  } else {
    fisher_test(data, gender, region)
  }
  assert_spss(as.numeric(ft$results$p_value[1]), spss$fisher_p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("%s Fisher's exact test (2-sided)", label))
}


# -----------------------------------------------------------------------------
# Ungrouped scenarios
# -----------------------------------------------------------------------------

test_that("Test 1a: chi_square gender × region unweighted — matches SPSS", {
  r <- survey_data |> chi_square(gender, region)
  assert_chi_row(r$results[1, ], spss_values$t1a, "[1a]")
  assert_chi_2x2_rows(survey_data, spss_values$t1a, "[1a]")
})


test_that("Test 1b: chi_square education × employment unweighted — matches SPSS", {
  r <- survey_data |> chi_square(education, employment)
  assert_chi_row(r$results[1, ], spss_values$t1b, "[1b]")
})


test_that("Test 1c: chi_square gender × education unweighted — matches SPSS", {
  r <- survey_data |> chi_square(gender, education)
  assert_chi_row(r$results[1, ], spss_values$t1c, "[1c]")
})


test_that("Test 2a: chi_square gender × region weighted — matches SPSS", {
  r <- survey_data |> chi_square(gender, region, weights = sampling_weight)
  assert_chi_row(r$results[1, ], spss_values$t2a, "[2a]", weighted = TRUE)
  assert_chi_2x2_rows(survey_data, spss_values$t2a, "[2a]", weighted = TRUE)
})


test_that("Test 2b: chi_square education × employment weighted — matches SPSS", {
  r <- survey_data |> chi_square(education, employment, weights = sampling_weight)
  assert_chi_row(r$results[1, ], spss_values$t2b, "[2b]", weighted = TRUE)
})


test_that("Test 2c: chi_square gender × education weighted — matches SPSS", {
  r <- survey_data |> chi_square(gender, education, weights = sampling_weight)
  assert_chi_row(r$results[1, ], spss_values$t2c, "[2c]", weighted = TRUE)
})


# -----------------------------------------------------------------------------
# Grouped scenarios (SPSS SPLIT FILE by region; East before West)
# -----------------------------------------------------------------------------
assert_chi_grouped <- function(r, spss, label, weighted = FALSE) {
  expect_identical(as.character(r$results$region), names(spss),
                   label = sprintf("%s split-file group order", label))
  for (g in names(spss)) {
    row <- r$results[as.character(r$results$region) == g, , drop = FALSE]
    expect_equal(nrow(row), 1L, label = sprintf("%s %s rows", label, g))
    assert_chi_row(row, spss[[g]], sprintf("%s %s", label, g), weighted)
  }
}


test_that("Test 3a: chi_square gender × education grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |> chi_square(gender, education)
  assert_chi_grouped(r, spss_values$t3a, "[3a]")
})


test_that("Test 3b: chi_square gender × employment grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |> chi_square(gender, employment)
  assert_chi_grouped(r, spss_values$t3b, "[3b]")
})


test_that("Test 4a: chi_square gender × education weighted, grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    chi_square(gender, education, weights = sampling_weight)
  assert_chi_grouped(r, spss_values$t4a, "[4a]", weighted = TRUE)
})


test_that("Test 4b: chi_square gender × employment weighted, grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    chi_square(gender, employment, weights = sampling_weight)
  assert_chi_grouped(r, spss_values$t4b, "[4b]", weighted = TRUE)
})
