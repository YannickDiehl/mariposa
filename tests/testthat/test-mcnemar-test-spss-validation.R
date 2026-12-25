# =============================================================================
# mcnemar_test — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::mcnemar_test() against SPSS Statistics 32 CROSSTABS
#          /STATISTICS=MCNEMAR.
# Reference output: tests/spss_reference/outputs/mcnemar_test_output.txt
#
# SPSS uses derived binary variables (trust_*_high = trust_* >= 4).
# mariposa exposes: chi_squared, p_value (asymptotic), exact_p, N, b, c and
# the 2x2 table ($tables). SPSS prints the exact binomial p only.
#
# Weighted: mcnemar_test() follows SPSS NPAR TESTS /MCNEMAR, which rounds
# each case weight (SPSS 32 reference weights_parity_output.txt, S3g, with
# w_wide = 0.35 + (id %% 10) * 0.30). sampling_weight (0.70-1.40) rounds to 1
# for every case, so NPAR TESTS gives the unweighted counts; those runs are
# asserted against the unweighted SPSS values.
#
# The weighted CROSSTABS runs of mcnemar_test_output.txt (Tests 2 and 4,
# /COUNT ROUND CELL rounds the cell totals) are a different procedure. Their
# count tables are asserted through crosstab(), which implements CROSSTABS;
# CROSSTABS' exact McNemar p of these runs has no mariposa counterpart.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# `table`: the SPSS Count table read row by row, margins included:
#   a, b, row total 1, c, d, row total 2, column total 1, column total 2, N
spss_values <- list(
  # ---- Test 1: trust_gov_high vs trust_media_high ----
  test_1_gov_media = list(
    n = 2227L, b = 338L, c = 448L,
    table = c(1342, 338, 1680,     # mcnemar_test_output.txt:14
              448,  99,  547,      # mcnemar_test_output.txt:15
              1790, 437, 2227),    # mcnemar_test_output.txt:16
    exact_p = "<.001"      # mcnemar_test_output.txt:21
  ),
  # ---- Test 2: trust_gov_high vs trust_sci_high ----
  test_2_gov_sci = list(
    n = 2255L, b = 1016L, c = 203L,
    table = c(675, 1016, 1691,     # mcnemar_test_output.txt:38
              203, 361,  564,      # mcnemar_test_output.txt:39
              878, 1377, 2255),    # mcnemar_test_output.txt:40
    exact_p = "<.001"      # mcnemar_test_output.txt:45
  ),
  # ---- Test 3: trust_media_high vs trust_sci_high ----
  test_3_media_sci = list(
    n = 2272L, b = 1128L, c = 169L,
    table = c(701, 1128, 1829,     # mcnemar_test_output.txt:62
              169, 274,  443,      # mcnemar_test_output.txt:63
              870, 1402, 2272),    # mcnemar_test_output.txt:64
    exact_p = "<.001"      # mcnemar_test_output.txt:69
  ),

  # ---- Weighted (WEIGHT BY sampling_weight), ungrouped ----
  weighted_gov_media = list(
    table = c(1351, 342, 1693,     # mcnemar_test_output.txt:141
              449,  102, 551,      # mcnemar_test_output.txt:142
              1800, 444, 2244),    # mcnemar_test_output.txt:143
    b = 342L,                      # mcnemar_test_output.txt:141
    c = 449L,                      # mcnemar_test_output.txt:142
    exact_p = "<.001",             # mcnemar_test_output.txt:148
    n = 2244L                      # mcnemar_test_output.txt:149
  ),
  weighted_gov_sci = list(
    table = c(681, 1024, 1705,     # mcnemar_test_output.txt:165
              203, 364,  567,      # mcnemar_test_output.txt:166
              884, 1388, 2272),    # mcnemar_test_output.txt:167
    b = 1024L,                     # mcnemar_test_output.txt:165
    c = 203L,                      # mcnemar_test_output.txt:166
    exact_p = "<.001",             # mcnemar_test_output.txt:172
    n = 2272L                      # mcnemar_test_output.txt:173
  ),

  # ---- Unweighted, SPLIT FILE region ----
  grouped_gov_media = list(
    East = list(
      table = c(264, 60, 324,      # mcnemar_test_output.txt:190
                97,  14, 111,      # mcnemar_test_output.txt:191
                361, 74, 435),     # mcnemar_test_output.txt:192
      b = 60L,                     # mcnemar_test_output.txt:190
      c = 97L,                     # mcnemar_test_output.txt:191
      exact_p = 0.004,             # mcnemar_test_output.txt:200
      n = 435L                     # mcnemar_test_output.txt:201
    ),
    West = list(
      table = c(1078, 278, 1356,   # mcnemar_test_output.txt:193
                351,  85,  436,    # mcnemar_test_output.txt:194
                1429, 363, 1792),  # mcnemar_test_output.txt:195
      b = 278L,                    # mcnemar_test_output.txt:193
      c = 351L,                    # mcnemar_test_output.txt:194
      exact_p = 0.004,             # mcnemar_test_output.txt:202
      n = 1792L                    # mcnemar_test_output.txt:203
    )
  ),
  grouped_gov_sci = list(
    East = list(
      table = c(130, 202, 332,     # mcnemar_test_output.txt:220
                44,  68,  112,     # mcnemar_test_output.txt:221
                174, 270, 444),    # mcnemar_test_output.txt:222
      b = 202L,                    # mcnemar_test_output.txt:220
      c = 44L,                     # mcnemar_test_output.txt:221
      exact_p = "<.001",           # mcnemar_test_output.txt:230
      n = 444L                     # mcnemar_test_output.txt:231
    ),
    West = list(
      table = c(545, 814,  1359,   # mcnemar_test_output.txt:223
                159, 293,  452,    # mcnemar_test_output.txt:224
                704, 1107, 1811),  # mcnemar_test_output.txt:225
      b = 814L,                    # mcnemar_test_output.txt:223
      c = 159L,                    # mcnemar_test_output.txt:224
      exact_p = "<.001",           # mcnemar_test_output.txt:232
      n = 1811L                    # mcnemar_test_output.txt:233
    )
  ),

  # ---- Weighted, SPLIT FILE region ----
  weighted_grouped_gov_media = list(
    East = list(
      table = c(278, 64, 342,      # mcnemar_test_output.txt:250
                101, 15, 116,      # mcnemar_test_output.txt:251
                379, 79, 458),     # mcnemar_test_output.txt:252
      b = 64L,                     # mcnemar_test_output.txt:250
      c = 101L,                    # mcnemar_test_output.txt:251
      exact_p = 0.005,             # mcnemar_test_output.txt:260
      n = 458L                     # mcnemar_test_output.txt:261
    ),
    West = list(
      table = c(1073, 278, 1351,   # mcnemar_test_output.txt:253
                348,  87,  435,    # mcnemar_test_output.txt:254
                1421, 365, 1786),  # mcnemar_test_output.txt:255
      b = 278L,                    # mcnemar_test_output.txt:253
      c = 348L,                    # mcnemar_test_output.txt:254
      exact_p = 0.006,             # mcnemar_test_output.txt:262
      n = 1786L                    # mcnemar_test_output.txt:263
    )
  )
)


data(survey_data, envir = environment())

# Derive binary variables matching SPSS labels (>=4)
survey_data$trust_gov_high   <- as.integer(survey_data$trust_government >= 4)
survey_data$trust_media_high <- as.integer(survey_data$trust_media     >= 4)
survey_data$trust_sci_high   <- as.integer(survey_data$trust_science   >= 4)


compare_mcnemar <- function(row, spss, scenario) {
  assert_spss_count(as.numeric(row$n), spss$n,
                    label = sprintf("[%s] N", scenario))
  assert_spss_count(as.numeric(row$b), spss$b,
                    label = sprintf("[%s] b (discordant Low→High)", scenario))
  assert_spss_count(as.numeric(row$c), spss$c,
                    label = sprintf("[%s] c (discordant High→Low)", scenario))
  assert_spss(as.numeric(row$exact_p), spss$exact_p,
              tier = "display", precision = 3, what = "p_value",
              label = sprintf("[%s] exact p (2-sided)", scenario))
}

# The 2x2 Count table SPSS prints (cells + margins), from mcnemar_test()'s
# own table; `weighted` asserts the rounded weighted counts at Display(0).
compare_mcnemar_table <- function(tab, spss_table, scenario, weighted = FALSE) {
  tab <- unclass(tab)
  got <- c(tab[1, ], sum(tab[1, ]), tab[2, ], sum(tab[2, ]),
           colSums(tab), sum(tab))
  cells <- c("Low x Low", "Low x High", "Low x Total",
             "High x Low", "High x High", "High x Total",
             "Total x Low", "Total x High", "Total x Total")
  expect_equal(length(got), length(spss_table))
  for (i in seq_along(spss_table)) {
    lab <- sprintf("[%s] count %s", scenario, cells[i])
    if (weighted) {
      assert_spss(unname(got[i]), spss_table[i], tier = "display", precision = 0,
                  label = lab)
    } else {
      assert_spss_count(unname(got[i]), spss_table[i], label = lab)
    }
  }
}

# One mcnemar_test() result row (+ its table) against one SPSS block
compare_mcnemar_full <- function(row, tab, spss, scenario, weighted = FALSE) {
  if (weighted) {
    assert_spss(as.numeric(row$n), spss$n, tier = "display", precision = 0,
                label = sprintf("[%s] N", scenario))
    assert_spss(as.numeric(row$b), spss$b, tier = "display", precision = 0,
                label = sprintf("[%s] b (discordant Low→High)", scenario))
    assert_spss(as.numeric(row$c), spss$c, tier = "display", precision = 0,
                label = sprintf("[%s] c (discordant High→Low)", scenario))
    assert_spss(as.numeric(row$exact_p), spss$exact_p,
                tier = "display", precision = 3, what = "p_value",
                label = sprintf("[%s] exact p (2-sided)", scenario))
  } else {
    compare_mcnemar(row, spss, scenario)
  }
  compare_mcnemar_table(tab, spss$table, scenario, weighted)
}

compare_mcnemar_grouped <- function(r, spss, scenario, weighted = FALSE) {
  expect_identical(as.character(r$results$region), names(spss),
                   label = sprintf("[%s] split-file group order", scenario))
  for (i in seq_along(names(spss))) {
    g <- names(spss)[i]
    compare_mcnemar_full(r$results[i, ], r$tables[[i]], spss[[g]],
                         sprintf("%s %s", scenario, g), weighted)
  }
}


test_that("Test 1: McNemar trust_gov vs trust_media — matches SPSS", {
  r <- survey_data |> mcnemar_test(trust_gov_high, trust_media_high)
  compare_mcnemar(r$results, spss_values$test_1_gov_media, "1: gov vs media")
  compare_mcnemar_table(r$tables[[1]], spss_values$test_1_gov_media$table,
                        "1: gov vs media")
})

test_that("Test 2: McNemar trust_gov vs trust_sci — matches SPSS", {
  r <- survey_data |> mcnemar_test(trust_gov_high, trust_sci_high)
  compare_mcnemar(r$results, spss_values$test_2_gov_sci, "2: gov vs sci")
  compare_mcnemar_table(r$tables[[1]], spss_values$test_2_gov_sci$table,
                        "2: gov vs sci")
})

test_that("Test 3: McNemar trust_media vs trust_sci — matches SPSS", {
  r <- survey_data |> mcnemar_test(trust_media_high, trust_sci_high)
  compare_mcnemar(r$results, spss_values$test_3_media_sci, "3: media vs sci")
  compare_mcnemar_table(r$tables[[1]], spss_values$test_3_media_sci$table,
                        "3: media vs sci")
})

# ---- Weighted: NPAR TESTS /MCNEMAR rounds each case weight ---------------

test_that("Weighted (w_wide): McNemar rounds each case weight like NPAR TESTS (S3g)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  # 250 cases have a weight of 0.35, which rounds to 0
  expect_warning(
    r <- mcnemar_test(d, trust_gov_high, trust_media_high, weights = w_wide),
    "250 cases")
  # weights_parity_output.txt:851-855 (Crosstabs), :860-862 (Test Statistics)
  tab <- unclass(r$tables[[1]])
  cells <- c(tab[1, 1], tab[1, 2], tab[2, 1], tab[2, 2])
  spss_cells <- c(2270, 566, 777, 162)
  for (i in 1:4) {
    assert_spss_count(unname(cells[i]), spss_cells[i],
                      label = sprintf("[S3g] count %s",
                                      c("Low x Low", "Low x High",
                                        "High x Low", "High x High")[i]))
  }
  assert_spss_count(r$results$n, 3775, label = "[S3g] N")
  assert_spss(r$results$chi_squared, 32.837, tier = "display", precision = 3,
              label = "[S3g] chi-square (continuity corrected)")
  assert_spss(r$results$p_value, 0.000, tier = "display", precision = 3,
              what = "p_value", label = "[S3g] asymp. sig.")
})

test_that("Weighted (sampling_weight): all weights round to 1, as unweighted in SPSS", {
  # NPAR TESTS counts every case once: the unweighted SPSS values apply
  expect_warning(
    r <- mcnemar_test(survey_data, trust_gov_high, trust_media_high,
                      weights = sampling_weight),
    "no effect")
  compare_mcnemar(r$results, spss_values$test_1_gov_media, "W: gov vs media")
  compare_mcnemar_table(r$tables[[1]], spss_values$test_1_gov_media$table,
                        "W: gov vs media")
  expect_true(r$weights_no_effect)

  r <- suppressWarnings(mcnemar_test(survey_data, trust_gov_high,
                                     trust_sci_high, weights = sampling_weight))
  compare_mcnemar(r$results, spss_values$test_2_gov_sci, "W: gov vs sci")
  compare_mcnemar_table(r$tables[[1]], spss_values$test_2_gov_sci$table,
                        "W: gov vs sci")

  r <- suppressWarnings(survey_data |> group_by(region) |>
    mcnemar_test(trust_gov_high, trust_media_high, weights = sampling_weight))
  compare_mcnemar_grouped(r, spss_values$grouped_gov_media, "WG: gov vs media")
})

test_that("Weighted CROSSTABS count tables (ROUND CELL) match SPSS via crosstab()", {
  r <- crosstab(survey_data, trust_gov_high, trust_media_high,
                weights = sampling_weight)
  compare_mcnemar_table(r$table, spss_values$weighted_gov_media$table,
                        "CROSSTABS W: gov vs media", weighted = TRUE)
  r <- crosstab(survey_data, trust_gov_high, trust_sci_high,
                weights = sampling_weight)
  compare_mcnemar_table(r$table, spss_values$weighted_gov_sci$table,
                        "CROSSTABS W: gov vs sci", weighted = TRUE)
  r <- crosstab(group_by(survey_data, region), trust_gov_high, trust_media_high,
                weights = sampling_weight)
  for (i in 1:2) {
    g <- c("East", "West")[i]
    compare_mcnemar_table(r$results[[i]]$table,
                          spss_values$weighted_grouped_gov_media[[g]]$table,
                          paste("CROSSTABS WG: gov vs media", g), weighted = TRUE)
  }
})

test_that("Grouped: McNemar trust_gov vs trust_media by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    mcnemar_test(trust_gov_high, trust_media_high)
  compare_mcnemar_grouped(r, spss_values$grouped_gov_media, "G: gov vs media")
})

test_that("Grouped: McNemar trust_gov vs trust_sci by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    mcnemar_test(trust_gov_high, trust_sci_high)
  compare_mcnemar_grouped(r, spss_values$grouped_gov_sci, "G: gov vs sci")
})
