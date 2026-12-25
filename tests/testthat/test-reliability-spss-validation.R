# =============================================================================
# reliability — SPSS VALIDATION (Charter-compliant)
# =============================================================================
# Purpose: Validate mariposa::reliability() (Cronbach's alpha) against SPSS Statistics 32
#          RELIABILITY procedure.
# Reference: reliability_output.txt
#
# Every table SPSS prints is asserted, in all four scenarios:
#   Reliability Statistics  alpha, standardized alpha, N of items, and the
#                           negative-alpha footnote (a) -> $negative_alpha
#   Item Statistics         mean, SD, N per item (weighted N at 2 dp)
#   Inter-Item Correlations upper triangle of the matrix
#   Item-Total Statistics   scale mean / variance if item deleted, corrected
#                           item-total r, alpha if item deleted
# The Squared Multiple Correlation column is not computed by mariposa (not
# asserted).
#
# Scales: trust (Tests 1a/2a/3a/4a), attitude (1b/2b/3b/4b), full 6-item
# scale (1c/2c, ungrouped only).
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


# Each cell: item_stats rows are the items in scale order (Mean | SD);
# inter_item is the upper triangle of the correlation matrix row by row
# ((1,2), (1,3), ..., (2,3), ...); item_total columns are Scale Mean if
# Item Deleted | Scale Variance if Item Deleted | Corrected Item-Total
# Correlation | Cronbach's Alpha if Item Deleted.
spss_values <- list(

  # ---- Scenario 1: Unweighted / Ungrouped ---------------------------------
  test_1a_trust = list(
    # reliability_output.txt:12
    alpha = 0.047, alpha_std = 0.048, n_items = 3L, negative_alpha = FALSE,
    # reliability_output.txt:17-19
    n = 2135L,
    item_stats = rbind(trust_government = c(2.62, 1.162),
                       trust_media      = c(2.43, 1.156),
                       trust_science    = c(3.62, 1.034)),
    # reliability_output.txt:24-26
    inter_item = c(0.014, 0.020, 0.015),
    # reliability_output.txt:31-33
    item_total = rbind(trust_government = c(6.05, 2.440, 0.024, 0.029),
                       trust_media      = c(6.25, 2.467, 0.020, 0.040),
                       trust_science    = c(5.05, 2.723, 0.025, 0.027))
  ),
  test_1b_attitude = list(
    # reliability_output.txt:44-45 (footnote a: negative alpha)
    alpha = -0.929, alpha_std = -0.958, n_items = 3L, negative_alpha = TRUE,
    # reliability_output.txt:50-52
    n = 2139L,
    item_stats = rbind(life_satisfaction     = c(3.62, 1.162),
                       environmental_concern = c(3.58, 1.189),
                       political_orientation = c(2.72, 1.084)),
    # reliability_output.txt:57-59
    inter_item = c(0.002, 0.002, -0.588),
    # reliability_output.txt:64-66
    item_total = rbind(life_satisfaction     = c(6.30, 1.072,  0.004, -2.829),
                       environmental_concern = c(6.34, 2.529, -0.399,  0.003),
                       political_orientation = c(7.20, 2.769, -0.419,  0.004))
  ),
  test_1c_full = list(
    # reliability_output.txt:78-79 (footnote a: negative alpha)
    alpha = -0.208, alpha_std = -0.204, n_items = 6L, negative_alpha = TRUE,
    # reliability_output.txt:84-89
    n = 1826L,
    item_stats = rbind(trust_government      = c(2.62, 1.162),
                       trust_media           = c(2.43, 1.147),
                       trust_science         = c(3.60, 1.039),
                       life_satisfaction     = c(3.65, 1.154),
                       environmental_concern = c(3.58, 1.202),
                       political_orientation = c(2.72, 1.088)),
    # reliability_output.txt:95-104
    inter_item = c(0.022, 0.024, 0.012, 0.064, -0.060,
                   0.017, 0.044, 0.005, 0.011,
                   -0.016, -0.033, 0.050,
                   0.025, -0.006,
                   -0.594),
    # reliability_output.txt:110-115
    item_total = rbind(trust_government      = c(15.98, 5.042,  0.034, -0.326),
                       trust_media           = c(16.16, 4.998,  0.050, -0.348),
                       trust_science         = c(15.00, 5.403,  0.018, -0.283),
                       life_satisfaction     = c(14.95, 5.076,  0.031, -0.320),
                       environmental_concern = c(15.02, 6.503, -0.225,  0.046),
                       political_orientation = c(15.88, 6.967, -0.275,  0.080))
  ),

  # ---- Scenario 2: Weighted / Ungrouped -----------------------------------
  # SPSS honors the weights; N is the sum of weights, printed with 2 dp.
  test_2a_trust_weighted = list(
    # reliability_output.txt:129
    alpha = 0.052, alpha_std = 0.053, n_items = 3L, negative_alpha = FALSE,
    # reliability_output.txt:134-136
    n = 2150.20,
    item_stats = rbind(trust_government = c(2.62, 1.162),
                       trust_media      = c(2.43, 1.158),
                       trust_science    = c(3.62, 1.033)),
    # reliability_output.txt:141-143
    inter_item = c(0.017, 0.021, 0.017),
    # reliability_output.txt:148-150
    item_total = rbind(trust_government = c(6.06, 2.451, 0.026, 0.033),
                       trust_media      = c(6.25, 2.469, 0.023, 0.041),
                       trust_science    = c(5.05, 2.737, 0.027, 0.033))
  ),
  test_2b_attitude_weighted = list(
    # reliability_output.txt:161-162 (footnote a: negative alpha)
    alpha = -0.929, alpha_std = -0.957, n_items = 3L, negative_alpha = TRUE,
    # reliability_output.txt:167-169
    n = 2151.88,
    item_stats = rbind(life_satisfaction     = c(3.62, 1.160),
                       environmental_concern = c(3.58, 1.187),
                       political_orientation = c(2.73, 1.085)),
    # reliability_output.txt:174-176
    inter_item = c(0.002, -0.001, -0.586),
    # reliability_output.txt:181-183
    item_total = rbind(life_satisfaction     = c(6.31, 1.077,  0.002, -2.799),
                       environmental_concern = c(6.34, 2.520, -0.398, -0.002),
                       political_orientation = c(7.20, 2.762, -0.419,  0.005))
  ),
  test_2c_full_weighted = list(
    # reliability_output.txt:195-196 (footnote a: negative alpha)
    alpha = -0.203, alpha_std = -0.200, n_items = 6L, negative_alpha = TRUE,
    # reliability_output.txt:201-206
    n = 1837.79,
    item_stats = rbind(trust_government      = c(2.62, 1.162),
                       trust_media           = c(2.44, 1.150),
                       trust_science         = c(3.60, 1.040),
                       life_satisfaction     = c(3.65, 1.153),
                       environmental_concern = c(3.58, 1.198),
                       political_orientation = c(2.72, 1.088)),
    # reliability_output.txt:212-221
    inter_item = c(0.024, 0.025, 0.017, 0.067, -0.061,
                   0.020, 0.043, 0.002, 0.013,
                   -0.021, -0.036, 0.054,
                   0.025, -0.010,
                   -0.591),
    # reliability_output.txt:227-232
    item_total = rbind(trust_government      = c(15.99, 5.037,  0.039, -0.326),
                       trust_media           = c(16.17, 5.006,  0.051, -0.343),
                       trust_science         = c(15.01, 5.417,  0.019, -0.278),
                       life_satisfaction     = c(14.96, 5.105,  0.030, -0.311),
                       environmental_concern = c(15.03, 6.525, -0.224,  0.050),
                       political_orientation = c(15.89, 6.973, -0.273,  0.081))
  ),

  # ---- Scenario 3: Unweighted / Grouped by region -------------------------
  test_3a_trust_grouped = list(
    East = list(
      # reliability_output.txt:246
      alpha = 0.037, alpha_std = 0.042, n_items = 3L, negative_alpha = FALSE,
      # reliability_output.txt:252-254
      n = 422L,
      item_stats = rbind(trust_government = c(2.62, 1.165),
                         trust_media      = c(2.40, 1.091),
                         trust_science    = c(3.66, 1.009)),
      # reliability_output.txt:262-264
      inter_item = c(-0.017, 0.001, 0.060),
      # reliability_output.txt:272-274
      item_total = rbind(trust_government = c(6.06, 2.339, -0.012,  0.112),
                         trust_media      = c(6.28, 2.378,  0.026,  0.002),
                         trust_science    = c(5.01, 2.503,  0.042, -0.035))
    ),
    West = list(
      # reliability_output.txt:247
      alpha = 0.050, alpha_std = 0.050, n_items = 3L, negative_alpha = FALSE,
      # reliability_output.txt:255-257
      n = 1713L,
      item_stats = rbind(trust_government = c(2.62, 1.161),
                         trust_media      = c(2.44, 1.172),
                         trust_science    = c(3.62, 1.040)),
      # reliability_output.txt:265-267
      inter_item = c(0.021, 0.025, 0.005),
      # reliability_output.txt:275-277
      item_total = rbind(trust_government = c(6.05, 2.467, 0.032, 0.010),
                         trust_media      = c(6.24, 2.491, 0.019, 0.049),
                         trust_science    = c(5.06, 2.779, 0.021, 0.041))
    )
  ),
  test_3b_attitude_grouped = list(
    East = list(
      # reliability_output.txt:289, 291 (footnote a: negative alpha)
      alpha = -0.855, alpha_std = -0.934, n_items = 3L, negative_alpha = TRUE,
      # reliability_output.txt:296-298
      n = 411L,
      item_stats = rbind(life_satisfaction     = c(3.61, 1.219),
                         environmental_concern = c(3.59, 1.189),
                         political_orientation = c(2.73, 1.088)),
      # reliability_output.txt:306-308
      inter_item = c(0.014, 0.016, -0.606),
      # reliability_output.txt:316-318
      item_total = rbind(life_satisfaction     = c(6.32, 1.028,  0.034, -3.049),
                         environmental_concern = c(6.34, 2.713, -0.390,  0.032),
                         political_orientation = c(7.20, 2.942, -0.409,  0.029))
    ),
    West = list(
      # reliability_output.txt:290-291 (footnote a: negative alpha)
      alpha = -0.948, alpha_std = -0.964, n_items = 3L, negative_alpha = TRUE,
      # reliability_output.txt:299-301
      n = 1728L,
      item_stats = rbind(life_satisfaction     = c(3.62, 1.148),
                         environmental_concern = c(3.58, 1.189),
                         political_orientation = c(2.72, 1.083)),
      # reliability_output.txt:309-311
      inter_item = c(-0.001, -0.002, -0.584),
      # reliability_output.txt:319-321
      item_total = rbind(life_satisfaction     = c(6.30, 1.083, -0.003, -2.780),
                         environmental_concern = c(6.34, 2.486, -0.402, -0.004),
                         political_orientation = c(7.20, 2.729, -0.422, -0.002))
    )
  ),

  # ---- Scenario 4: Weighted / Grouped by region ---------------------------
  test_4a_trust_weighted_grouped = list(
    East = list(
      # reliability_output.txt:335
      alpha = 0.061, alpha_std = 0.066, n_items = 3L, negative_alpha = FALSE,
      # reliability_output.txt:341-343
      n = 443.65,
      item_stats = rbind(trust_government = c(2.61, 1.166),
                         trust_media      = c(2.40, 1.092),
                         trust_science    = c(3.66, 1.007)),
      # reliability_output.txt:351-353
      inter_item = c(-0.014, 0.016, 0.068),
      # reliability_output.txt:361-363
      item_total = rbind(trust_government = c(6.06, 2.356, 0.000,  0.127),
                         trust_media      = c(6.27, 2.412, 0.034,  0.030),
                         trust_science    = c(5.01, 2.517, 0.058, -0.028))
    ),
    West = list(
      # reliability_output.txt:336
      alpha = 0.051, alpha_std = 0.050, n_items = 3L, negative_alpha = FALSE,
      # reliability_output.txt:344-346
      n = 1706.55,
      item_stats = rbind(trust_government = c(2.62, 1.161),
                         trust_media      = c(2.44, 1.175),
                         trust_science    = c(3.61, 1.040)),
      # reliability_output.txt:354-356
      inter_item = c(0.024, 0.023, 0.006),
      # reliability_output.txt:364-366
      item_total = rbind(trust_government = c(6.06, 2.477, 0.033, 0.011),
                         trust_media      = c(6.24, 2.485, 0.021, 0.044),
                         trust_science    = c(5.07, 2.795, 0.020, 0.047))
    )
  ),
  test_4b_attitude_weighted_grouped = list(
    East = list(
      # reliability_output.txt:378, 380 (footnote a: negative alpha)
      alpha = -0.882, alpha_std = -0.956, n_items = 3L, negative_alpha = TRUE,
      # reliability_output.txt:385-387
      n = 429.65,
      item_stats = rbind(life_satisfaction     = c(3.62, 1.214),
                         environmental_concern = c(3.59, 1.194),
                         political_orientation = c(2.74, 1.088)),
      # reliability_output.txt:395-397
      inter_item = c(0.012, 0.011, -0.606),
      # reliability_output.txt:405-407
      item_total = rbind(life_satisfaction     = c(6.33, 1.033,  0.025, -3.047),
                         environmental_concern = c(6.35, 2.686, -0.394,  0.021),
                         political_orientation = c(7.21, 2.934, -0.415,  0.024))
    ),
    West = list(
      # reliability_output.txt:379-380 (footnote a: negative alpha)
      alpha = -0.942, alpha_std = -0.958, n_items = 3L, negative_alpha = TRUE,
      # reliability_output.txt:388-390
      n = 1722.24,
      item_stats = rbind(life_satisfaction     = c(3.62, 1.147),
                         environmental_concern = c(3.58, 1.185),
                         political_orientation = c(2.73, 1.084)),
      # reliability_output.txt:398-400
      inter_item = c(0.000, -0.004, -0.580),
      # reliability_output.txt:408-410. SPSS prints the political_orientation
      # alpha if deleted as -2.13E-005: three significant digits, i.e. the
      # 7th decimal (precision override below).
      item_total = rbind(life_satisfaction     = c(6.31, 1.089, -0.004, -2.741),
                         environmental_concern = c(6.34, 2.480, -0.400, -0.009),
                         political_orientation = c(7.20, 2.721, -0.420, -2.13e-05)),
      alpha_if_deleted_precision = c(political_orientation = 7)
    )
  )
)


data(survey_data, envir = environment())

trust_items    <- c("trust_government", "trust_media", "trust_science")
attitude_items <- c("life_satisfaction", "environmental_concern",
                    "political_orientation")


# reliability() warns when alpha is negative (the SPSS footnote); that
# warning is expected here and asserted through $negative_alpha instead.
# McDonald's omega (not part of SPSS RELIABILITY, Tier 4) warns when its
# one-factor fit is a Heywood case, as in some regional subsamples; omega is
# not asserted here. Any other warning still surfaces.
reliability_spss <- function(...) {
  withCallingHandlers(
    reliability(...),
    warning = function(w) {
      msg <- conditionMessage(w)
      if (grepl("alpha is negative", msg) ||
          grepl("omega is not computed", msg)) {
        invokeRestart("muffleWarning")
      }
    }
  )
}


compare_alpha <- function(r, spss, scenario, is_weighted = FALSE) {
  lbl <- function(what) sprintf("[%s] %s", scenario, what)
  items <- rownames(spss$item_stats)

  # ---- Reliability Statistics ----
  assert_spss(as.numeric(r$alpha), spss$alpha,
              tier = "display", precision = 3,
              label = lbl("Cronbach's alpha"))
  assert_spss(as.numeric(r$alpha_standardized), spss$alpha_std,
              tier = "display", precision = 3,
              label = lbl("alpha standardized"))
  assert_spss_count(r$n_items, spss$n_items, label = lbl("N of items"))
  expect_identical(r$negative_alpha, spss$negative_alpha,
                   label = lbl("negative-alpha flag (SPSS footnote a)"))

  # ---- Item Statistics: N (count; weighted: sum of weights, 2 dp) ----
  assert_n <- function(actual, what) {
    if (is_weighted) {
      assert_spss(as.numeric(actual), spss$n, tier = "display",
                  precision = 2, label = lbl(paste(what, "(weighted)")))
    } else {
      assert_spss_count(as.numeric(actual), spss$n, label = lbl(what))
    }
  }
  assert_n(if (is_weighted) r$weighted_n else r$n, "N")

  is_ <- r$item_statistics
  expect_identical(is_$item, items, label = lbl("item order"))
  for (i in seq_along(items)) {
    assert_spss(is_$mean[i], spss$item_stats[i, 1],
                tier = "display", precision = 2,
                label = lbl(sprintf("%s item mean", items[i])))
    assert_spss(is_$sd[i], spss$item_stats[i, 2],
                tier = "display", precision = 3,
                label = lbl(sprintf("%s item SD", items[i])))
    assert_n(is_$n[i], sprintf("%s item N", items[i]))
  }

  # ---- Inter-Item Correlation Matrix (upper triangle) ----
  pairs <- utils::combn(items, 2)
  for (j in seq_len(ncol(pairs))) {
    assert_spss(r$inter_item_cor[pairs[1, j], pairs[2, j]], spss$inter_item[j],
                tier = "display", precision = 3,
                label = lbl(sprintf("r(%s, %s)", pairs[1, j], pairs[2, j])))
  }

  # ---- Item-Total Statistics ----
  it <- r$item_total
  expect_identical(it$item, items, label = lbl("item-total order"))
  cols <- c("scale_mean_if_deleted", "scale_var_if_deleted",
            "corrected_item_total_r", "alpha_if_deleted")
  prec <- c(2, 3, 3, 3)
  for (i in seq_along(items)) {
    for (k in seq_along(cols)) {
      p <- prec[k]
      if (cols[k] == "alpha_if_deleted" &&
          items[i] %in% names(spss$alpha_if_deleted_precision)) {
        p <- spss$alpha_if_deleted_precision[[items[i]]]
      }
      assert_spss(it[[cols[k]]][i], spss$item_total[i, k],
                  tier = "display", precision = p,
                  label = lbl(sprintf("%s %s", items[i], cols[k])))
    }
  }
}

# Grouped scenarios: SPSS prints East before West.
compare_alpha_grouped <- function(r, spss, scenario, is_weighted = FALSE) {
  regions <- vapply(r$groups, function(g) as.character(g$group_values$region),
                    character(1))
  expect_identical(regions, c("East", "West"),
                   label = sprintf("[%s] region order", scenario))
  for (i in seq_along(r$groups)) {
    compare_alpha(r$groups[[i]], spss[[regions[i]]],
                  sprintf("%s [%s]", scenario, regions[i]),
                  is_weighted = is_weighted)
  }
}


# =============================================================================
# SCENARIO 1 — UNWEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 1a: reliability trust scale unweighted — matches SPSS", {
  r <- survey_data |>
    reliability(trust_government, trust_media, trust_science)
  compare_alpha(r, spss_values$test_1a_trust, "1a: trust scale")
})

test_that("Test 1b: reliability attitude scale unweighted — matches SPSS", {
  r <- survey_data |> reliability_spss(all_of(attitude_items))
  compare_alpha(r, spss_values$test_1b_attitude, "1b: attitude scale")
})

test_that("Test 1c: reliability full scale unweighted — matches SPSS", {
  r <- survey_data |> reliability_spss(all_of(c(trust_items, attitude_items)))
  compare_alpha(r, spss_values$test_1c_full, "1c: full scale")
})


# =============================================================================
# SCENARIO 2 — WEIGHTED / UNGROUPED
# =============================================================================

test_that("Test 2a: reliability trust scale weighted — matches SPSS", {
  r <- survey_data |>
    reliability(trust_government, trust_media, trust_science,
                weights = sampling_weight)
  compare_alpha(r, spss_values$test_2a_trust_weighted, "2a: weighted trust",
                is_weighted = TRUE)
})

test_that("Test 2b: reliability attitude scale weighted — matches SPSS", {
  r <- survey_data |>
    reliability_spss(all_of(attitude_items), weights = sampling_weight)
  compare_alpha(r, spss_values$test_2b_attitude_weighted,
                "2b: weighted attitude", is_weighted = TRUE)
})

test_that("Test 2c: reliability full scale weighted — matches SPSS", {
  r <- survey_data |>
    reliability_spss(all_of(c(trust_items, attitude_items)),
                     weights = sampling_weight)
  compare_alpha(r, spss_values$test_2c_full_weighted, "2c: weighted full",
                is_weighted = TRUE)
})


# =============================================================================
# SCENARIO 3 — UNWEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 3a: reliability trust scale grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    reliability_spss(all_of(trust_items))
  compare_alpha_grouped(r, spss_values$test_3a_trust_grouped, "3a: trust")
})

test_that("Test 3b: reliability attitude scale grouped by region — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    reliability_spss(all_of(attitude_items))
  compare_alpha_grouped(r, spss_values$test_3b_attitude_grouped,
                        "3b: attitude")
})


# =============================================================================
# SCENARIO 4 — WEIGHTED / GROUPED by region
# =============================================================================

test_that("Test 4a: reliability trust scale weighted, grouped — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    reliability_spss(all_of(trust_items), weights = sampling_weight)
  compare_alpha_grouped(r, spss_values$test_4a_trust_weighted_grouped,
                        "4a: weighted trust", is_weighted = TRUE)
})

test_that("Test 4b: reliability attitude scale weighted, grouped — matches SPSS", {
  r <- survey_data |> group_by(region) |>
    reliability_spss(all_of(attitude_items), weights = sampling_weight)
  compare_alpha_grouped(r, spss_values$test_4b_attitude_weighted_grouped,
                        "4b: weighted attitude", is_weighted = TRUE)
})


# =============================================================================
# McDonald's omega — SPSS 32 RELIABILITY /MODEL=OMEGA
# =============================================================================
# References:
#   omega_check_output.txt     data omega_check.sav (7 items, the one-factor
#                              model misfits on purpose), unweighted and
#                              weighted by w; syntax reliability_omega.sps
#   reliability_omega_output.txt  survey_data O1-O4 (trust items, and trust
#                              items + life_satisfaction), unweighted and
#                              weighted by sampling_weight
# Every omega cell SPSS prints is asserted (34 cells): the headline omega
# and Omega if Item Deleted. SPSS prints "." where omega is not estimated
# (negative or zero item covariances; fewer than 4 items for Omega if Item
# Deleted): mariposa must give NA there, written "." below.
# =============================================================================

omega_ref <- list(
  # omega_check_output.txt:46, 65-71
  check_unweighted = list(omega = 0.647,
    if_deleted = c(0.677, 0.674, 0.678, 0.675, 0.430, 0.440, 0.398)),
  # omega_check_output.txt:177, 196-202
  check_weighted = list(omega = 0.629,
    if_deleted = c(0.661, 0.654, 0.667, 0.654, 0.374, 0.454, 0.344)),
  # reliability_omega_output.txt:51 O1 (3 items: no Omega if Item Deleted)
  O1 = list(omega = 0.047, if_deleted = c(".", ".", ".")),
  # reliability_omega_output.txt:134 O2 (sampling_weight)
  O2 = list(omega = 0.053, if_deleted = c(".", ".", ".")),
  # reliability_omega_output.txt:216, 241-249 O3 (negative covariances)
  O3 = list(omega = ".", if_deleted = list(".", ".", ".", 0.054)),
  # reliability_omega_output.txt:308, 333-341 O4 (sampling_weight)
  O4 = list(omega = ".", if_deleted = list(".", ".", ".", 0.058))
)

assert_omega_cell <- function(actual, expected, label) {
  if (identical(expected, ".")) {
    testthat::skip_on_cran()
    testthat::expect_true(is.na(actual),
                          label = sprintf("[%s] SPSS prints '.', mariposa NA", label))
  } else {
    assert_spss(actual, expected, tier = "display", precision = 3, label = label)
  }
}

assert_omega_case <- function(res, ref, case) {
  assert_omega_cell(res$omega, ref$omega, sprintf("%s omega", case))
  oid <- res$item_total$omega_if_deleted
  expect_length(oid, length(ref$if_deleted))
  for (i in seq_along(ref$if_deleted)) {
    assert_omega_cell(oid[i], ref$if_deleted[[i]],
                      sprintf("%s omega if %s deleted", case, res$item_total$item[i]))
  }
}

omega_check_path <- test_path("fixtures", "spss", "omega_check.sav")

test_that("Omega check data: unweighted omega and omega if deleted match SPSS 32", {
  skip_if_not(file.exists(omega_check_path), "omega_check.sav not available")
  skip_if_not_installed("haven")
  oc <- haven::zap_labels(haven::read_sav(omega_check_path))
  res <- reliability(oc, item1:item7)
  assert_omega_case(res, omega_ref$check_unweighted, "omega_check")
  # Cronbach's alpha of the same scale (omega_check_output.txt:115)
  assert_spss(res$alpha, 0.684, tier = "display", precision = 3,
              label = "omega_check alpha")
})

test_that("Omega check data: weighted omega and omega if deleted match SPSS 32", {
  skip_if_not(file.exists(omega_check_path), "omega_check.sav not available")
  skip_if_not_installed("haven")
  oc <- haven::zap_labels(haven::read_sav(omega_check_path))
  res <- reliability(oc, item1:item7, weights = w)
  assert_omega_case(res, omega_ref$check_weighted, "omega_check weighted")
  assert_spss(res$weighted_n, 850, tier = "display", precision = 2,
              label = "omega_check weighted N")
})

test_that("Survey data O1/O2: 3-item omega matches SPSS 32, no omega if deleted", {
  r1 <- reliability(survey_data, trust_government, trust_media, trust_science)
  assert_omega_case(r1, omega_ref$O1, "O1")
  r2 <- reliability(survey_data, trust_government, trust_media, trust_science,
                    weights = sampling_weight)
  assert_omega_case(r2, omega_ref$O2, "O2")
})

test_that("Survey data O3/O4: omega not estimated for negative covariances, as in SPSS 32", {
  expect_warning(
    r3 <- reliability(survey_data, trust_government, trust_media,
                      trust_science, life_satisfaction),
    "negative or zero covariances"
  )
  assert_omega_case(r3, omega_ref$O3, "O3")
  expect_warning(
    r4 <- reliability(survey_data, trust_government, trust_media,
                      trust_science, life_satisfaction,
                      weights = sampling_weight),
    "negative or zero covariances"
  )
  assert_omega_case(r4, omega_ref$O4, "O4")
})


# =============================================================================
# SPSS 32 /MODEL=OMEGA runs — the other tables
# =============================================================================
# The omega runs print, besides omega, the Case Processing Summary, Item
# Statistics, the Inter-Item Correlation Matrix (survey data only) and the
# Item-Total Statistics. Asserted here: valid N (weighted: sum of weights),
# item mean / SD / N, the upper triangle of the correlation matrix, and
# scale mean / scale variance if item deleted, corrected item-total
# correlation and Cronbach's alpha if item deleted, each at the decimals
# SPSS printed. Not computed by reliability(): Excluded and Total N of the
# Case Processing Summary, and the Squared Multiple Correlation column.
# =============================================================================

# item_stats: mean | SD; item_total: scale mean | scale variance |
# corrected item-total r | alpha if item deleted (printed strings)
spss_omega_tables <- list(
  O1 = list(
    n = "2135",                                     # reliability_omega_output.txt:43
    item_stats = rbind(c("2.62", "1.162"),          # reliability_omega_output.txt:56-58
                       c("2.43", "1.156"),
                       c("3.62", "1.034")),
    inter_item = c(".014", ".020", ".015"),         # reliability_omega_output.txt:64-67
    item_total = rbind(c("6.05", "2.440", ".024", ".029"),   # reliability_omega_output.txt:74
                       c("6.25", "2.467", ".020", ".040"),   # reliability_omega_output.txt:76
                       c("5.05", "2.723", ".025", ".027"))   # reliability_omega_output.txt:78
  ),
  O2 = list(
    n = "2150.20",                                  # reliability_omega_output.txt:125
    item_stats = rbind(c("2.62", "1.162"),          # reliability_omega_output.txt:139-141
                       c("2.43", "1.158"),
                       c("3.62", "1.033")),
    inter_item = c(".017", ".021", ".017"),         # reliability_omega_output.txt:147-150
    item_total = rbind(c("6.06", "2.451", ".026", ".033"),   # reliability_omega_output.txt:157
                       c("6.25", "2.469", ".023", ".041"),   # reliability_omega_output.txt:159
                       c("5.05", "2.737", ".027", ".033"))   # reliability_omega_output.txt:161
  ),
  O3 = list(
    n = "2066",                                     # reliability_omega_output.txt:208
    item_stats = rbind(c("2.62", "1.164"),          # reliability_omega_output.txt:222-225
                       c("2.42", "1.153"),
                       c("3.62", "1.031"),
                       c("3.66", "1.144")),
    # reliability_omega_output.txt:231-236
    inter_item = c(".017", ".020", "-.008", ".019", ".035", "-.020"),
    item_total = rbind(c("9.70", "3.793", ".016", ".036"),   # reliability_omega_output.txt:243
                       c("9.90", "3.708", ".041", "-.008"),  # reliability_omega_output.txt:245
                       c("8.71", "4.110", ".011", ".042"),   # reliability_omega_output.txt:247
                       c("8.67", "3.888", ".005", ".054"))   # reliability_omega_output.txt:249
  ),
  O4 = list(
    n = "2080.23",                                  # reliability_omega_output.txt:299
    item_stats = rbind(c("2.63", "1.164"),          # reliability_omega_output.txt:314-317
                       c("2.43", "1.156"),
                       c("3.62", "1.032"),
                       c("3.65", "1.143")),
    # reliability_omega_output.txt:323-328
    inter_item = c(".019", ".021", "-.003", ".021", ".034", "-.024"),
    item_total = rbind(c("9.70", "3.790", ".020", ".033"),   # reliability_omega_output.txt:335
                       c("9.90", "3.712", ".043", "-.006"),  # reliability_omega_output.txt:337
                       c("8.71", "4.129", ".011", ".048"),   # reliability_omega_output.txt:339
                       c("8.67", "3.907", ".005", ".058"))   # reliability_omega_output.txt:341
  ),
  check_unweighted = list(
    n = "500",                                      # omega_check_output.txt:38
    item_stats = rbind(c("4.8840", "1.25607"),      # omega_check_output.txt:51-57
                       c("4.8860", "1.27760"),
                       c("4.8700", "1.19497"),
                       c("4.8880", "1.28326"),
                       c("5.1000", "2.98728"),
                       c("4.9440", "2.88609"),
                       c("5.0900", "2.96437")),
    # omega_check_output.txt:65-71 (omega run) = :122-128 (alpha run)
    item_total = rbind(c("29.7780", "70.157", ".307", ".674"),
                       c("29.7760", "69.954", ".309", ".673"),
                       c("29.7920", "71.508", ".260", ".681"),
                       c("29.7740", "70.436", ".284", ".677"),
                       c("29.5620", "47.076", ".541", ".603"),
                       c("29.7180", "47.642", ".558", ".596"),
                       c("29.5720", "46.514", ".566", ".593"))
  ),
  check_weighted = list(
    n = "850.00",                                   # omega_check_output.txt:168
    item_stats = rbind(c("4.9087", "1.25674"),      # omega_check_output.txt:182-188
                       c("4.9239", "1.28245"),
                       c("4.8702", "1.20150"),
                       c("4.9258", "1.32246"),
                       c("5.0915", "2.96340"),
                       c("5.0601", "2.89594"),
                       c("5.2095", "2.89066")),
    # omega_check_output.txt:196-202
    item_total = rbind(c("30.0810", "68.144", ".295", ".665"),
                       c("30.0658", "67.728", ".306", ".663"),
                       c("30.1195", "69.699", ".234", ".675"),
                       c("30.0639", "67.956", ".281", ".667"),
                       c("29.8982", "45.598", ".536", ".591"),
                       c("29.9296", "46.889", ".519", ".597"),
                       c("29.7802", "45.124", ".576", ".573"))
  )
)

assert_reliability_tables <- function(res, ref, case, weighted = FALSE) {
  assert_spss_printed(if (weighted) res$weighted_n else res$n, ref$n,
                      paste(case, "valid N"))
  is_ <- res$item_statistics
  for (i in seq_len(nrow(ref$item_stats))) {
    lab <- sprintf("%s %s", case, is_$item[i])
    assert_spss_printed(is_$mean[i], ref$item_stats[i, 1], paste(lab, "mean"))
    assert_spss_printed(is_$sd[i], ref$item_stats[i, 2], paste(lab, "SD"))
    assert_spss_printed(is_$n[i], ref$n, paste(lab, "N"))
  }
  if (!is.null(ref$inter_item)) {
    items <- is_$item
    pairs <- utils::combn(items, 2)
    for (j in seq_len(ncol(pairs))) {
      assert_spss_printed(res$inter_item_cor[pairs[1, j], pairs[2, j]], ref$inter_item[j],
                          sprintf("%s r(%s, %s)", case, pairs[1, j], pairs[2, j]))
    }
  }
  it <- res$item_total
  cols <- c("scale_mean_if_deleted", "scale_var_if_deleted",
            "corrected_item_total_r", "alpha_if_deleted")
  for (i in seq_len(nrow(ref$item_total))) {
    for (k in seq_along(cols)) {
      assert_spss_printed(it[[cols[k]]][i], ref$item_total[i, k],
                          sprintf("%s %s %s", case, it$item[i], cols[k]))
    }
  }
}

test_that("Omega runs O1-O4: item statistics, correlations, item-total statistics", {
  quiet_rel <- function(...) suppressWarnings(reliability(...))
  assert_reliability_tables(
    quiet_rel(survey_data, trust_government, trust_media, trust_science),
    spss_omega_tables$O1, "O1")
  assert_reliability_tables(
    quiet_rel(survey_data, trust_government, trust_media, trust_science,
              weights = sampling_weight),
    spss_omega_tables$O2, "O2", weighted = TRUE)
  assert_reliability_tables(
    quiet_rel(survey_data, trust_government, trust_media, trust_science,
              life_satisfaction),
    spss_omega_tables$O3, "O3")
  assert_reliability_tables(
    quiet_rel(survey_data, trust_government, trust_media, trust_science,
              life_satisfaction, weights = sampling_weight),
    spss_omega_tables$O4, "O4", weighted = TRUE)
})

test_that("Omega check data: item statistics and item-total statistics", {
  skip_if_not(file.exists(omega_check_path), "omega_check.sav not available")
  skip_if_not_installed("haven")
  oc <- haven::zap_labels(haven::read_sav(omega_check_path))
  assert_reliability_tables(reliability(oc, item1:item7),
                            spss_omega_tables$check_unweighted, "omega_check")
  assert_reliability_tables(reliability(oc, item1:item7, weights = w),
                            spss_omega_tables$check_weighted,
                            "omega_check weighted", weighted = TRUE)
})


# =============================================================================
# SPSS 32 S8b: RELIABILITY under WEIGHT BY w_wide (weights_parity_output.txt)
# =============================================================================
test_that("SPSS 32 S8b: weighted alpha and item-total statistics (w_wide)", {
  d <- survey_data
  d$w_wide <- 0.35 + (d$id %% 10) * 0.30
  r <- reliability(d, trust_government, trust_media, trust_science, weights = w_wide)
  assert_spss_printed(r$weighted_n, "3625.45", "S8b valid N")      # weights_parity_output.txt:2238
  assert_spss_printed(r$alpha, ".025", "S8b Cronbach's alpha")     # weights_parity_output.txt:2247
  assert_spss_count(r$n_items, 3, label = "S8b N of items")         # weights_parity_output.txt:2247
  ref <- rbind(c("6.06", "2.404", ".016", ".005"),   # weights_parity_output.txt:2253
               c("6.26", "2.428", ".013", ".014"),   # weights_parity_output.txt:2255
               c("5.06", "2.712", ".007", ".029"))   # weights_parity_output.txt:2257
  it <- r$item_total
  cols <- c("scale_mean_if_deleted", "scale_var_if_deleted",
            "corrected_item_total_r", "alpha_if_deleted")
  for (i in 1:3) for (k in 1:4) {
    assert_spss_printed(it[[cols[k]]][i], ref[i, k],
                        sprintf("S8b %s %s", it$item[i], cols[k]))
  }
})
