# =============================================================================
# Weighted percentiles — SPSS VALIDATION (SPSS 32)
# =============================================================================
# Purpose: Validate the weighted percentile rule of .w_quantile() (used by
#          describe(), w_median(), w_quantile() and w_iqr()) against SPSS 32
#          FREQUENCIES /PERCENTILES and EXAMINE /PERCENTILES=HAVERAGE under
#          WEIGHT BY.
# Reference: tests/spss_reference/outputs/audit_checks_output.txt, sections
#            X1-X4 (syntax: tests/spss_reference/syntax/audit_checks.sps,
#            data: tests/spss_reference/data/audit/pct_*.csv)
#
# SPSS rule (frequency weights): distinct values x_j with summed weights
# c_j and cumulative weights cc_j, W = sum(w), tp = (W + 1) p.
# tp < cc_1 -> x_1; i = max{cc_j <= tp}; g = tp - cc_i; g >= 1 -> x_{i+1},
# else (1 - g) x_i + g x_{i+1}; i = k -> system-missing ("."). Until 0.7.5
# mariposa divided g by c_{i+1}, which moved every weighted percentile that
# falls between two values (X3: 45.17 instead of 45.50).
#
# Scenarios: X1 aggregated counts (with zero weights), X2 a percentile SPSS
# leaves system-missing, X3 integer and fractional weights, X4 survey_data
# by region x gender with sampling_weight (the grouped weighted scenario).
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)

data(survey_data, envir = environment())

audit_csv <- function(name) {
  read.csv(test_path("..", "spss_reference", "data", "audit", name))
}

# Every value of an SPSS Statistics table: N (valid), median and the
# requested percentiles. SPSS prints four decimals.
check_percentiles <- function(res, var, expected, label) {
  for (nm in setdiff(names(expected), c("N", "Missing"))) {
    col <- if (nm == "Median") paste0(var, "_Median") else paste0(var, "_", nm)
    assert_spss(res[[col]][1], expected[[nm]], tier = "display", precision = 4,
                label = sprintf("%s %s %s", label, var, nm))
  }
  # describe() keeps N = sum(w) unrounded; SPSS prints the rounded count
  for (nm in intersect(names(expected), c("N", "Missing"))) {
    assert_spss(res[[paste0(var, "_", nm)]][1], expected[[nm]],
                tier = "display", precision = 0,
                label = sprintf("%s %s %s", label, var, nm))
  }
}

# ---- X1: aggregated counts, zero weights ----------------------------------

test_that("X1: weighted percentiles of aggregated counts match SPSS", {
  d <- audit_csv("pct_agg.csv")
  r <- describe(d, x, weights = w, show = c("median", "quantiles"))$results
  # audit_checks_output.txt:28-33 (FREQUENCIES); EXAMINE HAVERAGE :68-71
  # prints the same 1.0000 2.0000 3.0000
  check_percentiles(r, "x", c(N = 30, Missing = 0, Median = 2, Q25 = 1,
                              Q50 = 2, Q75 = 3), "X1 FREQUENCIES")
  q <- w_quantile(d, x, weights = w, probs = c(0.25, 0.5, 0.75))$results
  for (i in 1:3) {
    assert_spss(unname(q[[i]]), c(1, 2, 3)[i], tier = "display",
                precision = 4,
                label = sprintf("X1 EXAMINE HAVERAGE percentile %d", c(25, 50, 75)[i]))
  }
})

# ---- X2: SPSS leaves the 75th percentile system-missing --------------------

test_that("X2: a percentile above the last cumulative weight is NA as in SPSS", {
  d <- audit_csv("pct_two.csv")
  r <- describe(d, x, weights = w, show = c("median", "quantiles"))$results
  # audit_checks_output.txt:99-104: N 3, Median 2, P25 1, P50 2, P75 "."
  check_percentiles(r, "x", c(N = 3, Missing = 0, Median = 2, Q25 = 1,
                              Q50 = 2), "X2")
  # SPSS prints system-missing for P75: tp = 4 * .75 = 3 reaches W = 3
  expect_true(is.na(r$x_Q75))
  expect_true(is.na(as.numeric(w_quantile(d$x, weights = d$w, probs = 0.75))))
  expect_true(is.na(as.numeric(w_iqr(d$x, weights = d$w))))
})

# ---- X3: integer and fractional weights ------------------------------------

x3_probs <- c(0.10, 0.25, 0.50, 0.75, 0.90)

test_that("X3: weighted percentiles with integer weights match SPSS", {
  d <- audit_csv("pct_mix.csv")
  # audit_checks_output.txt:127-134 (WEIGHT BY w)
  expected <- c(N = 81, Missing = 0, Median = 50, Q10 = 42, Q25 = 45.5,
                Q50 = 50, Q75 = 54, Q90 = 62)
  r <- describe(d, x, weights = w, show = c("median", "quantiles"),
                probs = x3_probs)$results
  check_percentiles(r, "x", expected, "X3 integer")

  q <- w_quantile(d, x, weights = w, probs = x3_probs)$results
  pcts <- expected[c("Q10", "Q25", "Q50", "Q75", "Q90")]
  for (i in seq_along(pcts)) {
    assert_spss(unname(q[[i]]), unname(pcts[i]), tier = "display",
                precision = 4, label = sprintf("X3 integer w_quantile %s", names(pcts)[i]))
  }
  assert_spss(w_median(d, x, weights = w)$results$weighted_median, 50,
              tier = "display", precision = 4, label = "X3 integer w_median")
  assert_spss(w_iqr(d, x, weights = w)$results$weighted_iqr, 54 - 45.5,
              tier = "display", precision = 4, label = "X3 integer w_iqr")
})

test_that("X3: weighted percentiles with fractional weights match SPSS", {
  d <- audit_csv("pct_mix.csv")
  # audit_checks_output.txt:156-163 (WEIGHT BY wf)
  expected <- c(N = 67, Missing = 0, Median = 49.03, Q10 = 41, Q25 = 43,
                Q50 = 49.03, Q75 = 54, Q90 = 67.37)
  r <- describe(d, x, weights = wf, show = c("median", "quantiles"),
                probs = x3_probs)$results
  check_percentiles(r, "x", expected, "X3 fractional")

  q <- w_quantile(d, x, weights = wf, probs = x3_probs)$results
  pcts <- expected[c("Q10", "Q25", "Q50", "Q75", "Q90")]
  for (i in seq_along(pcts)) {
    assert_spss(unname(q[[i]]), unname(pcts[i]), tier = "display",
                precision = 4, label = sprintf("X3 fractional w_quantile %s", names(pcts)[i]))
  }
  assert_spss(w_median(d, x, weights = wf)$results$weighted_median, 49.03,
              tier = "display", precision = 4, label = "X3 fractional w_median")
  assert_spss(w_iqr(d, x, weights = wf)$results$weighted_iqr, 54 - 43,
              tier = "display", precision = 4, label = "X3 fractional w_iqr")
})

# ---- X4: survey_data by region x gender (sampling_weight) ------------------

test_that("X4: grouped weighted percentiles of survey_data match SPSS", {
  # audit_checks_output.txt:190-213 (SPLIT FILE LAYERED BY region gender)
  spss_x4 <- list(
    "East.Male" = list(
      age    = c(N = 249, Missing = 0, Median = 52, Q25 = 39, Q50 = 52, Q75 = 64),
      income = c(N = 218, Missing = 32, Median = 3800, Q25 = 2800, Q50 = 3800,
                 Q75 = 4800)),
    "East.Female" = list(
      age    = c(N = 260, Missing = 0, Median = 53, Q25 = 40, Q50 = 53,
                 Q75 = 63.3162),
      income = c(N = 232, Missing = 28, Median = 3500, Q25 = 2700, Q50 = 3500,
                 Q75 = 4400)),
    "West.Male" = list(
      age    = c(N = 945, Missing = 0, Median = 50, Q25 = 38, Q50 = 50, Q75 = 62),
      income = c(N = 830, Missing = 115, Median = 3500, Q25 = 2700, Q50 = 3500,
                 Q75 = 4521.3602)),
    "West.Female" = list(
      age    = c(N = 1062, Missing = 0, Median = 49, Q25 = 38, Q50 = 49, Q75 = 62),
      income = c(N = 921, Missing = 141, Median = 3500, Q25 = 2700, Q50 = 3500,
                 Q75 = 4600))
  )

  res <- survey_data %>%
    group_by(region, gender) %>%
    describe(age, income, weights = sampling_weight,
             show = c("median", "quantiles"))
  r <- res$results

  for (key in names(spss_x4)) {
    parts <- strsplit(key, ".", fixed = TRUE)[[1]]
    row <- r[as.character(r$region) == parts[1] &
               as.character(r$gender) == parts[2], ]
    expect_equal(nrow(row), 1L)
    for (v in c("age", "income")) {
      check_percentiles(row, v, spss_x4[[key]][[v]], paste("X4", key))
    }

    # w_median() and w_quantile() give the same values per group
    sub <- survey_data[as.character(survey_data$region) == parts[1] &
                         as.character(survey_data$gender) == parts[2], ]
    for (v in c("age", "income")) {
      e <- spss_x4[[key]][[v]]
      assert_spss(as.numeric(w_median(sub[[v]], weights = sub$sampling_weight)),
                  e[["Median"]], tier = "display", precision = 4,
                  label = sprintf("X4 %s %s w_median", key, v))
      q <- as.numeric(w_quantile(sub[[v]], weights = sub$sampling_weight,
                                 probs = c(0.25, 0.75)))
      assert_spss(unname(q[1]), e[["Q25"]], tier = "display", precision = 4,
                  label = sprintf("X4 %s %s w_quantile 25", key, v))
      assert_spss(unname(q[2]), e[["Q75"]], tier = "display", precision = 4,
                  label = sprintf("X4 %s %s w_quantile 75", key, v))
    }
  }
})

# ---- Rule properties --------------------------------------------------------

test_that("integer weights equal Type 6 on the replicated cases", {
  d <- audit_csv("pct_mix.csv")
  expanded <- rep(d$x, d$w)
  probs <- c(0.05, 0.1, 0.25, 0.4, 0.5, 0.6, 0.75, 0.9)
  expect_equal(unname(mariposa:::.w_quantile(d$x, d$w, probs)),
               unname(quantile(expanded, probs, type = 6)))
})

test_that("zero weights are ignored and Min/Max stay the extremes", {
  d <- audit_csv("pct_agg.csv")      # x = 1, 2 carry two extra cases of weight 0
  expect_equal(unname(mariposa:::.w_quantile(d$x, d$w, c(0, 0.5, 1))), c(1, 2, 3))
  expect_equal(unname(mariposa:::.w_quantile(c(1, 9, 2), c(1, 0, 1), 1)), 2)
})

# ---- Edge cases: unweighted and weighted, SPSS 32 FREQUENCIES --------------
# Reference: tests/spss_reference/outputs/percentile_edges_output.txt
# (syntax: tests/spss_reference/syntax/percentile_edges.sps). The same rule
# holds without weights: a percentile whose position (n + 1) p reaches n is
# system-missing, unless all cases share one value.

test_that("percentile edges match SPSS 32 unweighted and weighted", {
  probs <- c(0.25, 0.5, 0.75, 0.9)
  check_edge <- function(x, w, expected, label) {
    q <- unname(as.numeric(w_quantile(x, weights = w, probs = probs)))
    q <- q[seq_along(expected)]
    for (i in seq_along(expected)) {
      if (is.na(expected[i])) {
        expect_true(is.na(q[i]), label = sprintf("%s P%g is NA", label, probs[i] * 100))
      } else {
        assert_spss(q[i], expected[i], tier = "display", precision = 4,
                    label = sprintf("%s P%g", label, probs[i] * 100))
      }
    }
  }
  # A: all cases share one value
  check_edge(c(4, 4, 4), NULL, c(4, 4, 4, 4), "A")
  # B and C: SPSS prints "." for P75 and P90
  check_edge(c(1, 1, 2), NULL, c(1, 1, NA, NA), "B")
  check_edge(c(1, 2), NULL, c(1, 1.5, NA, NA), "C")
  # D and E: a single weighted case gives its value everywhere
  check_edge(5, 1, c(5, 5, 5), "D")
  check_edge(5, 2.5, c(5, 5, 5), "E")
  # F: weights of 1 equal the unweighted analysis
  check_edge(c(1, 2, 3), c(1, 1, 1), c(1, 2, NA, NA), "F")
  check_edge(c(1, 2, 3), NULL, c(1, 2, NA, NA), "F unweighted")
  # Medians as SPSS prints them
  assert_spss(as.numeric(w_median(c(1, 2))), 1.5, tier = "display",
              precision = 4, label = "C median")
  assert_spss(as.numeric(w_median(5, weights = 1)), 5, tier = "display",
              precision = 4, label = "D median")
})
