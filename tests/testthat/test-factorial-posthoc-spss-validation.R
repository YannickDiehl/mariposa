# =============================================================================
# tukey_test() / scheffe_test() after factorial_anova() — SPSS VALIDATION
# =============================================================================
# Purpose: Validate the post-hoc tests of a factorial ANOVA against SPSS 32
#          UNIANOVA /POSTHOC=... (TUKEY).
# Reference: tests/spss_reference/outputs/audit_checks_output.txt
#            (syntax: tests/spss_reference/syntax/audit_checks.sps)
#   X5: UNIANOVA y BY A B /POSTHOC=A B(TUKEY) on tests/testthat/fixtures/spss/audit/tukey2f.csv
#   X6: UNIANOVA life_satisfaction BY education gender /POSTHOC=education(TUKEY)
#
# SPSS compares the observed level means with the error term of the full
# model ("Based on observed means. The error term is Mean Square(Error)"):
# SE = sqrt(MSE (1/n_i + 1/n_j)), studentized range with k levels and the
# error df of the model. For a factor with two levels (B in X5) SPSS prints
# no post-hoc table. SPSS lists both directions of every pair; mariposa
# returns I before J, the reversed rows are checked by mirroring them.
# Not available in mariposa: the homogeneous subsets tables.
# =============================================================================

library(testthat)
library(mariposa)

data(survey_data, envir = environment())

tukey2f <- read.csv(test_path("fixtures", "spss", "audit", "tukey2f.csv"))
tukey2f$A <- factor(tukey2f$A)
tukey2f$B <- factor(tukey2f$B)

spss_values <- list(
  X5 = list(
    bsf = list(
      c("A", "1", "40"),  # audit_checks_output.txt:257
      c("A", "2", "40"),  # audit_checks_output.txt:258
      c("A", "3", "40"),  # audit_checks_output.txt:259
      c("B", "1", "60"),  # audit_checks_output.txt:260
      c("B", "2", "60")   # audit_checks_output.txt:261
    ),
    # Tests of Between-Subjects Effects: source, SS, df, MS, F, Sig.
    effects = list(
      c("Corrected Model", "610.202", "5", "122.040", "113.803", ".000"),  # audit_checks_output.txt:267
      c("Intercept", "1101.455", "1", "1101.455", "1027.109", ".000"),  # audit_checks_output.txt:268
      c("A", "87.361", "2", "43.681", "40.732", ".000"),  # audit_checks_output.txt:269
      c("B", "518.275", "1", "518.275", "483.292", ".000"),  # audit_checks_output.txt:270
      c("A * B", "4.566", "2", "2.283", "2.129", ".124"),  # audit_checks_output.txt:271
      c("Error", "122.252", "114", "1.072"),  # audit_checks_output.txt:272
      c("Total", "1833.909", "120"),  # audit_checks_output.txt:273
      c("Corrected Total", "732.454", "119")   # audit_checks_output.txt:274
    ),
    r2 = c(".833", ".826"),  # audit_checks_output.txt:275
    # Multiple Comparisons (Tukey HSD): factor, I, J, Mean Difference,
    # Std. Error, Sig., Lower Bound, Upper Bound
    tukey = list(
      c("A", "1", "2", "-1.11938089", ".231558141", ".000", "-1.66926551", "-.56949626"),  # audit_checks_output.txt:283
      c("A", "1", "3", "-2.08818266", ".231558141", ".000", "-2.63806729", "-1.53829804"),  # audit_checks_output.txt:284
      c("A", "2", "1", "1.11938089", ".231558141", ".000", ".56949626", "1.66926551"),  # audit_checks_output.txt:285
      c("A", "2", "3", "-.96880178", ".231558141", ".000", "-1.51868641", "-.41891715"),  # audit_checks_output.txt:286
      c("A", "3", "1", "2.08818266", ".231558141", ".000", "1.53829804", "2.63806729"),  # audit_checks_output.txt:287
      c("A", "3", "2", ".96880178", ".231558141", ".000", ".41891715", "1.51868641")   # audit_checks_output.txt:288
    ),
    no_posthoc = "B"
  ),
  X6 = list(
    bsf = list(
      c("education", "Basic Secondary", "809"),  # audit_checks_output.txt:339
      c("education", "Intermediate Secondary", "618"),  # audit_checks_output.txt:340
      c("education", "Academic Secondary", "607"),  # audit_checks_output.txt:341
      c("education", "University", "387"),  # audit_checks_output.txt:342
      c("gender", "Male", "1149"),  # audit_checks_output.txt:343
      c("gender", "Female", "1272")   # audit_checks_output.txt:344
    ),
    effects = list(
      c("Corrected Model", "251.598", "7", "35.943", "29.243", ".000"),  # audit_checks_output.txt:350
      c("Intercept", "30768.008", "1", "30768.008", "25032.862", ".000"),  # audit_checks_output.txt:351
      c("education", "244.518", "3", "81.506", "66.313", ".000"),  # audit_checks_output.txt:352
      c("gender", "2.511", "1", "2.511", "2.043", ".153"),  # audit_checks_output.txt:353
      c("education * gender", "2.606", "3", ".869", ".707", ".548"),  # audit_checks_output.txt:354
      c("Error", "2965.830", "2413", "1.229"),  # audit_checks_output.txt:355
      c("Total", "35088.000", "2421"),  # audit_checks_output.txt:356
      c("Corrected Total", "3217.428", "2420")   # audit_checks_output.txt:357
    ),
    r2 = c(".078", ".076"),  # audit_checks_output.txt:358
    tukey = list(
      c("education", "Basic Secondary", "Intermediate Secondary", "-.50", ".059", ".000", "-.65", "-.34"),  # audit_checks_output.txt:367
      c("education", "Basic Secondary", "Academic Secondary", "-.65", ".060", ".000", "-.80", "-.50"),  # audit_checks_output.txt:369
      c("education", "Basic Secondary", "University", "-.84", ".069", ".000", "-1.02", "-.67"),  # audit_checks_output.txt:371
      c("education", "Intermediate Secondary", "Basic Secondary", ".50", ".059", ".000", ".34", ".65"),  # audit_checks_output.txt:372
      c("education", "Intermediate Secondary", "Academic Secondary", "-.15", ".063", ".075", "-.32", ".01"),  # audit_checks_output.txt:374
      c("education", "Intermediate Secondary", "University", "-.35", ".072", ".000", "-.53", "-.16"),  # audit_checks_output.txt:376
      c("education", "Academic Secondary", "Basic Secondary", ".65", ".060", ".000", ".50", ".80"),  # audit_checks_output.txt:377
      c("education", "Academic Secondary", "Intermediate Secondary", ".15", ".063", ".075", "-.01", ".32"),  # audit_checks_output.txt:379
      c("education", "Academic Secondary", "University", "-.19", ".072", ".037", "-.38", "-.01"),  # audit_checks_output.txt:381
      c("education", "University", "Basic Secondary", ".84", ".069", ".000", ".67", "1.02"),  # audit_checks_output.txt:382
      c("education", "University", "Intermediate Secondary", ".35", ".072", ".000", ".16", ".53"),  # audit_checks_output.txt:384
      c("education", "University", "Academic Secondary", ".19", ".072", ".037", ".01", ".38")   # audit_checks_output.txt:386
    ),
    no_posthoc = "gender"
  )
)


# Assert `actual` against the string SPSS printed: Display tier with the
# printed number of decimals; ".000" as a p-value is the "<.001" sentinel.
assert_printed <- function(actual, printed, label, p_value = FALSE) {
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

effect_cols <- c("ss", "df", "ms", "f", "p")

assert_model <- function(r, s, id) {
  for (row in s$bsf) {
    d <- r$descriptives
    assert_spss_count(sum(d$n[as.character(d[[row[1]]]) == row[2]]),
                      as.integer(row[3]),
                      sprintf("[%s] Between-Subjects N %s=%s", id, row[1], row[2]))
  }
  at <- r$anova_table
  expect_identical(at$source, vapply(s$effects, `[`, "", 1L))
  for (row in s$effects) {
    x <- at[at$source == row[1], , drop = FALSE]
    for (j in seq_along(row)[-1]) {
      col <- effect_cols[j - 1L]
      lab <- sprintf("[%s %s] %s", id, row[1], col)
      if (col == "df") {
        assert_spss_count(as.numeric(x$df), as.integer(row[j]), lab)
      } else {
        assert_printed(as.numeric(x[[col]]), row[j], lab, p_value = col == "p")
      }
    }
  }
  assert_printed(r$r_squared[["r_squared"]], s$r2[1], sprintf("[%s] R Squared", id))
  assert_printed(r$r_squared[["adj_r_squared"]], s$r2[2],
                 sprintf("[%s] Adjusted R Squared", id))
}

# One SPSS Multiple Comparisons row against the mariposa row of the pair
# (mirrored when SPSS lists J before I)
assert_tukey_row <- function(res, row, id) {
  fwd <- res$Factor == row[1] & res$Comparison == paste(row[2], "-", row[3])
  rev <- res$Factor == row[1] & res$Comparison == paste(row[3], "-", row[2])
  lab <- sprintf("[%s %s: %s vs %s]", id, row[1], row[2], row[3])
  expect_equal(sum(fwd) + sum(rev), 1L, label = paste(lab, "one row"))
  x <- res[fwd | rev, , drop = FALSE]
  sign <- if (any(fwd)) 1 else -1
  lower <- if (any(fwd)) x$conf_low else -x$conf_high
  upper <- if (any(fwd)) x$conf_high else -x$conf_low
  assert_printed(sign * x$Estimate, row[4], paste(lab, "Mean Difference"))
  assert_printed(x$SE, row[5], paste(lab, "Std. Error"))
  assert_printed(x$p_adjusted, row[6], paste(lab, "Sig."), p_value = TRUE)
  assert_printed(lower, row[7], paste(lab, "Lower Bound"))
  assert_printed(upper, row[8], paste(lab, "Upper Bound"))
}

test_that("X5: Tukey after a two-factor ANOVA uses the error term of the full model", {
  s <- spss_values$X5
  fa <- factorial_anova(tukey2f, dv = y, between = c(A, B))
  assert_model(fa, s, "X5")
  tk <- tukey_test(fa)
  for (row in s$tukey) assert_tukey_row(tk$results, row, "X5")
  # SPSS prints no post-hoc table for the two-level factor B
  expect_false(s$no_posthoc %in% tk$results$Factor)
  expect_identical(tk$skipped_factors, s$no_posthoc)
  out <- capture.output(print(tk))
  expect_true(any(grepl("No post-hoc test for B", out, fixed = TRUE)))
  out <- capture.output(print(summary(tk)))
  expect_true(any(grepl("No post-hoc test for B", out, fixed = TRUE)))
})

test_that("X6: Tukey after factorial_anova on survey_data matches SPSS", {
  s <- spss_values$X6
  fa <- factorial_anova(survey_data, dv = life_satisfaction,
                        between = c(education, gender))
  assert_model(fa, s, "X6")
  tk <- tukey_test(fa)
  for (row in s$tukey) assert_tukey_row(tk$results, row, "X6")
  expect_identical(unique(tk$results$Factor), "education")
  expect_identical(tk$skipped_factors, s$no_posthoc)
})

test_that("Scheffe after factorial_anova uses the same error term and level rule", {
  fa <- factorial_anova(tukey2f, dv = y, between = c(A, B))
  sc <- scheffe_test(fa)
  expect_identical(unique(sc$results$Factor), "A")
  expect_identical(sc$skipped_factors, "B")
  at <- fa$anova_table
  mse <- unname(at$ms[at$source == "Error"])
  # SE of the pair: sqrt(MSE (1/40 + 1/40)) = SPSS's Std. Error of X5
  for (se in sc$results$SE) {
    assert_printed(se, ".231558141", "[X5 Scheffe] Std. Error")  # audit_checks_output.txt:283
  }
  expect_equal(sc$results$SE, rep(sqrt(mse * (2 / 40)), 3))
  # Scheffe p from (k - 1) F with the model's error df
  f <- sc$results$Estimate^2 / (2 * mse * (2 / 40))
  expect_equal(sc$results$p_adjusted,
               stats::pf(f, 2, at$df[at$source == "Error"], lower.tail = FALSE))
})

test_that("a design without a factor of three or more levels gives no comparisons", {
  fa <- factorial_anova(survey_data, dv = life_satisfaction, between = c(gender, region))
  tk <- tukey_test(fa)
  expect_identical(nrow(tk$results), 0L)
  expect_identical(tk$skipped_factors, c("gender", "region"))
  out <- capture.output(print(tk))
  expect_true(any(grepl("No post-hoc comparisons available", out, fixed = TRUE)))
  expect_true(any(grepl("No post-hoc test for gender, region", out, fixed = TRUE)))
})
