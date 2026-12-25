# =============================================================================
# EDGE CASES THAT USED TO FAIL SILENTLY OR CRYPTICALLY
# =============================================================================

test_that("friedman_test() with only tied ranks explains the missing result", {
  d <- data.frame(a = rep(1, 10), b = rep(1, 10), c = rep(1, 10))
  expect_warning(r <- friedman_test(d, a, b, c), "all ranks are tied")
  expect_true(is.na(r$results$chi_squared))
  expect_output(print(r), "not computed")
  # some tied cases are fine
  d2 <- data.frame(a = c(1, 2, 3, 1), b = c(1, 2, 3, 2), c = c(1, 2, 3, 3))
  expect_no_warning(r2 <- friedman_test(d2, a, b, c))
  expect_true(is.finite(r2$results$chi_squared))
})

test_that("mann_whitney() with 3 or more groups points to kruskal_wallis()", {
  err <- expect_error(mann_whitney(survey_data, age, group = education),
                      "must have exactly 2 groups")
  expect_match(conditionMessage(err), "kruskal_wallis()", fixed = TRUE)
  expect_equal(rlang::call_name(err$call), "mann_whitney")
  # grouped data may still use different pairs per group
  r <- mann_whitney(dplyr::group_by(survey_data, region), age, group = gender)
  expect_equal(nrow(as.data.frame(r)), 2)
})

# =============================================================================
# chisq_gof(): empty factor levels are categories
# =============================================================================
# Reference: SPSS 32, tests/spss_reference/outputs/audit_checks_output.txt,
# section X11 (survey_data.sav, SELECT IF education <> 4):
#   NPAR TESTS /CHISQUARE=education(1,4) /EXPECTED=30 30 20 20.
#   NPAR TESTS /CHISQUARE=education /EXPECTED=30 30 20.
# The range (1,4) counts the empty category 4; without a range SPSS uses
# the observed values. In chisq_gof() an `expected` value for every level
# of a factor plays the role of the range; otherwise the observed values
# are the categories.
# Every value of both Frequencies and Test Statistics tables is asserted.
# =============================================================================

test_that("X11: chisq_gof() counts unobserved factor levels like an SPSS range", {
  d <- survey_data[as.integer(survey_data$education) != 4, ]
  r <- chisq_gof(d, education, expected = c(30, 30, 20, 20))
  f <- r$frequencies
  # audit_checks_output.txt:788-794 (Frequencies)
  expect_equal(as.character(f$category),
               c("Basic Secondary", "Intermediate Secondary",
                 "Academic Secondary", "University"))
  for (i in 1:4) {
    assert_spss_count(f$observed[i], c(841, 629, 631, 0)[i],
                      label = paste("X11 range observed", i))
    assert_spss(f$expected[i], c(630.3, 630.3, 420.2, 420.2)[i],
                tier = "display", precision = 1,
                label = paste("X11 range expected", i))
    assert_spss(f$residual[i], c(210.7, -1.3, 210.8, -420.2)[i],
                tier = "display", precision = 1,
                label = paste("X11 range residual", i))
  }
  assert_spss_count(r$results$n, 2101, label = "X11 range total")
  # audit_checks_output.txt:796-801 (Test Statistics)
  assert_spss(r$results$chi_squared, 596.388, tier = "display", precision = 3,
              label = "X11 range chi-square")
  assert_spss_count(r$results$df, 3, label = "X11 range df")
  assert_spss(r$results$p_value, 0.000, tier = "display", precision = 3,
              what = "p_value", label = "X11 range Asymp. Sig.")
})

test_that("X11: without a range (observed values) chisq_gof() matches SPSS", {
  d <- survey_data[as.integer(survey_data$education) != 4, ]
  # the factor keeps its unused level; 3 expected values = observed values
  r <- chisq_gof(d, education, expected = c(30, 30, 20))
  f <- r$frequencies
  # audit_checks_output.txt:825-831 (Frequencies)
  for (i in 1:3) {
    assert_spss_count(f$observed[i], c(841, 629, 631)[i],
                      label = paste("X11 observed", i))
    assert_spss(f$expected[i], c(787.9, 787.9, 525.3)[i],
                tier = "display", precision = 1,
                label = paste("X11 expected", i))
    assert_spss(f$residual[i], c(53.1, -158.9, 105.8)[i],
                tier = "display", precision = 1,
                label = paste("X11 residual", i))
  }
  assert_spss_count(r$results$n, 2101, label = "X11 total")
  # audit_checks_output.txt:833-838 (Test Statistics)
  assert_spss(r$results$chi_squared, 56.910, tier = "display", precision = 3,
              label = "X11 chi-square")
  assert_spss_count(r$results$df, 2, label = "X11 df")
  assert_spss(r$results$p_value, 0.000, tier = "display", precision = 3,
              what = "p_value", label = "X11 Asymp. Sig.")
})

test_that("efa() warns about Heywood cases of the ML extraction", {
  d <- dplyr::filter(survey_data, region == "West")
  expect_warning(
    efa(d, trust_government, trust_media, trust_science, life_satisfaction,
        environmental_concern, political_orientation, extraction = "ml",
        n_factors = 3),
    "Heywood case"
  )
  # PCA has no communality bound and no warning
  expect_no_warning(
    efa(d, trust_government, trust_media, trust_science, life_satisfaction,
        environmental_concern, political_orientation, n_factors = 3)
  )
})
