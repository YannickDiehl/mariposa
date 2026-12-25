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
