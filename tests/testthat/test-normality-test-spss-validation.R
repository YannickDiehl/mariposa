# =============================================================================
# normality_test — SPSS VALIDATION (SPSS 32 EXAMINE, Tests of Normality)
# =============================================================================
# Reference: normality_test_output.txt
#   N1  EXAMINE VARIABLES=age income life_satisfaction /PLOT NPPLOT
#   N2  EXAMINE VARIABLES=age income BY gender /PLOT NPPLOT
# Every value SPSS prints is asserted: Case Processing Summary (valid,
# missing, total N) and Tests of Normality (KS statistic, df, Lilliefors
# p, Shapiro-Wilk W, df, p). SPSS excludes cases listwise across all
# listed variables (and the factor), the default of normality_test().
#
# Further checks against independent implementations:
#   - KS statistic: stats::ks.test() against N(mean, sd).
#   - Lilliefors p: nortest::lillie.test() (Dallal-Wilkinson; skipped when
#     nortest is not installed), also in the p > 0.1 branch.
#   - Shapiro-Wilk: wiring against stats::shapiro.test().
#
# The weighted scenarios do not apply: normality_test() takes no weights
# argument, as SPSS EXAMINE's Tests of Normality are unweighted.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


data(survey_data, envir = environment())

# One row per variable (and group): valid N, missing N, total N,
# KS statistic, KS p, Shapiro-Wilk W, Shapiro-Wilk p (df = valid N), valid
# percent.
# SPSS ".000" is asserted as 0 at three decimals.
normality_ref <- list(
  # normality_test_output.txt:37-39 (Case Processing Summary), 46-48
  N1 = rbind(
    age               = c(2115, 385, 2500, 0.027, 0.001, 0.990, 0.000, 84.6),
    income            = c(2115, 385, 2500, 0.079, 0.000, 0.962, 0.000, 84.6),
    life_satisfaction = c(2115, 385, 2500, 0.204, 0.000, 0.884, 0.000, 84.6)
  ),
  # normality_test_output.txt:90-93, 99-102 (BY gender)
  N2 = rbind(
    "age|Male"      = c(1046, 148, 1194, 0.029, 0.034, 0.989, 0.000, 87.6),
    "age|Female"    = c(1140, 166, 1306, 0.035, 0.003, 0.990, 0.000, 87.3),
    "income|Male"   = c(1046, 148, 1194, 0.080, 0.000, 0.960, 0.000, 87.6),
    "income|Female" = c(1140, 166, 1306, 0.081, 0.000, 0.965, 0.000, 87.3)
  )
)

assert_normality_row <- function(row, ref, case) {
  assert_spss_count(row$n, ref[1], label = paste(case, "valid N"))
  assert_spss_count(row$n_missing, ref[2], label = paste(case, "missing N"))
  assert_spss_count(row$n + row$n_missing, ref[3], label = paste(case, "total N"))
  assert_spss(row$n / (row$n + row$n_missing) * 100, ref[8], tier = "display",
              precision = 1, label = paste(case, "valid percent"))
  assert_spss(row$n_missing / (row$n + row$n_missing) * 100, 100 - ref[8],
              tier = "display", precision = 1, label = paste(case, "missing percent"))
  assert_spss(row$ks_statistic, ref[4], tier = "display", precision = 3,
              label = paste(case, "KS statistic"))
  assert_spss_count(row$ks_df, ref[1], label = paste(case, "KS df"))
  assert_spss(row$ks_p, ref[5], tier = "display", precision = 3,
              label = paste(case, "Lilliefors p"))
  assert_spss(row$shapiro_w, ref[6], tier = "display", precision = 3,
              label = paste(case, "Shapiro-Wilk W"))
  assert_spss_count(row$ks_df, ref[1], label = paste(case, "Shapiro-Wilk df"))
  assert_spss(row$shapiro_p, ref[7], tier = "display", precision = 3,
              label = paste(case, "Shapiro-Wilk p"))
}


test_that("N1: listwise Tests of Normality match SPSS 32 EXAMINE", {
  r <- normality_test(survey_data, age, income, life_satisfaction)
  for (v in rownames(normality_ref$N1)) {
    assert_normality_row(r$results[r$results$Variable == v, ],
                         normality_ref$N1[v, ], paste("N1", v))
  }
})


test_that("N2: Tests of Normality BY gender match SPSS 32 EXAMINE", {
  r <- survey_data |> group_by(gender) |> normality_test(age, income)
  for (k in rownames(normality_ref$N2)) {
    vg <- strsplit(k, "|", fixed = TRUE)[[1]]
    row <- r$results[r$results$Variable == vg[1] &
                       as.character(r$results$gender) == vg[2], ]
    expect_equal(nrow(row), 1L)
    assert_normality_row(row, normality_ref$N2[k, ], paste("N2", k))
  }
})


test_that("missing = 'pairwise' tests each variable on its own valid values", {
  rp <- normality_test(survey_data, age, income, missing = "pairwise")
  rl <- normality_test(survey_data, age, income)
  expect_equal(rp$results$n, c(sum(!is.na(survey_data$age)),
                               sum(!is.na(survey_data$income))))
  expect_equal(rl$results$n, rep(sum(complete.cases(survey_data[c("age", "income")])), 2))
  # a single variable gives the same result either way
  expect_equal(normality_test(survey_data, age)$results,
               normality_test(survey_data, age, missing = "pairwise")$results)
  expect_error(normality_test(survey_data, age, missing = "casewise"),
               "must be one of")
  out <- capture.output(print(summary(rp)))
  expect_true(any(grepl("pairwise", out)))
})


test_that("a Lilliefors p above .200 is shown as the lower bound .200", {
  set.seed(42)
  d <- tibble(x = rnorm(80))
  r <- normality_test(d, x)
  expect_gt(r$results$ks_p, 0.2)         # the computed value is kept
  out <- capture.output(print(r))
  expect_true(any(grepl("p >= 0.200", out, fixed = TRUE)))
  s <- capture.output(print(summary(r)))
  expect_true(any(grepl(".200*", s, fixed = TRUE)))
  expect_true(any(grepl("lower bound of the true significance", s)))
})


test_that("KS statistic equals ks.test() distance against fitted normal", {
  r <- normality_test(survey_data, age, income, missing = "pairwise")
  for (v in c("age", "income")) {
    x <- survey_data[[v]]
    x <- x[!is.na(x)]
    ref <- suppressWarnings(
      stats::ks.test(x, "pnorm", mean = mean(x), sd = stats::sd(x))
    )
    row <- r$results[r$results$Variable == v, ]
    assert_spss(row$ks_statistic, unname(ref$statistic),
                tier = "display", precision = 5,
                label = sprintf("KS statistic for %s vs ks.test()", v))
    assert_spss_count(row$ks_df, length(x),
                      label = sprintf("KS df = n for %s", v))
  }
})


test_that("Lilliefors p matches the independent nortest implementation", {
  skip_if_not_installed("nortest")
  r <- normality_test(survey_data, age, income, life_satisfaction,
                      missing = "pairwise")
  for (v in c("age", "income", "life_satisfaction")) {
    x <- survey_data[[v]]
    x <- x[!is.na(x)]
    ref <- nortest::lillie.test(x)
    row <- r$results[r$results$Variable == v, ]
    assert_spss(row$ks_statistic, unname(ref$statistic),
                tier = "display", precision = 5,
                label = sprintf("Lilliefors D for %s vs nortest", v))
    assert_spss(row$ks_p, ref$p.value,
                tier = "display", precision = 5,
                label = sprintf("Lilliefors p for %s vs nortest", v))
  }
})


test_that("Lilliefors p agrees with nortest in the p > 0.1 branch too", {
  skip_if_not_installed("nortest")
  # A genuinely normal small sample exercises the Stephens polynomial
  # branch of the approximation (p > 0.1).
  set.seed(42)
  x <- rnorm(80)
  d <- tibble(x = x)
  r <- normality_test(d, x)
  ref <- nortest::lillie.test(x)
  assert_spss(r$results$ks_p[1], ref$p.value,
              tier = "display", precision = 5,
              label = "Lilliefors p (upper branch) vs nortest")
})


test_that("Shapiro-Wilk wiring: W and p match stats::shapiro.test()", {
  r <- normality_test(survey_data, age)
  x <- survey_data$age[!is.na(survey_data$age)]
  ref <- stats::shapiro.test(x)
  assert_spss(r$results$shapiro_w[1], unname(ref$statistic),
              tier = "display", precision = 5,
              label = "Shapiro-Wilk W wiring")
  assert_spss(r$results$shapiro_p[1], ref$p.value,
              tier = "display", precision = 5,
              label = "Shapiro-Wilk p wiring")
})


test_that("Shapiro-Wilk is NA above n = 5000 (SPSS convention), KS still computed", {
  set.seed(42)
  d <- tibble(x = rnorm(6000))
  r <- normality_test(d, x)
  expect_true(is.na(r$results$shapiro_w[1]))
  expect_true(is.na(r$results$shapiro_p[1]))
  expect_false(is.na(r$results$ks_statistic[1]))
  assert_spss_count(r$results$n[1], 6000L, label = "n above SW limit")
})


test_that("Constant and too-short variables yield NA instead of erroring", {
  d <- tibble(const = rep(1, 50), short = c(1, 2, rep(NA, 48)))
  # 0.7.4 (EDGE-13): each untestable variable is named in a warning
  expect_warning(
    expect_warning(r <- normality_test(d, const, short, missing = "pairwise"),
                   "const"),
    "short"
  )
  expect_true(all(is.na(r$results$ks_statistic)))
  expect_true(all(is.na(r$results$shapiro_w)))
  assert_spss_count(r$results$n[r$results$Variable == "short"], 2L,
                    label = "n for too-short variable")
})


test_that("Grouped results equal per-subset ungrouped results (SPSS EXAMINE BY)", {
  rg <- survey_data |> group_by(gender) |> normality_test(age)
  for (g in unique(survey_data$gender)) {
    sub <- survey_data[survey_data$gender == g, ]
    ru <- normality_test(sub, age)
    row <- rg$results[rg$results$gender == g, ]
    assert_spss(row$ks_statistic, ru$results$ks_statistic[1],
                tier = "display", precision = 6,
                label = sprintf("grouped KS == subset KS (%s)", g))
    assert_spss(row$shapiro_w, ru$results$shapiro_w[1],
                tier = "display", precision = 6,
                label = sprintf("grouped W == subset W (%s)", g))
    assert_spss_count(row$n, ru$results$n[1],
                      label = sprintf("grouped n == subset n (%s)", g))
  }
})
