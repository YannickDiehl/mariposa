# =============================================================================
# logistic_regression — PROPERTY-BASED VALIDATION (Charter Tier-4)
# =============================================================================
# Purpose: Validate that logistic_regression() correctly implements the
# SPSS LOGISTIC REGRESSION output formulas, without circular self-comparison.
#
# Strategy: where logistic_regression() wraps stats::glm(family=binomial),
# the wrapper's job is to expose specific SPSS-style derived quantities
# (Wald, Exp(B), pseudo-R^2, classification table, Hosmer-Lemeshow). We
# validate each derived quantity against its TEXTBOOK FORMULA evaluated
# independently — NOT against another mariposa call or a glm refit that
# already produces the same intermediate values.
#
# References:
#   - IBM SPSS Statistics Algorithms, "LOGISTIC REGRESSION" chapter
#   - Hosmer & Lemeshow (2013), Applied Logistic Regression, 3rd ed.
#
# The textbook-formula tests above the SPSS 32 section were captured
# 2026-05-19. The section "SPSS 32 REFERENCE" below asserts the SPSS 32
# LOGISTIC REGRESSION output value by value:
#   tests/spss_reference/outputs/logistic_regression_output.txt (1a-4b)
#   tests/spss_reference/outputs/weights_parity_output.txt (S6b-S6d)
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


data(survey_data, envir = environment())
survey_data$high_life <- as.integer(survey_data$life_satisfaction >= 4)
# A clean binary predictor for OR-from-2x2 cross-check
survey_data$is_female <- as.integer(survey_data$gender == "Female")


test_that("Wald = (B/SE)^2 exactly (catches wrapper formula errors)", {
  r <- logistic_regression(survey_data, high_life ~ age + income)
  for (i in seq_len(nrow(r$coef_table))) {
    B  <- as.numeric(r$coef_table$B[i])
    SE <- as.numeric(r$coef_table$S.E.[i])
    W  <- as.numeric(r$coef_table$Wald[i])
    assert_spss(W, (B / SE)^2,
                tier = "spec", what = "statistic",
                label = sprintf("Wald[%s] = (B/SE)^2", r$coef_table$Term[i]))
  }
})


test_that("Sig = pchisq(Wald, df=1, lower.tail=FALSE) exactly", {
  r <- logistic_regression(survey_data, high_life ~ age + income)
  for (i in seq_len(nrow(r$coef_table))) {
    W <- as.numeric(r$coef_table$Wald[i])
    p <- as.numeric(r$coef_table$Sig.[i])
    assert_spss(p, pchisq(W, df = 1, lower.tail = FALSE),
                tier = "spec", what = "p_value",
                label = sprintf("Sig[%s] from chi-sq", r$coef_table$Term[i]))
  }
})


test_that("Exp(B) = exp(B); for binary predictor matches OR from 2x2 table", {
  r <- logistic_regression(survey_data, high_life ~ is_female)

  # Exp(B) should equal exp(B) elementwise
  for (i in seq_len(nrow(r$coef_table))) {
    expB <- as.numeric(r$coef_table$`Exp(B)`[i])
    B    <- as.numeric(r$coef_table$B[i])
    assert_spss(expB, exp(B),
                tier = "spec", what = "statistic",
                label = sprintf("Exp(B) = exp(B) for %s", r$coef_table$Term[i]))
  }

  # For the single binary predictor, Exp(B) should equal the odds ratio
  # computed directly from the 2x2 table — completely independent of glm.
  d <- survey_data[stats::complete.cases(survey_data[, c("high_life", "is_female")]), ]
  tbl <- table(female = d$is_female, high = d$high_life)
  or_2x2 <- (tbl["1", "1"] * tbl["0", "0"]) / (tbl["1", "0"] * tbl["0", "1"])
  expB_is_female <- as.numeric(r$coef_table$`Exp(B)`[r$coef_table$Term == "is_female"])
  assert_spss(expB_is_female, or_2x2,
              tier = "display", precision = 4,
              label = "Exp(B) for binary predictor matches 2x2 OR")
})


test_that("CI for Exp(B) = exp(B +/- z_crit * SE)", {
  r <- logistic_regression(survey_data, high_life ~ age + income, conf.level = 0.95)
  z95 <- qnorm(0.975)
  for (i in seq_len(nrow(r$coef_table))) {
    B  <- as.numeric(r$coef_table$B[i])
    SE <- as.numeric(r$coef_table$S.E.[i])
    lo <- as.numeric(r$coef_table$CI_lower[i])
    hi <- as.numeric(r$coef_table$CI_upper[i])
    assert_spss(lo, exp(B - z95 * SE), tier = "display", precision = 5,
                label = sprintf("CI_lower[%s]", r$coef_table$Term[i]))
    assert_spss(hi, exp(B + z95 * SE), tier = "display", precision = 5,
                label = sprintf("CI_upper[%s]", r$coef_table$Term[i]))
  }
})


test_that("Cox & Snell and Nagelkerke R^2 match textbook formulas", {
  r <- logistic_regression(survey_data, high_life ~ age + income)
  d <- survey_data[stats::complete.cases(survey_data[, c("high_life","age","income")]), ]
  n <- nrow(d)

  # Independent computation of -2LL_null and -2LL_model
  null_fit <- glm(high_life ~ 1, data = d, family = binomial)
  full_fit <- glm(high_life ~ age + income, data = d, family = binomial)
  m2_null <- -2 * as.numeric(logLik(null_fit))
  m2_full <- -2 * as.numeric(logLik(full_fit))

  # Textbook formulas
  cs_expected   <- 1 - exp((m2_full - m2_null) / n)
  cs_max        <- 1 - exp(-m2_null / n)
  nagk_expected <- cs_expected / cs_max
  mcf_expected  <- 1 - (-0.5 * m2_full) / (-0.5 * m2_null)

  assert_spss(r$model_summary$cox_snell_r2, cs_expected,
              tier = "display", precision = 5, label = "Cox & Snell R^2")
  assert_spss(r$model_summary$nagelkerke_r2, nagk_expected,
              tier = "display", precision = 5, label = "Nagelkerke R^2")
  assert_spss(r$model_summary$mcfadden_r2, mcf_expected,
              tier = "display", precision = 5, label = "McFadden R^2")
  assert_spss(r$model_summary$minus2LL, m2_full,
              tier = "display", precision = 3, label = "-2 Log Likelihood")
})


test_that("Omnibus chi-sq = -2LL_null - -2LL_model (independent recomputation)", {
  r <- logistic_regression(survey_data, high_life ~ age + income)
  d <- survey_data[stats::complete.cases(survey_data[, c("high_life","age","income")]), ]

  null_fit <- glm(high_life ~ 1, data = d, family = binomial)
  full_fit <- glm(high_life ~ age + income, data = d, family = binomial)
  expected_chi <- -2 * as.numeric(logLik(null_fit)) - (-2 * as.numeric(logLik(full_fit)))

  assert_spss(r$omnibus_test$chi_sq, expected_chi,
              tier = "display", precision = 3,
              label = "Omnibus chi-sq from likelihood ratio")
  assert_spss_count(r$omnibus_test$df, 2L, label = "Omnibus df = number of predictors")
  assert_spss(r$omnibus_test$p,
              pchisq(expected_chi, df = 2, lower.tail = FALSE),
              tier = "spec", what = "p_value",
              label = "Omnibus p from chi-sq")
})


test_that("Classification accuracy reproducible from cutoff 0.5", {
  r <- logistic_regression(survey_data, high_life ~ age + income)
  d <- survey_data[stats::complete.cases(survey_data[, c("high_life","age","income")]), ]
  fit <- glm(high_life ~ age + income, data = d, family = binomial)
  pred_class <- as.integer(fitted(fit) >= 0.5)
  expected_pct <- mean(pred_class == d$high_life) * 100

  assert_spss(r$classification$overall_pct, expected_pct,
              tier = "display", precision = 2,
              label = "Overall classification %")
  assert_spss_count(r$classification$n_0, sum(d$high_life == 0),
                    label = "Classification N for class 0")
  assert_spss_count(r$classification$n_1, sum(d$high_life == 1),
                    label = "Classification N for class 1")
})


test_that("Weighted -2LL and pseudo-R^2 honor fractional weights unrounded", {
  # 0.6.15 fix: stats::logLik() on a binomial GLM ROUNDS prior weights
  # inside its aic() term (dbinom(round(m*y), round(m), mu)), which
  # distorted -2LL, the omnibus chi-square, and Cox & Snell / Nagelkerke
  # under fractional frequency weights. The oracle below hand-sums the
  # weighted Bernoulli log-likelihood from the fitted probabilities with
  # UNROUNDED weights — independent of logLik() and of the deviance slot
  # the implementation now uses. The earlier pseudo-R^2 test in this file
  # is unweighted (where logLik and deviance agree exactly), so it could
  # not catch this defect.
  r <- logistic_regression(survey_data, high_life ~ age + income,
                           weights = sampling_weight)

  d <- survey_data[stats::complete.cases(
    survey_data[, c("high_life", "age", "income", "sampling_weight")]), ]
  w <- d$sampling_weight
  y <- d$high_life

  fit <- suppressWarnings(
    glm(high_life ~ age + income, data = d, family = binomial,
        weights = sampling_weight)
  )
  p_hat <- fitted(fit)
  m2_full <- -2 * sum(w * (y * log(p_hat) + (1 - y) * log(1 - p_hat)))

  # The intercept-only MLE is the weighted mean of y — no glm refit needed.
  p0 <- weighted.mean(y, w)
  m2_null <- -2 * sum(w * (y * log(p0) + (1 - y) * log(1 - p0)))

  n_w <- sum(w)  # unrounded, Charter §5.1
  cs_expected   <- 1 - exp((m2_full - m2_null) / n_w)
  nagk_expected <- cs_expected / (1 - exp(-m2_null / n_w))

  assert_spss(r$model_summary$minus2LL, m2_full,
              tier = "display", precision = 3,
              label = "Weighted -2LL from hand-summed log-likelihood")
  assert_spss(r$omnibus_test$chi_sq, m2_null - m2_full,
              tier = "display", precision = 3,
              label = "Weighted omnibus chi-sq from hand-summed -2LLs")
  assert_spss(r$model_summary$cox_snell_r2, cs_expected,
              tier = "display", precision = 5,
              label = "Weighted Cox & Snell R^2 with unrounded sum(w)")
  assert_spss(r$model_summary$nagelkerke_r2, nagk_expected,
              tier = "display", precision = 5,
              label = "Weighted Nagelkerke R^2 with unrounded sum(w)")
})


test_that("Structural sanity: single predictor + n + Term names", {
  r <- logistic_regression(survey_data, high_life ~ age)
  expect_equal(nrow(r$coef_table), 2L)  # intercept + age
  expect_setequal(r$coef_table$Term, c("(Intercept)", "age"))
  expect_equal(r$n,
               sum(stats::complete.cases(survey_data[, c("high_life", "age")])))
})


# =============================================================================
# SPSS 32 REFERENCE
# =============================================================================
# Every value of the Block 1 tables, as printed by SPSS 32 (strings keep the
# printed decimals; the display tolerance is half a unit of the last one).
# Data as in tests/spss_reference/syntax/spss32_pending_references.sps:
# high_satisfaction = life_satisfaction >= 4, female = gender 2,
# east = region 1, w_wide = 0.35 + (id %% 10) * 0.30. Test 1d enters the
# factor education with its codes (factors = "numeric"). Grouped tests
# (3a-4b) are split by region: East, then West.

d32 <- survey_data
d32$w_wide <- 0.35 + (d32$id %% 10) * 0.30
d32$high_satisfaction <- ifelse(as.numeric(d32$life_satisfaction) >= 4, 1, 0)
d32$female <- ifelse(as.numeric(d32$gender) == 2, 1, 0)
d32$east <- ifelse(as.numeric(d32$region) == 1, 1, 0)

spss_logit <- list(
  "1a" = list(  # logistic_regression_output.txt:82-128
    formula = "high_satisfaction ~ age", weights = "", groups = 1, terms = c("age", "(Intercept)"),
    g = list(
      list(
        omnibus = c(".283", "1", ".595"),  # Model row
        msum = c("3298.239", ".000", ".000"),
        hl = c("13.915", "8", ".084"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "102", "103.835", "138", "136.165", "240"),
          c("2", "110", "97.743", "118", "130.257", "228"),
          c("3", "81", "94.763", "141", "127.237", "222"),
          c("4", "105", "98.667", "127", "133.333", "232"),
          c("5", "86", "94.098", "136", "127.902", "222"),
          c("6", "108", "111.945", "157", "153.055", "265"),
          c("7", "87", "92.634", "133", "127.366", "220"),
          c("8", "114", "97.358", "118", "134.642", "232"),
          c("9", "101", "101.958", "143", "142.042", "244"),
          c("10", "130", "130.998", "186", "185.002", "316")),
        cls = c("0", "1024", ".0", "0", "1397", "100.0", "57.7"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.001", ".002", ".283", "1", ".595", ".999", ".994", "1.003"),
          c(".376", ".129", "8.449", "1", ".004", "1.456", "", ""))
      )
    )
  ),
  "1b" = list(  # logistic_regression_output.txt:219-265
    formula = "high_satisfaction ~ trust_government + trust_media + trust_science", weights = "", groups = 1, terms = c("trust_government", "trust_media", "trust_science", "(Intercept)"),
    g = list(
      list(
        omnibus = c("4.623", "3", ".202"),  # Model row
        msum = c("2801.242", ".002", ".003"),
        hl = c("12.482", "8", ".131"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "95", "95.987", "118", "117.013", "213"),
          c("2", "103", "92.975", "107", "117.025", "210"),
          c("3", "77", "92.367", "136", "120.633", "213"),
          c("4", "103", "90.186", "108", "120.814", "211"),
          c("5", "95", "93.579", "127", "128.421", "222"),
          c("6", "86", "88.683", "129", "126.317", "215"),
          c("7", "75", "85.253", "135", "124.747", "210"),
          c("8", "84", "81.126", "120", "122.874", "204"),
          c("9", "81", "82.481", "132", "130.519", "213"),
          c("10", "61", "57.361", "94", "97.639", "155")),
        cls = c("0", "860", ".0", "0", "1206", "100.0", "58.4"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.008", ".038", ".040", "1", ".842", ".992", ".920", "1.070"),
          c(".080", ".039", "4.270", "1", ".039", "1.084", "1.004", "1.170"),
          c("-.026", ".043", ".346", "1", ".556", ".975", ".895", "1.061"),
          c(".256", ".210", "1.489", "1", ".222", "1.292", "", ""))
      )
    )
  ),
  "1c" = list(  # logistic_regression_output.txt:362-408
    formula = "high_satisfaction ~ age + income + environmental_concern + political_orientation", weights = "", groups = 1, terms = c("age", "income", "environmental_concern", "political_orientation", "(Intercept)"),
    g = list(
      list(
        omnibus = c("346.942", "4", ".000"),  # Model row
        msum = c("2194.155", ".170", ".228"),
        hl = c("153.922", "8", ".000"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "175", "139.486", "12", "47.514", "187"),
          c("2", "152", "121.445", "35", "65.555", "187"),
          c("3", "69", "109.696", "118", "77.304", "187"),
          c("4", "79", "97.926", "108", "89.074", "187"),
          c("5", "83", "86.933", "104", "100.067", "187"),
          c("6", "78", "75.250", "109", "111.750", "187"),
          c("7", "43", "63.100", "144", "123.900", "187"),
          c("8", "43", "48.232", "144", "138.768", "187"),
          c("9", "30", "32.936", "157", "154.064", "187"),
          c("10", "37", "13.996", "145", "168.004", "182")),
        cls = c("462", "327", "58.6", "259", "817", "75.9", "68.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.001", ".003", ".031", "1", ".861", ".999", ".994", "1.005"),
          c(".001", ".000", "254.498", "1", ".000", "1.001", "1.001", "1.001"),
          c(".032", ".053", ".371", "1", ".543", "1.033", ".931", "1.147"),
          c(".039", ".058", ".449", "1", ".503", "1.040", ".927", "1.166"),
          c("-2.545", ".390", "42.493", "1", ".000", ".078", "", ""))
      )
    )
  ),
  "1d" = list(  # logistic_regression_output.txt:511-554
    formula = "female ~ age + income + education", weights = "", groups = 1, terms = c("age", "income", "education", "(Intercept)"),
    g = list(
      list(
        omnibus = c(".839", "3", ".840"),  # Model row
        msum = c("3025.557", ".000", ".001"),
        hl = c("5.432", "8", ".711"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "107", "108.792", "112", "110.208", "219"),
          c("2", "104", "107.084", "115", "111.916", "219"),
          c("3", "113", "106.195", "106", "112.805", "219"),
          c("4", "108", "105.496", "111", "113.504", "219"),
          c("5", "96", "104.927", "123", "114.073", "219"),
          c("6", "111", "104.385", "108", "114.615", "219"),
          c("7", "110", "103.852", "109", "115.148", "219"),
          c("8", "95", "103.256", "124", "115.744", "219"),
          c("9", "102", "103.024", "118", "116.976", "220"),
          c("10", "100", "98.988", "114", "115.012", "214")),
        cls = c("20", "1026", "1.9", "27", "1113", "97.6", "51.8"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".001", ".003", ".303", "1", ".582", "1.001", ".996", "1.006"),
          c(".000", ".000", ".148", "1", ".701", "1.000", "1.000", "1.000"),
          c("-.012", ".050", ".061", "1", ".805", ".988", ".895", "1.090"),
          c(".098", ".178", ".306", "1", ".580", "1.103", "", ""))
      )
    )
  ),
  "2a" = list(  # logistic_regression_output.txt:647-693
    formula = "high_satisfaction ~ age", weights = "sampling_weight", groups = 1, terms = c("age", "(Intercept)"),
    g = list(
      list(
        omnibus = c(".297", "1", ".586"),  # Model row
        msum = c("3321.438", ".000", ".000"),
        hl = c("17.879", "8", ".022"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "103", "105.129", "139", "137.055", "242"),
          c("2", "114", "100.432", "120", "133.081", "234"),
          c("3", "82", "96.952", "145", "129.453", "226"),
          c("4", "105", "99.179", "127", "133.288", "232"),
          c("5", "86", "93.645", "134", "126.601", "220"),
          c("6", "108", "111.445", "155", "151.567", "263"),
          c("7", "105", "111.736", "159", "152.920", "265"),
          c("8", "116", "95.750", "111", "131.912", "228"),
          c("9", "91", "95.819", "138", "133.009", "229"),
          c("10", "123", "123.673", "175", "173.961", "298")),
        cls = c("0", "1034", ".0", "0", "1403", "100.0", "57.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.001", ".002", ".297", "1", ".586", ".999", ".994", "1.003"),
          c(".371", ".128", "8.414", "1", ".004", "1.450", "", ""))
      )
    )
  ),
  "2b" = list(  # logistic_regression_output.txt:784-830
    formula = "high_satisfaction ~ trust_government + trust_media + trust_science", weights = "sampling_weight", groups = 1, terms = c("trust_government", "trust_media", "trust_science", "(Intercept)"),
    g = list(
      list(
        omnibus = c("4.717", "3", ".194"),  # Model row
        msum = c("2821.761", ".002", ".003"),
        hl = c("8.549", "8", ".382"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "95", "97.074", "119", "117.283", "214"),
          c("2", "101", "93.173", "109", "117.225", "210"),
          c("3", "89", "97.600", "135", "126.923", "225"),
          c("4", "92", "79.010", "93", "105.418", "184"),
          c("5", "85", "87.536", "122", "119.879", "207"),
          c("6", "80", "84.712", "124", "119.234", "204"),
          c("7", "76", "84.071", "130", "121.454", "206"),
          c("8", "83", "84.754", "128", "126.775", "212"),
          c("9", "87", "81.836", "122", "127.338", "209"),
          c("10", "79", "78.077", "130", "130.855", "209")),
        cls = c("0", "868", ".0", "0", "1212", "100.0", "58.3"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.006", ".038", ".021", "1", ".884", ".994", ".923", "1.072"),
          c(".077", ".039", "3.997", "1", ".046", "1.080", "1.002", "1.166"),
          c("-.038", ".043", ".757", "1", ".384", ".963", ".885", "1.048"),
          c(".298", ".209", "2.032", "1", ".154", "1.347", "", ""))
      )
    )
  ),
  "2c" = list(  # logistic_regression_output.txt:927-973
    formula = "high_satisfaction ~ age + income + environmental_concern + political_orientation", weights = "sampling_weight", groups = 1, terms = c("age", "income", "environmental_concern", "political_orientation", "(Intercept)"),
    g = list(
      list(
        omnibus = c("354.016", "4", ".000"),  # Model row
        msum = c("2203.283", ".172", ".231"),
        hl = c("151.209", "8", ".000"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "175", "140.993", "14", "47.257", "188"),
          c("2", "155", "122.381", "33", "65.413", "188"),
          c("3", "68", "110.387", "120", "77.319", "188"),
          c("4", "80", "98.880", "108", "89.605", "188"),
          c("5", "82", "87.345", "106", "100.581", "188"),
          c("6", "80", "75.535", "108", "112.343", "188"),
          c("7", "45", "63.140", "142", "124.500", "188"),
          c("8", "42", "48.433", "147", "139.907", "188"),
          c("9", "32", "33.038", "156", "155.135", "188"),
          c("10", "36", "14.111", "149", "170.469", "185")),
        cls = c("466", "329", "58.6", "261", "822", "75.9", "68.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".000", ".003", ".003", "1", ".960", "1.000", ".994", "1.006"),
          c(".001", ".000", "258.933", "1", ".000", "1.001", "1.001", "1.001"),
          c(".028", ".053", ".287", "1", ".592", "1.029", ".927", "1.142"),
          c(".030", ".058", ".259", "1", ".611", "1.030", ".919", "1.154"),
          c("-2.558", ".389", "43.261", "1", ".000", ".077", "", ""))
      )
    )
  ),
  "3a" = list(  # logistic_regression_output.txt:1084-1149
    formula = "high_satisfaction ~ age", weights = "", groups = 2, terms = c("age", "(Intercept)"),
    g = list(
      list(
        omnibus = c(".738", "1", ".390"),  # Model row
        msum = c("631.079", ".002", ".002"),
        hl = c("17.943", "8", ".022"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "20", "20.860", "26", "25.140", "46"),
          c("2", "27", "20.590", "20", "26.410", "47"),
          c("3", "12", "18.919", "32", "25.081", "44"),
          c("4", "18", "18.251", "25", "24.749", "43"),
          c("5", "20", "20.572", "29", "28.428", "49"),
          c("6", "17", "19.505", "30", "27.495", "47"),
          c("7", "18", "18.864", "28", "27.136", "46"),
          c("8", "30", "20.172", "20", "29.828", "50"),
          c("9", "16", "19.765", "34", "30.235", "50"),
          c("10", "16", "16.503", "27", "26.497", "43")),
        cls = c("0", "194", ".0", "0", "271", "100.0", "58.3"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.005", ".005", ".737", "1", ".391", ".995", ".985", "1.006"),
          c(".576", ".297", "3.755", "1", ".053", "1.778", "", ""))
      ),
      list(
        omnibus = c(".031", "1", ".860"),  # Model row
        msum = c("2666.595", ".000", ".000"),
        hl = c("7.880", "8", ".445"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "77", "79.594", "109", "106.406", "186"),
          c("2", "87", "78.474", "97", "105.526", "184"),
          c("3", "70", "77.925", "113", "105.075", "183"),
          c("4", "83", "76.543", "97", "103.457", "180"),
          c("5", "88", "90.026", "124", "121.974", "212"),
          c("6", "71", "75.069", "106", "101.931", "177"),
          c("7", "68", "76.258", "112", "103.742", "180"),
          c("8", "91", "82.513", "104", "112.487", "195"),
          c("9", "88", "84.918", "113", "116.082", "201"),
          c("10", "107", "108.680", "151", "149.320", "258")),
        cls = c("0", "830", ".0", "0", "1126", "100.0", "57.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".000", ".003", ".031", "1", ".860", "1.000", ".994", "1.005"),
          c(".329", ".144", "5.237", "1", ".022", "1.390", "", ""))
      )
    )
  ),
  "3b" = list(  # logistic_regression_output.txt:1274-1339
    formula = "high_satisfaction ~ trust_government + trust_media + trust_science", weights = "", groups = 2, terms = c("trust_government", "trust_media", "trust_science", "(Intercept)"),
    g = list(
      list(
        omnibus = c("3.579", "3", ".311"),  # Model row
        msum = c("542.852", ".009", ".012"),
        hl = c("10.713", "8", ".218"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "22", "20.175", "20", "21.825", "42"),
          c("2", "16", "20.543", "29", "24.457", "45"),
          c("3", "21", "18.876", "22", "24.124", "43"),
          c("4", "10", "16.599", "29", "22.401", "39"),
          c("5", "14", "13.246", "18", "18.754", "32"),
          c("6", "22", "17.024", "20", "24.976", "42"),
          c("7", "13", "13.853", "22", "21.147", "35"),
          c("8", "17", "14.165", "20", "22.835", "37"),
          c("9", "14", "14.512", "26", "25.488", "40"),
          c("10", "16", "16.006", "33", "32.994", "49")),
        cls = c("0", "165", ".0", "2", "237", "99.2", "58.7"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.014", ".087", ".026", "1", ".873", ".986", ".832", "1.169"),
          c("-.075", ".093", ".642", "1", ".423", ".928", ".773", "1.114"),
          c("-.168", ".102", "2.706", "1", ".100", ".845", ".691", "1.033"),
          c("1.204", ".498", "5.843", "1", ".016", "3.333", "", ""))
      ),
      list(
        omnibus = c("7.258", "3", ".064"),  # Model row
        msum = c("2252.047", ".004", ".006"),
        hl = c("9.100", "8", ".334"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "71", "77.515", "97", "90.485", "168"),
          c("2", "81", "76.842", "87", "91.158", "168"),
          c("3", "76", "74.638", "91", "92.362", "167"),
          c("4", "68", "63.867", "80", "84.133", "148"),
          c("5", "80", "69.053", "81", "91.947", "161"),
          c("6", "62", "70.714", "107", "98.286", "169"),
          c("7", "66", "73.337", "116", "108.663", "182"),
          c("8", "65", "69.451", "109", "104.549", "174"),
          c("9", "64", "61.351", "99", "101.649", "163"),
          c("10", "62", "58.232", "100", "103.768", "162")),
        cls = c("0", "695", ".0", "0", "967", "100.0", "58.2"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.008", ".043", ".034", "1", ".853", ".992", ".912", "1.079"),
          c(".115", ".043", "7.146", "1", ".008", "1.122", "1.031", "1.221"),
          c(".008", ".048", ".031", "1", ".861", "1.008", ".918", "1.108"),
          c(".043", ".233", ".034", "1", ".854", "1.044", "", ""))
      )
    )
  ),
  "4a" = list(  # logistic_regression_output.txt:1472-1537
    formula = "high_satisfaction ~ age", weights = "sampling_weight", groups = 2, terms = c("age", "(Intercept)"),
    g = list(
      list(
        omnibus = c("1.079", "1", ".299"),  # Model row
        msum = c("661.309", ".002", ".003"),
        hl = c("15.234", "8", ".055"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "22", "22.545", "28", "26.765", "49"),
          c("2", "29", "21.619", "20", "27.577", "49"),
          c("3", "13", "20.153", "34", "26.659", "47"),
          c("4", "22", "22.613", "31", "30.761", "53"),
          c("5", "19", "20.450", "30", "28.504", "49"),
          c("6", "17", "19.503", "30", "27.828", "47"),
          c("7", "21", "20.631", "30", "30.181", "51"),
          c("8", "28", "20.196", "23", "30.590", "51"),
          c("9", "18", "19.548", "32", "30.826", "50"),
          c("10", "14", "15.375", "27", "25.648", "41")),
        cls = c("0", "203", ".0", "0", "285", "100.0", "58.5"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.005", ".005", "1.077", "1", ".299", ".995", ".984", "1.005"),
          c(".627", ".290", "4.672", "1", ".031", "1.872", "", ""))
      ),
      list(
        omnibus = c(".011", "1", ".918"),  # Model row
        msum = c("2659.132", ".000", ".000"),
        hl = c("6.802", "8", ".558"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "82", "88.207", "124", "117.620", "206"),
          c("2", "94", "84.567", "104", "113.153", "198"),
          c("3", "77", "77.831", "105", "104.304", "182"),
          c("4", "72", "73.921", "101", "99.202", "173"),
          c("5", "78", "75.588", "99", "101.563", "177"),
          c("6", "71", "74.960", "105", "100.836", "176"),
          c("7", "67", "75.524", "110", "101.707", "177"),
          c("8", "91", "82.535", "102", "111.285", "194"),
          c("9", "86", "83.876", "111", "113.271", "197"),
          c("10", "112", "114.119", "156", "154.568", "269")),
        cls = c("0", "831", ".0", "0", "1118", "100.0", "57.3"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".000", ".003", ".011", "1", ".918", "1.000", ".994", "1.005"),
          c(".310", ".143", "4.700", "1", ".030", "1.363", "", ""))
      )
    )
  ),
  "4b" = list(  # logistic_regression_output.txt:1654-1719
    formula = "high_satisfaction ~ trust_government + trust_media + trust_science", weights = "sampling_weight", groups = 2, terms = c("trust_government", "trust_media", "trust_science", "(Intercept)"),
    g = list(
      list(
        omnibus = c("4.925", "3", ".177"),  # Model row
        msum = c("568.326", ".012", ".016"),
        hl = c("8.619", "8", ".375"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "21", "18.499", "17", "19.317", "38"),
          c("2", "17", "20.064", "26", "23.122", "43"),
          c("3", "21", "18.973", "22", "23.381", "42"),
          c("4", "11", "17.865", "31", "23.876", "42"),
          c("5", "17", "16.988", "24", "23.931", "41"),
          c("6", "20", "17.463", "23", "25.886", "43"),
          c("7", "17", "16.586", "25", "25.617", "42"),
          c("8", "19", "15.101", "21", "25.057", "40"),
          c("9", "13", "14.596", "28", "26.642", "41"),
          c("10", "16", "16.050", "36", "35.468", "52")),
        cls = c("4", "168", "2.2", "3", "249", "98.7", "59.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.030", ".085", ".122", "1", ".727", ".971", ".822", "1.146"),
          c("-.076", ".091", ".701", "1", ".403", ".927", ".775", "1.108"),
          c("-.196", ".101", "3.780", "1", ".052", ".822", ".675", "1.002"),
          c("1.362", ".486", "7.839", "1", ".005", "3.904", "", ""))
      ),
      list(
        omnibus = c("7.029", "3", ".071"),  # Model row
        msum = c("2245.904", ".004", ".006"),
        hl = c("7.990", "8", ".434"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "71", "75.199", "92", "88.194", "163"),
          c("2", "81", "79.168", "91", "93.041", "172"),
          c("3", "77", "73.960", "88", "90.767", "165"),
          c("4", "71", "71.794", "95", "94.400", "166"),
          c("5", "91", "78.666", "91", "103.587", "182"),
          c("6", "67", "71.296", "105", "100.858", "172"),
          c("7", "52", "63.423", "104", "93.451", "157"),
          c("8", "68", "66.681", "98", "99.311", "166"),
          c("9", "61", "61.655", "102", "101.708", "163"),
          c("10", "56", "53.814", "93", "94.769", "149")),
        cls = c("0", "696", ".0", "0", "960", "100.0", "58.0"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c("-.001", ".043", ".000", "1", ".988", ".999", ".919", "1.087"),
          c(".113", ".043", "6.969", "1", ".008", "1.120", "1.030", "1.218"),
          c(".001", ".048", ".001", "1", ".978", "1.001", ".911", "1.100"),
          c(".045", ".233", ".037", "1", ".848", "1.046", "", ""))
      )
    )
  ),
  "S6b" = list(  # weights_parity_output.txt:1707-1753
    formula = "high_satisfaction ~ age + income", weights = "w_wide", groups = 1, terms = c("age", "income", "(Intercept)"),
    g = list(
      list(
        omnibus = c("603.652", "2", ".000"),  # Model row
        msum = c("4296.333", ".155", ".208"),
        hl = c("229.215", "8", ".000"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "329", "261.910", "30", "97.040", "359"),
          c("2", "270", "229.300", "91", "131.800", "361"),
          c("3", "146", "206.304", "212", "151.846", "358"),
          c("4", "165", "186.936", "196", "173.514", "360"),
          c("5", "159", "166.643", "198", "190.257", "357"),
          c("6", "144", "146.256", "213", "211.094", "357"),
          c("7", "90", "124.170", "271", "235.930", "360"),
          c("8", "76", "96.703", "281", "260.247", "357"),
          c("9", "62", "69.538", "298", "290.712", "360"),
          c("10", "80", "32.641", "287", "334.009", "367")),
        cls = c("881", "640", "57.9", "489", "1588", "76.5", "68.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".002", ".002", "1.029", "1", ".310", "1.002", ".998", "1.006"),
          c(".001", ".000", "453.616", "1", ".000", "1.001", "1.001", "1.001"),
          c("-2.293", ".163", "198.828", "1", ".000", ".101", "", ""))
      )
    )
  ),
  "S6c" = list(  # weights_parity_output.txt:1840-1879
    formula = "high_satisfaction ~ female + east", weights = "", groups = 1, terms = c("female", "east", "(Intercept)"),
    g = list(
      list(
        omnibus = c("2.545", "2", ".280"),  # Model row
        msum = c("3295.976", ".001", ".001"),
        hl = c("2.651", "2", ".266"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "414", "406.222", "507", "514.778", "921"),
          c("2", "91", "98.778", "137", "129.222", "228"),
          c("3", "416", "423.778", "619", "611.222", "1035"),
          c("4", "103", "95.222", "134", "141.778", "237")),
        cls = c("0", "1024", ".0", "0", "1397", "100.0", "57.7"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".129", ".082", "2.467", "1", ".116", "1.138", ".968", "1.338"),
          c(".032", ".105", ".092", "1", ".761", "1.032", ".841", "1.267"),
          c(".237", ".063", "14.159", "1", ".000", "1.267", "", ""))
      )
    )
  ),
  "S6d" = list(  # weights_parity_output.txt:1966-2005
    formula = "high_satisfaction ~ female + east", weights = "sampling_weight", groups = 1, terms = c("female", "east", "(Intercept)"),
    g = list(
      list(
        omnibus = c("2.588", "2", ".274"),  # Model row
        msum = c("3319.146", ".001", ".001"),
        hl = c("3.043", "2", ".218"),
        hl_table = rbind(  # group, obs0, exp0, obs1, exp1, total
          c("1", "412", "403.425", "499", "507.140", "911"),
          c("2", "94", "102.870", "144", "135.813", "239"),
          c("3", "419", "427.703", "619", "610.369", "1038"),
          c("4", "108", "99.764", "141", "149.526", "249")),
        cls = c("0", "1034", ".0", "0", "1403", "100.0", "57.6"),  # obs0: pred0 pred1 %; obs1: pred0 pred1 %; overall %
        coefs = rbind(  # B, S.E., Wald, df, Sig., Exp(B), lower, upper
          c(".127", ".082", "2.385", "1", ".122", "1.135", ".966", "1.334"),
          c(".049", ".103", ".228", "1", ".633", "1.050", ".859", "1.284"),
          c(".229", ".063", "13.148", "1", ".000", "1.257", "", ""))
      )
    )
  )
)

# Fit one reference model; returns the list of (group) results
fit_spss_logit <- function(id) {
  m <- spss_logit[[id]]
  dat <- if (m$groups == 2) dplyr::group_by(d32, region) else d32
  args <- list(dat, stats::as.formula(m$formula))
  if (nzchar(m$weights)) args$weights <- m$weights
  if (id == "1d") args$factors <- "numeric"
  fit <- suppressMessages(do.call(logistic_regression, args))
  if (m$groups == 2) fit$groups else list(fit)
}
spss_logit_fits <- lapply(stats::setNames(nm = names(spss_logit)), fit_spss_logit)

# Display-tier assertion against a printed SPSS value
assert_printed <- function(actual, printed, label, what = NULL) {
  dp <- if (grepl(".", printed, fixed = TRUE)) nchar(sub(".*\\.", "", printed)) else 0L
  assert_spss(actual, as.numeric(printed), tier = "display", precision = dp,
              what = what, label = label)
}


test_that("SPSS 32: Hosmer-Lemeshow test and contingency table (18 tests)", {
  for (id in names(spss_logit)) {
    for (g in seq_along(spss_logit[[id]]$g)) {
      s <- spss_logit[[id]]$g[[g]]
      hl <- spss_logit_fits[[id]][[g]]$hosmer_lemeshow
      lab <- sprintf("%s group %d HL", id, g)
      assert_printed(hl$chi_sq, s$hl[1], paste(lab, "chi-square"))
      assert_spss_count(hl$df, as.integer(s$hl[2]), label = paste(lab, "df"))
      assert_printed(hl$p, s$hl[3], paste(lab, "Sig."), what = "p_value")
      st <- s$hl_table
      tab <- hl$table
      assert_spss_count(nrow(tab), nrow(st), label = paste(lab, "number of groups"))
      cols <- c("observed_0", "expected_0", "observed_1", "expected_1", "total")
      for (i in seq_len(nrow(st))) {
        for (j in seq_along(cols)) {
          assert_printed(tab[[cols[j]]][i], st[i, j + 1],
                         sprintf("%s table group %s %s", lab, st[i, 1], cols[j]))
        }
      }
    }
  }
})


test_that("Hosmer-Lemeshow does not depend on the row order", {
  set.seed(7)
  shuffled <- d32[sample(nrow(d32)), ]
  a <- logistic_regression(d32, high_satisfaction ~ female + east)
  b <- logistic_regression(shuffled, high_satisfaction ~ female + east)
  expect_equal(b$hosmer_lemeshow$chi_sq, a$hosmer_lemeshow$chi_sq)
  expect_equal(b$hosmer_lemeshow$table, a$hosmer_lemeshow$table)
  a <- logistic_regression(d32, high_satisfaction ~ female + east,
                           weights = sampling_weight)
  b <- logistic_regression(shuffled, high_satisfaction ~ female + east,
                           weights = sampling_weight)
  expect_equal(b$hosmer_lemeshow$chi_sq, a$hosmer_lemeshow$chi_sq)
  expect_equal(b$hosmer_lemeshow$table, a$hosmer_lemeshow$table)
})


test_that("Hosmer-Lemeshow with fewer than three groups has no p-value", {
  r <- logistic_regression(d32, high_satisfaction ~ female)
  expect_equal(nrow(r$hosmer_lemeshow$table), 2L)
  expect_equal(r$hosmer_lemeshow$df, 0L)
  expect_true(is.na(r$hosmer_lemeshow$p))
  out <- capture.output(print(summary(r)))
  expect_true(any(grepl("Hosmer and Lemeshow Test", out, fixed = TRUE)))
})


test_that("summary() prints the Hosmer-Lemeshow contingency table", {
  r <- spss_logit_fits[["S6c"]][[1]]
  out <- capture.output(print(summary(r)))
  expect_true(any(grepl("Contingency Table for Hosmer and Lemeshow Test", out,
                        fixed = TRUE)))
  expect_true(any(grepl("1035", out, fixed = TRUE)))
  out_off <- capture.output(print(summary(r, hosmer_lemeshow = FALSE)))
  expect_false(any(grepl("Contingency Table", out_off, fixed = TRUE)))
})


test_that("SPSS 32: classification table, each weighted cell rounded", {
  for (id in names(spss_logit)) {
    for (g in seq_along(spss_logit[[id]]$g)) {
      s <- spss_logit[[id]]$g[[g]]$cls
      cl <- spss_logit_fits[[id]][[g]]$classification
      lab <- sprintf("%s group %d classification", id, g)
      cells <- c(cl$correct_0, cl$incorrect_0, cl$incorrect_1, cl$correct_1)
      names(cells) <- c("obs 0 pred 0", "obs 0 pred 1", "obs 1 pred 0",
                        "obs 1 pred 1")
      spss_cells <- as.integer(s[c(1, 2, 4, 5)])
      for (j in seq_along(cells)) {
        assert_spss_count(cells[[j]], spss_cells[j],
                          label = paste(lab, names(cells)[j]))
      }
      assert_printed(cl$pct_correct_0, s[3], paste(lab, "% correct 0"))
      assert_printed(cl$pct_correct_1, s[6], paste(lab, "% correct 1"))
      assert_printed(cl$overall_pct, s[7], paste(lab, "overall %"))
    }
  }
})


test_that("SPSS 32: Variables in the Equation (B, S.E., Wald, Sig., Exp(B), CI)", {
  cols <- c("B", "S.E.", "Wald", "df", "Sig.", "Exp(B)", "CI_lower", "CI_upper")
  for (id in names(spss_logit)) {
    terms <- spss_logit[[id]]$terms
    for (g in seq_along(spss_logit[[id]]$g)) {
      s <- spss_logit[[id]]$g[[g]]$coefs
      ct <- spss_logit_fits[[id]][[g]]$coef_table
      for (i in seq_along(terms)) {
        row <- ct[ct$Term == terms[i], ]
        for (j in seq_along(cols)) {
          if (!nzchar(s[i, j])) next  # no interval for the constant
          lab <- sprintf("%s group %d %s %s", id, g, terms[i], cols[j])
          if (cols[j] == "df") {
            assert_spss_count(row$df, as.integer(s[i, j]), label = lab)
          } else {
            assert_printed(row[[cols[j]]], s[i, j], lab,
                           what = if (cols[j] == "Sig.") "p_value")
          }
        }
      }
    }
  }
})


test_that("SPSS 32: omnibus test and model summary", {
  for (id in names(spss_logit)) {
    for (g in seq_along(spss_logit[[id]]$g)) {
      s <- spss_logit[[id]]$g[[g]]
      r <- spss_logit_fits[[id]][[g]]
      lab <- sprintf("%s group %d", id, g)
      assert_printed(r$omnibus_test$chi_sq, s$omnibus[1], paste(lab, "omnibus chi-square"))
      assert_spss_count(r$omnibus_test$df, as.integer(s$omnibus[2]),
                        label = paste(lab, "omnibus df"))
      assert_printed(r$omnibus_test$p, s$omnibus[3], paste(lab, "omnibus Sig."),
                     what = "p_value")
      assert_printed(r$model_summary$minus2LL, s$msum[1], paste(lab, "-2LL"))
      assert_printed(r$model_summary$cox_snell_r2, s$msum[2], paste(lab, "Cox & Snell"))
      assert_printed(r$model_summary$nagelkerke_r2, s$msum[3], paste(lab, "Nagelkerke"))
    }
  }
})



# =============================================================================
# SPSS 32: Case Processing Summary and the Step / Block omnibus rows
# =============================================================================
# "Included in Analysis" is the unweighted number of cases, $n of an
# unweighted result. Under WEIGHT BY SPSS still prints the unweighted
# count, while $n (and the "N" of print() and summary()) is the rounded
# sum of weights, the total of the classification table: the unweighted
# count of a weighted fit is not reported by logistic_regression() and not
# asserted. With /METHOD=ENTER in one block the Step
# and Block rows of the omnibus test repeat the Model row, which the
# omnibus test above asserts; here they are asserted against their own
# lines. Not computed by logistic_regression(): Missing Cases, the
# percentages and Unselected Cases of the Case Processing Summary, the
# Block 0 tables (classification, constant-only model, score tests of the
# Variables not in the Equation) and the iteration count footnote.
spss_logit_cases <- list(
  # Included in Analysis per group; lines of the Step / Block rows
  "1a" = list(n = 2421, cite = "logistic_regression_output.txt:44, 85-86"),
  "1b" = list(n = 2066, cite = "logistic_regression_output.txt:179, 222-223"),
  "1c" = list(n = 1865, cite = "logistic_regression_output.txt:321, 365-366"),
  "1d" = list(n = 2186, cite = "logistic_regression_output.txt:472, 514-515"),
  "2a" = list(n = 2421, cite = "logistic_regression_output.txt:609, 650-651"),
  "2b" = list(n = 2066, cite = "logistic_regression_output.txt:744, 787-788"),
  "2c" = list(n = 1865, cite = "logistic_regression_output.txt:886, 930-931"),
  "3a" = list(n = c(465, 1956), cite = "logistic_regression_output.txt:1032, 1037, 1087-1091"),
  "3b" = list(n = c(404, 1662), cite = "logistic_regression_output.txt:1212, 1217, 1277-1281"),
  "4a" = list(n = c(465, 1956), cite = "logistic_regression_output.txt:1420, 1425, 1475-1479"),
  "4b" = list(n = c(404, 1662), cite = "logistic_regression_output.txt:1592, 1597, 1657-1661"),
  "S6b" = list(n = 2115, cite = "weights_parity_output.txt:1668, 1710-1711"),
  "S6c" = list(n = 2421, cite = "weights_parity_output.txt:1801, 1843-1844"),
  "S6d" = list(n = 2421, cite = "weights_parity_output.txt:1927, 1969-1970")
)

test_that("SPSS 32: cases included and the Step / Block omnibus rows", {
  expect_setequal(names(spss_logit_cases), names(spss_logit))
  for (id in names(spss_logit_cases)) {
    for (g in seq_along(spss_logit[[id]]$g)) {
      r <- spss_logit_fits[[id]][[g]]
      s <- spss_logit[[id]]$g[[g]]
      lab <- sprintf("%s group %d (%s)", id, g, spss_logit_cases[[id]]$cite)
      if (!nzchar(spss_logit[[id]]$weights)) {
        assert_spss_count(r$n, spss_logit_cases[[id]]$n[g],
                          label = paste(lab, "Included in Analysis"))
      }
      for (row in c("Step", "Block")) {
        assert_printed(r$omnibus_test$chi_sq, s$omnibus[1], paste(lab, row, "chi-square"))
        assert_spss_count(r$omnibus_test$df, as.integer(s$omnibus[2]),
                          label = paste(lab, row, "df"))
        assert_printed(r$omnibus_test$p, s$omnibus[3], paste(lab, row, "Sig."),
                       what = "p_value")
      }
    }
  }
})
