
#' Test If Two Groups Differ
#'
#' @description
#' \code{t_test()} helps you determine if two groups have different average values.
#' For example, do men and women have different satisfaction scores? Does Region A
#' spend more than Region B? Is this year better than last year?
#'
#' The test tells you:
#' - **Whether the difference is statistically significant**
#' - **How big the difference is** (effect sizes)
#' - **The likely range of the true difference** (confidence interval)
#'
#' @param data Your survey data (a data frame or tibble)
#' @param ... The numeric variables to test. List multiple variables or use
#'   tidyselect helpers like \code{starts_with("trust")}.
#' @param group The variable that defines your two groups (e.g., gender, region).
#'   Must have exactly two categories. Leave empty for one-sample tests.
#' @param weights Optional survey weights for population-representative
#'   results. Give a column name (unquoted or as a string), an expression such
#'   as \code{sampling_weight * 2}, or a numeric vector with one weight per row.
#' @param var.equal Should we assume equal variances? (Default: FALSE)
#'   \itemize{
#'     \item \code{FALSE}: Safer, works even if groups vary differently (Welch's test)
#'     \item \code{TRUE}: Traditional approach, assumes equal spread (Student's test)
#'   }
#' @param mu Comparison value (Default: 0). For two-sample tests, usually 0.
#'   For one-sample tests, your benchmark value.
#' @param alternative Direction of the test:
#'   \itemize{
#'     \item \code{"two.sided"} (default): Any difference
#'     \item \code{"greater"}: First group is higher
#'     \item \code{"less"}: First group is lower
#'   }
#' @param conf.level Confidence level for intervals (Default: 0.95 = 95%)
#'
#' @return Test results showing whether groups differ, including:
#' - t-statistic and p-value for statistical significance
#' - Mean difference and confidence interval (one-sample tests: mean minus
#'   \code{mu} and the interval of that difference, as in the SPSS
#'   One-Sample Test)
#' - Effect sizes (Cohen's d, Hedges' g, Glass' Delta)
#' - Group statistics (mean, SD, standard error of the mean, sample size)
#' - A \code{note} column that explains why a variable (or group) was not
#'   computed, e.g. no variance or only one group with valid data
#'   Use \code{summary()} for the full SPSS-style output with toggleable sections.
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: Is the difference statistically significant?
#' - p < 0.001: Very strong evidence of a difference
#' - p < 0.01: Strong evidence of a difference
#' - p < 0.05: Moderate evidence of a difference
#' - p >= 0.05: No significant difference found
#'
#' **Effect Sizes** (How big is the difference?):
#' - **Cohen's d**: The standard measure
#'   - |d| < 0.2: Negligible difference
#'   - |d| = 0.2-0.5: Small difference
#'   - |d| = 0.5-0.8: Medium difference
#'   - |d| > 0.8: Large difference
#' - **Hedges' g**: Corrected for small samples
#' - **Glass' Delta**: Uses the SD of the second (control) group only
#'
#' **Confidence Interval**: Range where the true difference likely falls
#' - If it includes 0, groups may not differ
#' - Width indicates precision (narrower = more precise)
#'
#' ## When to Use This
#'
#' Use t-test when:
#' - You have exactly two groups to compare
#' - Your outcome variable is numeric (continuous)
#' - Groups are independent (different people in each)
#' - Data is roughly normally distributed (or n >= 30 per group)
#'
#' Don't use when:
#' - You have more than two groups (use ANOVA)
#' - Data is severely skewed with small samples (use Mann-Whitney)
#' - Groups are paired or matched (use wilcoxon_test())
#' - Variables are categorical (use chi-square)
#'
#' ## Reading the Output
#'
#' The results show both variance assumptions:
#' - **Welch's test** (var.equal = FALSE): Safer, doesn't assume equal variances
#' - **Student's test** (var.equal = TRUE): Traditional, assumes equal variances
#'
#' A result with t = 2.45, p = 0.015, d = 0.62 means:
#' - Groups are 2.45 standard errors apart (t-statistic)
#' - 1.5% chance this is due to random variation (p-value)
#' - Medium-sized practical difference (Cohen's d)
#'
#' ## Tips for Success
#'
#' - Always check sample sizes (aim for 30+ per group)
#' - Consider both statistical significance AND effect size
#' - Use weights for population-level conclusions
#' - Plot your data first to check assumptions
#' - Report confidence intervals along with p-values
#'
#' @seealso
#' \code{\link[stats]{t.test}} for the base R t-test function.
#'
#' \code{\link{print.t_test}} for printing results.
#'
#' \code{\link[dplyr]{group_by}} for grouped analyses.
#'
#' \code{\link{summary.t_test}} for detailed output with toggleable sections.
#'
#' @references
#' Cohen, J. (1988). Statistical Power Analysis for the Behavioral Sciences (2nd ed.).
#' Lawrence Erlbaum Associates.
#'
#' Hedges, L. V. (1981). Distribution theory for Glass's estimator of effect size
#' and related estimators. Journal of Educational Statistics, 6(2), 107-128.
#'
#' Glass, G. V. (1976). Primary, secondary, and meta-analysis of research.
#' Educational Researcher, 5(10), 3-8.
#'
#' Welch, B. L. (1947). The generalization of "Student's" problem when several
#' different population variances are involved. Biometrika, 34(1-2), 28-35.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#'
#' # Basic two-sample test
#' survey_data %>%
#'   t_test(life_satisfaction, group = gender)
#'
#' # With survey weights
#' survey_data %>%
#'   t_test(life_satisfaction, group = gender, weights = sampling_weight)
#'
#' # Multiple variables
#' survey_data %>%
#'   t_test(age, income, life_satisfaction, group = region, weights = sampling_weight)
#'
#' # One-sample test against a benchmark
#' survey_data %>%
#'   t_test(life_satisfaction, mu = 5, weights = sampling_weight)
#'
#' # Grouped analysis
#' survey_data %>%
#'   group_by(region) %>%
#'   t_test(life_satisfaction, group = gender, weights = sampling_weight)
#'
#' # Equal variance assumption
#' survey_data %>%
#'   t_test(life_satisfaction, group = gender, var.equal = TRUE)
#'
#' # One-sided test
#' survey_data %>%
#'   t_test(income, group = gender, alternative = "greater")
#'
#' # Using tidyselect helpers
#' survey_data %>%
#'   t_test(starts_with("trust"), group = gender, weights = sampling_weight)
#'
#' # Store results for further analysis
#' result <- survey_data %>%
#'   t_test(life_satisfaction, group = gender, weights = sampling_weight)
#' print(result)
#'
#' # --- Three-layer output ---
#' result <- t_test(survey_data, life_satisfaction, group = gender)
#' result              # compact one-line summary
#' summary(result)     # full detailed output with all sections
#' summary(result, effect_sizes = FALSE)  # hide effect sizes
#'
#' @family hypothesis_tests
#' @export
t_test <- function(data, ..., group = NULL, weights = NULL,
                  var.equal = FALSE, mu = 0, alternative = c("two.sided", "less", "greater"),
                  conf.level = 0.95) {
  .check_required("data")

  # Input validation
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }

  alternative <- .match_choice(alternative)

  # Validate conf.level
  if (!is.numeric(conf.level) || length(conf.level) != 1 ||
      conf.level <= 0 || conf.level >= 1) {
    cli_abort("{.arg conf.level} must be a single number between 0 and 1 (exclusive).")
  }

  # Check if data is grouped
  is_grouped <- inherits(data, "grouped_df")
  grp_vars <- if (is_grouped) dplyr::group_vars(data) else NULL

  # Arguments t.test() users try that t_test() does not have: they would
  # land in `...` and fail inside tidyselect ("Can't select columns with
  # TRUE", "Variable x is not numeric")
  dot_names <- names(rlang::enquos(...))
  if ("paired" %in% dot_names) {
    cli_abort(c(
      "Paired t-tests are not supported by {.fn t_test}.",
      "i" = "For paired (repeated) measurements use {.fn wilcoxon_test} (Wilcoxon signed-rank test).",
      "i" = "Or test the differences against 0: compute {.code diff = after - before}, then {.code t_test(data, diff, mu = 0)}."
    ))
  }
  if (any(c("x", "y") %in% dot_names)) {
    cli_abort(c(
      "{.fn t_test} takes the variables from {.arg data}, not {.arg x}/{.arg y} vectors.",
      "i" = "Use {.code t_test(data, variable, group = grouping_variable)} (two groups) or {.code t_test(data, variable, mu = value)} (one sample)."
    ))
  }

  # Select variables using centralized helper
  vars <- .process_variables(data, ...)
  var_names <- names(vars)

  # Process group variable
  group_quo <- enquo(group)
  if (!quo_is_null(group_quo)) {
    g_name <- .select_group(data, group_quo)
    var_names <- .drop_test_group(var_names, g_name)
    # SPSS order (by code, not by first appearance: the sign of t must not
    # depend on the row order) and value labels instead of codes
    data[[g_name]] <- .group_factor(data[[g_name]])
    g_present <- levels(data[[g_name]])[levels(data[[g_name]]) %in% data[[g_name]]]
    # Grouped data may use different pairs of groups per group_by() group
    # (checked per group, see .t_test_single()); ungrouped data must have 2
    if (length(g_present) < 2 || (!is_grouped && length(g_present) != 2)) {
      cli_abort(c(
        "Grouping variable {.var {g_name}} must have exactly 2 groups.",
        "x" = if (length(g_present) > 0) {
          "Found {length(g_present)}: {.val {g_present}}."
        } else {
          "It has no non-missing values."
        },
        "i" = if (length(g_present) > 2) {
          "For 3 or more groups use {.fn oneway_anova}; to compare two of them, filter the data first."
        }
      ))
    }
  } else {
    g_name <- NULL
  }

  # Validate that selected variables are numeric (after the group variable
  # is left out: a factor group may be part of the selection)
  for (vn in var_names) {
    if (!is.numeric(data[[vn]])) {
      cli_abort("Variable {.var {vn}} is not numeric. {.fn t_test} requires numeric variables.")
    }
  }

  # Process weights using centralized helper
  weights_info <- .process_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name

  # One variable (in one group): a variable/group that cannot be tested
  # (no valid values, no variance, a group without data, ...) keeps an
  # all-NA row with the reason in `note` and a warning naming variable and
  # group, so the other variables/groups still report. Built through
  # .t_test_result_row() so the columns match the successful rows exactly.
  run_one <- function(var_data, var_name, group_info = NULL) {
    not_computed <- function(reason) {
      .warn_not_computed("t_test", var_name, reason, group_info)
      .t_test_result_row(.t_test_na_result(!is.null(w_name), reason),
                         var_name, group_info)
    }
    tryCatch({
      test_result <- .t_test_single(var_data, var_name, g_name, w_name,
                                    var.equal, mu, alternative, conf.level)
      if (isTRUE(test_result$welch_fallback)) {
        where <- .where_group(group_info)
        reason <- test_result$unequal_var_result$note
        cli_warn(c(
          "{.fn t_test}: Welch's t-test not computed for {.var {var_name}}{where}.",
          "i" = "{reason}; Student's t-test (equal variances assumed) is reported instead."
        ), call = NULL)
      }
      .t_test_result_row(test_result, var_name, group_info)
    }, mariposa_not_computed = function(e) {
      not_computed(conditionMessage(e))
    }, error = function(e) {
      if (is.null(group_info)) {
        cli_abort("{.fn t_test} failed for {.var {var_name}}.",
                  parent = e, call = NULL)
      }
      not_computed(conditionMessage(e))
    })
  }

  # Main execution logic
  if (is_grouped) {
    # Split data by groups
    data_list <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)

    # Perform t-tests for each group
    results_list <- lapply(seq_along(data_list), function(i) {
      group_info <- group_keys[i, , drop = FALSE]
      do.call(rbind, lapply(var_names, function(var_name) {
        run_one(data_list[[i]], var_name, group_info)
      }))
    })

    results_df <- do.call(rbind, results_list)

  } else {
    # Perform t-tests for each variable (ungrouped)
    results_list <- lapply(var_names, function(var_name) run_one(data, var_name))
    results_df <- do.call(rbind, results_list)
  }

  # Create S3 object
  structure(
    list(
      results = results_df,
      variables = var_names,
      group = g_name,
      weights = w_name,
      var.equal = var.equal,
      groups = grp_vars,
      is_grouped = is_grouped,
      mu = mu,
      alternative = alternative,
      conf.level = conf.level,
      group_levels = if (!is.null(g_name)) {
        all_levels <- levels(data[[g_name]])
        all_levels[all_levels %in% data[[g_name]]]
      } else NULL,
      data = data[, unique(c(var_names, g_name, w_name, grp_vars)), drop = FALSE]
    ),
    class = "t_test"
  )
}

# ==============================================================================
# INTERNAL HELPERS
# ==============================================================================

#' Calculate Cohen's d, Hedges' g, and Glass' Delta for two groups
#'
#' As SPSS T-TEST /ES DISPLAY(TRUE): Cohen's d uses the pooled SD, Hedges'
#' correction multiplies d by the exact factor
#' J(m) = Gamma(m/2) / (sqrt(m/2) Gamma((m-1)/2)) with m = n1 + n2 - 2, and
#' Glass's delta uses the SD of the second (control) group. Weights are
#' frequency weights (n = sum of weights), as in the t-test itself.
#' @noRd
.t_test_cohens_d <- function(x1, x2, w1 = NULL, w2 = NULL) {
  if (is.null(w1) || is.null(w2)) {
    x1 <- x1[!is.na(x1)]
    x2 <- x2[!is.na(x2)]

    d <- mean(x1) - mean(x2)
    n1 <- length(x1)
    n2 <- length(x2)

    # Pooled standard deviation, (n - 1) * s^2 written as the sum of squares
    # so that a one-case group (sd = NA) still contributes its 0
    s <- sqrt((sum((x1 - mean(x1))^2) + sum((x2 - mean(x2))^2)) / (n1 + n2 - 2))
    cohens_d <- d / s

    # Glass's delta: SD of the second group, SPSS's control group;
    # undefined when that group has no variance (d / 0 = +-Inf)
    s2 <- stats::sd(x2)
    glass_delta <- if (!is.na(s2) && s2 > 0) d / s2 else NA_real_

    hedges_g <- cohens_d * .hedges_j(n1 + n2 - 2)

  } else {
    valid1 <- !is.na(x1) & !is.na(w1)
    valid2 <- !is.na(x2) & !is.na(w2)
    x1 <- x1[valid1]
    x2 <- x2[valid2]
    w1 <- w1[valid1]
    w2 <- w2[valid2]

    # Weighted means
    w_mean1 <- sum(w1 * x1) / sum(w1)
    w_mean2 <- sum(w2 * x2) / sum(w2)
    d <- w_mean1 - w_mean2

    # Weighted sum of squares per group
    ss1 <- sum(w1 * (x1 - w_mean1)^2)
    ss2 <- sum(w2 * (x2 - w_mean2)^2)
    V1_1 <- sum(w1)
    V1_2 <- sum(w2)
    V1_total <- V1_1 + V1_2

    # Weighted pooled SD (SPSS frequency weights formula)
    s_pooled <- sqrt((ss1 + ss2) / (V1_total - 2))
    cohens_d <- d / s_pooled

    # Glass's delta: weighted SD of the second (control) group; undefined
    # when that group has no variance or its weights sum to <= 1
    s2_weighted <- if (V1_2 > 1) sqrt(ss2 / (V1_2 - 1)) else NA_real_
    glass_delta <- if (!is.na(s2_weighted) && s2_weighted > 0) {
      d / s2_weighted
    } else NA_real_

    # Hedges' correction with the frequency-weight df of the t-test
    hedges_g <- cohens_d * .hedges_j(V1_total - 2)
  }

  return(list(cohens_d = cohens_d, hedges_g = hedges_g, glass_delta = glass_delta))
}

#' Exact small-sample correction factor of Hedges' g
#'
#' J(m) = Gamma(m/2) / (sqrt(m/2) * Gamma((m-1)/2)) (Hedges 1981), the
#' factor SPSS applies; 1 - 3/(4m - 1) is its approximation. NA for m <= 1.
#' @noRd
.hedges_j <- function(m) {
  if (is.na(m) || m <= 1) return(NA_real_)
  exp(lgamma(m / 2) - 0.5 * log(m / 2) - lgamma((m - 1) / 2))
}

#' All-NA t-test result for a variable/group that cannot be tested
#' @noRd
.t_test_na_result <- function(is_weighted, note = NA_character_) {
  list(
    t_stat = NA_real_, df = NA_real_, p_value = NA_real_,
    mean_diff = NA_real_, cohens_d = NA_real_,
    conf_int = c(NA_real_, NA_real_), group_stats = NULL,
    equal_var_result = NULL, unequal_var_result = NULL,
    is_weighted = is_weighted, note = note
  )
}

#' Perform a one- or two-sample t-test for a single variable
#'
#' Returns the raw test components (statistics, confidence intervals,
#' effect sizes, group statistics) consumed by .t_test_result_row().
#' @noRd
.t_test_single <- function(data, var_name, group_name, weight_name,
                           var.equal, mu, alternative, conf.level) {
  # Get the variable values
  x <- data[[var_name]]

  # Remove NA values
  valid_indices <- !is.na(x)
  if (!is.null(group_name)) {
    g_temp <- data[[group_name]]
    valid_indices <- valid_indices & !is.na(g_temp)
  }
  if (!is.null(weight_name)) {
    w <- data[[weight_name]]
    valid_indices <- valid_indices & !is.na(w)
    w <- w[valid_indices]
  }
  x <- x[valid_indices]

  if (length(x) == 0) .not_computed("no non-missing values")

  if (is.null(group_name)) {
    # One-sample t-test
    reason <- .dv_degenerate_reason(x)
    if (!is.null(reason)) .not_computed(reason)
    if (length(x) < 2) .not_computed("fewer than 2 valid values")
    if (is.null(weight_name)) {
      test_result <- t.test(x, mu = mu, alternative = alternative, conf.level = conf.level)
      sd_x <- stats::sd(x)
      group_stats <- list(means = mean(x), n = length(x), sd = sd_x,
                          se = sd_x / sqrt(length(x)))
    } else {
      # Weighted one-sample t-test (SPSS frequency-weights convention)
      #
      # SPSS uses the UNROUNDED sum of weights as the sample-size proxy in
      # the variance/SE/df denominators, and rounds only for the displayed
      # N column. Earlier mariposa versions rounded too early (n_eff =
      # round(sum(w))), which produced t-statistics drifting ~0.005 from
      # SPSS even though all other components matched. Validated against
      # SPSS v29 t-test output 2026-05.
      weighted_mean <- sum(x * w) / sum(w)
      sw <- sum(w)                     # unrounded; used in all calculations
      n_display <- round(sw)           # rounded; only for display/N column
      if (sw <= 1) .not_computed("sum of weights <= 1: no variance estimate")

      # Variance using sum(w) - 1 in denominator (SPSS frequency weights)
      numerator <- sum(w * (x - weighted_mean)^2)
      weighted_var <- numerator / (sw - 1)

      weighted_sd <- sqrt(weighted_var)
      se <- weighted_sd / sqrt(sw)

      # t-statistic, df from unrounded sw
      t_stat <- (weighted_mean - mu) / se
      df <- sw - 1

      if (alternative == "two.sided") {
        p_value <- 2 * pt(-abs(t_stat), df)
      } else if (alternative == "less") {
        p_value <- pt(t_stat, df)
      } else {
        p_value <- pt(t_stat, df, lower.tail = FALSE)
      }

      # Confidence interval of the mean, one-sided for one-sided
      # alternatives (as t.test() and the two-sample path do)
      conf_int <- if (alternative == "two.sided") {
        weighted_mean + c(-1, 1) * qt((1 + conf.level)/2, df) * se
      } else if (alternative == "less") {
        c(-Inf, weighted_mean + qt(conf.level, df) * se)
      } else {
        c(weighted_mean - qt(conf.level, df) * se, Inf)
      }

      test_result <- list(
        statistic = t_stat,
        parameter = df,
        p.value = p_value,
        conf.int = conf_int,
        estimate = weighted_mean
      )
      # group_stats reports the SPSS-displayed (rounded) N
      group_stats <- list(means = weighted_mean, n = n_display,
                          sd = weighted_sd, se = se)
    }

    # SPSS One-Sample Test: "Mean Difference" = mean - test value, and the
    # confidence interval of that difference (not of the mean)
    return(list(
      t_stat = as.numeric(test_result$statistic),
      df = as.numeric(test_result$parameter),
      p_value = as.numeric(test_result$p.value),
      mean_diff = as.numeric(test_result$estimate) - mu,
      conf_int = as.numeric(test_result$conf.int) - mu,
      cohens_d = list(cohens_d = NA, hedges_g = NA, glass_delta = NA),
      group_levels = NULL,
      group_stats = group_stats,
      equal_var_result = NULL,  # Not applicable for one-sample
      unequal_var_result = NULL,  # Not applicable for one-sample
      is_weighted = !is.null(weight_name)
    ))

  } else {
    # Two-sample t-test
    g <- data[[group_name]][valid_indices]

    # Levels in factor order (t_test() converted `group` with
    # .group_factor(): SPSS code order, value labels)
    g <- .group_factor(g)
    g_levels <- levels(g)[levels(g) %in% g]

    if (length(g_levels) != 2) {
      .not_computed(sprintf(
        "grouping variable `%s` needs exactly 2 levels with valid data; found %d%s",
        group_name, length(g_levels),
        if (length(g_levels) > 0) paste0(" (", paste(g_levels, collapse = ", "), ")") else ""
      ))
    }

    # Both groups constant: t = 0/0 (base R: "data are essentially constant")
    reason <- .dv_degenerate_reason(x, g)
    if (!is.null(reason)) .not_computed(sub("any group", "either group", reason))

    # Split data by groups
    x1 <- x[g == g_levels[1]]
    x2 <- x[g == g_levels[2]]
    w1 <- if (!is.null(weight_name)) w[g == g_levels[1]] else NULL
    w2 <- if (!is.null(weight_name)) w[g == g_levels[2]] else NULL

    # Welch's test needs a variance estimate in both groups (n >= 2;
    # weighted: sum of weights > 1). Like SPSS, the classical (pooled) test
    # is still computed when one group has a single case.
    var_problems <- .group_variance_problems(x, g, w = if (!is.null(weight_name)) w)
    welch_reason <- .group_variance_reason(
      list(small = var_problems$small, zero = character(0)),
      weighted = !is.null(weight_name)
    )
    welch_fallback <- !var.equal && !is.null(welch_reason)

    if (is.null(weight_name)) {
      # Unweighted two-sample t-test - SPSS style (both equal and unequal variance)
      # Calculate both variants like SPSS does
      test_equal <- t.test(x1, x2, var.equal = TRUE, alternative = alternative,
                          conf.level = conf.level, mu = mu)
      test_unequal <- if (is.null(welch_reason)) {
        t.test(x1, x2, var.equal = FALSE, alternative = alternative,
               conf.level = conf.level, mu = mu)
      } else {
        .t_test_na_htest(c(mean(x1), mean(x2)), welch_reason)
      }

      # Use the variant specified by var.equal parameter as primary result
      # (Student's t when Welch's test cannot be computed)
      test_result <- if (var.equal || welch_fallback) test_equal else test_unequal

      # Store both results for SPSS-style display
      test_result$equal_var_result <- test_equal
      test_result$unequal_var_result <- test_unequal

      cohens_d <- .t_test_cohens_d(x1, x2)

      # SPSS Group Statistics: N, Mean, Std. Deviation, Std. Error Mean
      sd1 <- if (length(x1) > 1) stats::sd(x1) else NA_real_
      sd2 <- if (length(x2) > 1) stats::sd(x2) else NA_real_
      group_stats <- list(
        group1 = list(name = as.character(g_levels[1]), mean = mean(x1), n = length(x1),
                      sd = sd1, se = sd1 / sqrt(length(x1))),
        group2 = list(name = as.character(g_levels[2]), mean = mean(x2), n = length(x2),
                      sd = sd2, se = sd2 / sqrt(length(x2)))
      )

    } else {
      # Weighted two-sample t-test (SPSS frequency-weights convention)
      #
      # SPSS uses UNROUNDED sums of weights in all variance/SE/df
      # calculations and rounds only for the displayed N. Earlier mariposa
      # versions rounded too early (n1_eff = round(sum(w1))), which produced
      # systematic drift from SPSS in weighted scenarios — t-stat off by
      # ~0.002, df off by ~0.5, CI bounds off by ~0.004. Validated against
      # SPSS v29 t-test output 2026-05.
      mu_x <- sum(x1 * w1) / sum(w1)  # weighted mean group 1
      mu_y <- sum(x2 * w2) / sum(w2)  # weighted mean group 2

      sw1 <- sum(w1)                  # unrounded; for calculation
      sw2 <- sum(w2)
      n1_display <- round(sw1)        # rounded; for display N column
      n2_display <- round(sw2)

      # Variances with unrounded sw in denominator (undefined for a group
      # whose weights sum to <= 1)
      ss_x <- sum(w1 * (x1 - mu_x)^2)
      ss_y <- sum(w2 * (x2 - mu_y)^2)
      var_x <- if (sw1 > 1) ss_x / (sw1 - 1) else NA_real_
      var_y <- if (sw2 > 1) ss_y / (sw2 - 1) else NA_real_

      sd_x <- sqrt(var_x)
      sd_y <- sqrt(var_y)

      mean_diff <- mu_x - mu_y

      # === EQUAL VARIANCE (Student's t-test) ===
      # (sw1 - 1) * var_x + (sw2 - 1) * var_y, written with the sums of
      # squares so that a group with sum(w) <= 1 still contributes
      pooled_var <- (ss_x + ss_y) / (sw1 + sw2 - 2)
      pooled_sd <- sqrt(pooled_var)
      se_equal <- pooled_sd * sqrt(1/sw1 + 1/sw2)
      t_stat_equal <- (mean_diff - mu) / se_equal
      df_equal <- sw1 + sw2 - 2

      # === UNEQUAL VARIANCE (Welch's t-test) ===
      se_x <- sd_x / sqrt(sw1)
      se_y <- sd_y / sqrt(sw2)
      se_unequal <- sqrt(se_x^2 + se_y^2)
      t_stat_unequal <- (mean_diff - mu) / se_unequal

      # Welch-Satterthwaite degrees of freedom (uses unrounded sw1/sw2)
      df_unequal <- (se_x^2 + se_y^2)^2 / (se_x^4 / (sw1 - 1) + se_y^4 / (sw2 - 1))

      # Calculate p-values for both methods
      if (alternative == "two.sided") {
        p_value_equal <- 2 * pt(-abs(t_stat_equal), df_equal)
        p_value_unequal <- 2 * pt(-abs(t_stat_unequal), df_unequal)
      } else if (alternative == "less") {
        p_value_equal <- pt(t_stat_equal, df_equal)
        p_value_unequal <- pt(t_stat_unequal, df_unequal)
      } else {
        p_value_equal <- pt(t_stat_equal, df_equal, lower.tail = FALSE)
        p_value_unequal <- pt(t_stat_unequal, df_unequal, lower.tail = FALSE)
      }

      # Calculate confidence intervals for both methods
      if (alternative == "two.sided") {
        conf_int_equal <- mean_diff + c(-1, 1) * qt((1 + conf.level)/2, df_equal) * se_equal
        conf_int_unequal <- mean_diff + c(-1, 1) * qt((1 + conf.level)/2, df_unequal) * se_unequal
      } else if (alternative == "less") {
        conf_int_equal <- c(-Inf, mean_diff + qt(conf.level, df_equal) * se_equal)
        conf_int_unequal <- c(-Inf, mean_diff + qt(conf.level, df_unequal) * se_unequal)
      } else {
        conf_int_equal <- c(mean_diff - qt(conf.level, df_equal) * se_equal, Inf)
        conf_int_unequal <- c(mean_diff - qt(conf.level, df_unequal) * se_unequal, Inf)
      }

      # Calculate Cohen's d using weighted data
      cohens_d <- .t_test_cohens_d(x1, x2, w1, w2)

      test_equal_weighted <- list(
        statistic = t_stat_equal,
        parameter = df_equal,
        p.value = p_value_equal,
        conf.int = conf_int_equal,
        estimate = c(mu_x, mu_y),
        stderr = se_equal
      )

      test_unequal_weighted <- if (is.null(welch_reason)) {
        list(
          statistic = t_stat_unequal,
          parameter = df_unequal,
          p.value = p_value_unequal,
          conf.int = conf_int_unequal,
          estimate = c(mu_x, mu_y),
          stderr = se_unequal
        )
      } else {
        .t_test_na_htest(c(mu_x, mu_y), welch_reason)
      }

      # Honor var.equal for the primary result (both variants stay
      # available for the SPSS-style two-row output), matching the
      # unweighted path.
      test_result <- if (var.equal || welch_fallback) {
        test_equal_weighted
      } else {
        test_unequal_weighted
      }
      test_result$equal_var_result <- test_equal_weighted
      test_result$unequal_var_result <- test_unequal_weighted

      # Group statistics carry the SPSS-displayed (rounded) N
      group_stats <- list(
        group1 = list(name = as.character(g_levels[1]), mean = mu_x, n = n1_display,
                      sd = sd_x, se = sd_x / sqrt(sw1)),
        group2 = list(name = as.character(g_levels[2]), mean = mu_y, n = n2_display,
                      sd = sd_y, se = sd_y / sqrt(sw2))
      )
    }

    return(list(
      t_stat = test_result$statistic,
      df = test_result$parameter,
      p_value = test_result$p.value,
      mean_diff = if (length(test_result$estimate) > 1) {
        test_result$estimate[1] - test_result$estimate[2]
      } else {
        test_result$estimate
      },
      conf_int = test_result$conf.int,
      cohens_d = cohens_d,
      group_levels = g_levels,
      group_stats = group_stats,
      # Store both variance assumptions for SPSS-style display (now for all tests)
      equal_var_result = test_result$equal_var_result,
      unequal_var_result = test_result$unequal_var_result,
      is_weighted = !is.null(weight_name),
      welch_fallback = welch_fallback,
      note = if (welch_fallback) {
        sprintf("Welch's t-test not computed (%s); Student's t-test reported",
                welch_reason)
      } else NA_character_
    ))
  }
}

#' Placeholder htest-like result for a test variant that cannot be computed
#' @noRd
.t_test_na_htest <- function(estimate, note) {
  list(statistic = NA_real_, parameter = NA_real_, p.value = NA_real_,
       conf.int = c(NA_real_, NA_real_), estimate = estimate, note = note)
}

#' Build one row of the t_test results data frame
#'
#' Shared by the grouped and ungrouped assembly paths; group_info (a
#' one-row data frame of group keys) is prepended for grouped results.
#' @noRd
.t_test_result_row <- function(test_result, var_name, group_info = NULL) {
  cols <- list(
    Variable = var_name,
    t_stat = test_result$t_stat,
    df = test_result$df,
    p_value = test_result$p_value,
    mean_diff = test_result$mean_diff,
    cohens_d = if (is.list(test_result$cohens_d)) test_result$cohens_d$cohens_d else test_result$cohens_d,
    hedges_g = if (is.list(test_result$cohens_d)) test_result$cohens_d$hedges_g else test_result$cohens_d,
    glass_delta = if (is.list(test_result$cohens_d)) test_result$cohens_d$glass_delta else test_result$cohens_d,
    conf_int_lower = test_result$conf_int[1],
    conf_int_upper = test_result$conf_int[2],
    # Sample size columns for test compatibility
    n1 = if (!is.null(test_result$group_stats)) {
      if (!is.null(test_result$group_stats$group1)) test_result$group_stats$group1$n else test_result$group_stats$n
    } else NA,
    n2 = if (!is.null(test_result$group_stats)) {
      if (!is.null(test_result$group_stats$group2)) test_result$group_stats$group2$n else NA
    } else NA
  )
  if (!is.null(group_info)) {
    cols <- c(list(group_info), cols)
  }
  result_df <- do.call(data.frame, cols)
  result_df$group_stats <- list(test_result$group_stats)
  result_df$equal_var_result <- list(test_result$equal_var_result)
  result_df$unequal_var_result <- list(test_result$unequal_var_result)
  result_df$is_weighted <- test_result$is_weighted
  result_df$note <- test_result$note %||% NA_character_
  result_df
}

# Internal implementation shared by both print methods
.print_t_test_impl <- function(x, digits = 3) {
  weights_name <- x$weights
  is_weighted <- !is.null(weights_name)
  is_grouped_data <- isTRUE(x$is_grouped)
  weighted_prefix <- if (is_weighted) "Weighted " else ""

  # Print test info
  if (!is.null(x$group)) {
    group_levels <- x$group_levels
    if (length(group_levels) >= 2) {
      cat("\n")
      test_info <- list(
        "Grouping variable" = x$group,
        "Groups compared" = sprintf("%s vs. %s",
                                   as.character(group_levels[1]),
                                   as.character(group_levels[2])),
        "Weights variable" = weights_name
      )
      print_info_section(test_info)
      test_params <- list(
        mu = x$mu,
        alternative = x$alternative,
        conf.level = x$conf.level
      )
      print_test_parameters(test_params)
    }
  } else {
    # One-sample test: the SPSS "Test Value" and the test settings
    cat("\n")
    print_info_section(list(
      "Test value (mu)" = format(x$mu),
      "Weights variable" = weights_name
    ))
    print_test_parameters(list(alternative = x$alternative,
                               conf.level = x$conf.level))
  }

  # Resolve show toggles (default TRUE when called without summary object)
  show_descriptives <- if (!is.null(x$show)) isTRUE(x$show$descriptives) else TRUE
  show_results      <- if (!is.null(x$show)) isTRUE(x$show$results) else TRUE
  show_effect_sizes <- if (!is.null(x$show)) isTRUE(x$show$effect_sizes) else TRUE
  # Effect sizes exist only for two-sample tests: no legend for tables
  # that are never printed (one-sample)
  any_effects <- show_effect_sizes && any(!is.na(x$results$cohens_d))
  ci_label <- paste0(format(100 * x$conf.level), "% CI")

  # Internal helper: print a single variable row from a results data frame
  .print_var_row <- function(row_results, idx, show_group_means) {
    var_name <- row_results$Variable[idx]
    stats <- row_results$group_stats[[idx]]

    print_line(sprintf("\n--- %s ---\n", var_name))

    # Variable/group skipped at computation time (warned there): no NA tables
    if (is.na(row_results$t_stat[idx]) && is.null(stats)) {
      note <- if ("note" %in% names(row_results)) row_results$note[idx] else NA_character_
      print_line(sprintf("\n  Not computed%s: %s.\n",
                  if (is_grouped_data) " for this group" else "",
                  if (!is.na(note)) note else "see warning"))
      return(invisible(NULL))
    }

    # Group Statistics (SPSS T-TEST): N, Mean, Std. Deviation, Std. Error
    # Mean per group (gated by descriptives toggle). Weighted N is the
    # rounded sum of weights, as SPSS displays it.
    if (show_descriptives && show_group_means && !is.null(stats) && !is.null(stats$group1)) {
      gs <- list(stats$group1, stats$group2)
      gs_num <- function(field) vapply(gs, function(s) as.numeric(s[[field]] %||% NA_real_), numeric(1))
      print_line(sprintf("\n%sGroup Statistics:\n", weighted_prefix))
      .print_table_utf8(data.frame(
        Group = vapply(gs, function(s) as.character(s$name), character(1)),
        N = fmt_int(gs_num("n")),
        Mean = fmt_num(gs_num("mean"), digits),
        `Std. Deviation` = fmt_num(gs_num("sd"), digits),
        `Std. Error Mean` = fmt_num(gs_num("se"), digits),
        check.names = FALSE, stringsAsFactors = FALSE
      ), col_labels = c(Group = x$group))
    }

    # Results table (gated by results toggle)
    if (show_results) {
      has_both <- !is.null(row_results$equal_var_result[[idx]])

      if (has_both) {
        # SPSS Independent Samples Test: both variance assumptions, stars
        # from the exact p (rounding first turned p = 0.0008 into "**")
        tests <- list(row_results$equal_var_result[[idx]],
                      row_results$unequal_var_result[[idx]])
        test_num <- function(f) vapply(tests, function(t) {
          v <- t[[f]]
          if (is.null(v) || length(v) == 0) NA_real_ else as.numeric(v[1])
        }, numeric(1))
        p_vals <- test_num("p.value")
        mean_diff <- vapply(tests, function(t) {
          as.numeric(t$estimate[1] - t$estimate[2])
        }, numeric(1))
        ci_lo <- vapply(tests, function(t) as.numeric(t$conf.int[1]), numeric(1))
        ci_hi <- vapply(tests, function(t) as.numeric(t$conf.int[2]), numeric(1))
        tbl <- data.frame(
          Assumption = c("Equal variances assumed", "Equal variances not assumed"),
          t = fmt_num(test_num("statistic"), digits),
          # SPSS prints the Student df as a whole number (weighted:
          # sum(w) - 2 rounded), the Welch df with decimals
          df = .fmt_df(c(round(test_num("parameter")[1]), test_num("parameter")[2]), digits),
          p = fmt_p(p_vals, digits),
          `Mean Diff.` = fmt_num(ifelse(is.na(test_num("statistic")), NA_real_, mean_diff), digits),
          `SE Diff.` = fmt_num(test_num("stderr"), digits),
          Lower = fmt_num(ci_lo, digits),
          Upper = fmt_num(ci_hi, digits),
          sig = add_significance_stars(p_vals),
          check.names = FALSE, stringsAsFactors = FALSE
        )
        print_line(sprintf("\n%sIndependent Samples Test:\n", weighted_prefix))
        .print_table_utf8(tbl, col_labels = c(Assumption = "",
                                              Lower = paste(ci_label, "Lower"),
                                              Upper = paste(ci_label, "Upper"),
                                              sig = ""))
        for (t in tests) {
          if (!is.null(t$note)) print_line(sprintf("  Not computed: %s.\n", t$note))
        }
      } else {
        .print_t_test_one_sample(row_results, idx, x, digits,
                                 show_descriptives)
      }
    }

    # Effect sizes (gated by effect_sizes toggle)
    if (show_effect_sizes) {
      cohens_d_val <- row_results$cohens_d[idx]
      hedges_g_val <- if ("hedges_g" %in% names(row_results)) row_results$hedges_g[idx] else cohens_d_val
      glass_delta_val <- if ("glass_delta" %in% names(row_results)) row_results$glass_delta[idx] else cohens_d_val

      if (!is.na(cohens_d_val)) {
        magnitude <- if (is.na(hedges_g_val)) "" else
          if (abs(hedges_g_val) < 0.2) "negligible" else
          if (abs(hedges_g_val) < 0.5) "small" else
          if (abs(hedges_g_val) < 0.8) "medium" else "large"
        cat("\nEffect Sizes:\n")
        .print_table_utf8(data.frame(
          Variable = var_name,
          `Cohen's d` = fmt_num(cohens_d_val, digits),
          `Hedges' g` = fmt_num(hedges_g_val, digits),
          `Glass' Delta` = fmt_num(glass_delta_val, digits),
          Magnitude = magnitude,
          check.names = FALSE, stringsAsFactors = FALSE
        ))
      }
    }
  }

  if (is_grouped_data) {
    groups <- unique(x$results[x$groups])
    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      print_group_header(group_values)

      group_results <- x$results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      if (nrow(group_results) == 0) next
      group_results <- group_results[!is.na(group_results$Variable), ]
      if (nrow(group_results) == 0) next

      for (j in seq_len(nrow(group_results))) {
        .print_var_row(group_results, j, show_group_means = TRUE)
      }
    }
  } else {
    valid_results <- x$results[!is.na(x$results$Variable), ]
    for (i in seq_len(nrow(valid_results))) {
      .print_var_row(valid_results, i, show_group_means = !is.null(x$group))
    }
  }

  # Footer
  if (show_results) {
    print_significance_legend()
  }
  if (any_effects) {
    cat("\nEffect Size Interpretation:\n")
    cat("- Cohen's d: pooled standard deviation (classic)\n")
    cat("- Hedges' g: bias-corrected Cohen's d (preferred)\n")
    print_line("- Glass' Delta: standard deviation of the second (control) group only\n")
    cat("- Small effect: |effect| ~ 0.2\n")
    cat("- Medium effect: |effect| ~ 0.5\n")
    cat("- Large effect: |effect| ~ 0.8\n")
  }
}

#' One-sample blocks of the verbose t-test output (SPSS layout)
#'
#' "One-Sample Statistics" (N, Mean, Std. Deviation, Std. Error Mean) and
#' "One-Sample Test" (t, df, p, Mean Difference = mean - test value, CI of
#' the difference).
#' @noRd
.print_t_test_one_sample <- function(row_results, idx, x, digits,
                                     show_descriptives = TRUE) {
  stats <- row_results$group_stats[[idx]]
  weighted <- !is.null(x$weights)
  if (show_descriptives && !is.null(stats)) {
    print_line(sprintf("\n%sOne-Sample Statistics:\n", if (weighted) "Weighted " else ""))
    .print_table_utf8(data.frame(
      N = fmt_int(stats$n),
      Mean = fmt_num(stats$means, digits),
      `Std. Deviation` = fmt_num(stats$sd %||% NA_real_, digits),
      `Std. Error Mean` = fmt_num(stats$se %||% NA_real_, digits),
      check.names = FALSE, stringsAsFactors = FALSE
    ), left = 0L)
  }
  p_val <- as.numeric(row_results$p_value[idx])
  ci_label <- paste0(format(100 * x$conf.level), "% CI")
  tbl <- data.frame(
    t = fmt_num(row_results$t_stat[idx], digits),
    # SPSS prints the one-sample df as a whole number (weighted: sum(w) - 1)
    df = .fmt_df(round(row_results$df[idx]), digits),
    p = fmt_p(p_val, digits),
    `Mean Difference` = fmt_num(row_results$mean_diff[idx], digits),
    Lower = fmt_num(row_results$conf_int_lower[idx], digits),
    Upper = fmt_num(row_results$conf_int_upper[idx], digits),
    sig = add_significance_stars(p_val),
    check.names = FALSE, stringsAsFactors = FALSE
  )
  print_line(sprintf("\n%sOne-Sample Test (test value = %s):\n",
              if (weighted) "Weighted " else "", format(x$mu)))
  .print_table_utf8(tbl, col_labels = c(Lower = paste(ci_label, "Lower"),
                                        Upper = paste(ci_label, "Upper"),
                                        sig = ""), left = 0L)
  invisible(NULL)
}

#' Print t-test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"t_test"}.
#' Shows a one-line summary per variable with test statistic, p-value,
#' effect size, and sample size.
#'
#' For the full detailed output, use \code{summary()}.
#'
#' @param x An object of class \code{"t_test"} returned by \code{\link{t_test}}.
#' @param digits Number of decimal places to display. Default is \code{3}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- t_test(survey_data, life_satisfaction, group = gender)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print t_test
print.t_test <- function(x, digits = 3, ...) {
  weighted_tag <- if (!is.null(x$weights)) " [Weighted]" else ""
  group_tag <- if (!is.null(x$group)) paste0(" by ", x$group) else ""
  results <- x$results
  results$p_value <- as.numeric(results$p_value)

  if (isTRUE(x$is_grouped)) {
    groups <- unique(results[x$groups])
    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      group_label <- .format_group_label(group_values)
      print_line(sprintf("[%s]\n", group_label))

      group_results <- results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      group_results <- group_results[!is.na(group_results$Variable), ]
      for (j in seq_len(nrow(group_results))) {
        .print_t_test_compact(group_results, j, group_tag, weighted_tag, digits)
      }
    }
  } else {
    for (i in seq_len(nrow(results))) {
      if (is.na(results$Variable[i])) next
      .print_t_test_compact(results, i, group_tag, weighted_tag, digits)
    }
  }

  print_summary_hint()
  invisible(x)
}

#' Print a compact one-line summary for a single t-test variable
#' @noRd
.print_t_test_compact <- function(results, i, group_tag, weighted_tag, digits) {
  var_name <- results$Variable[i]
  t_val    <- results$t_stat[i]
  df_val   <- results$df[i]
  p_val    <- as.numeric(results$p_value[i])
  g_val    <- if ("hedges_g" %in% names(results)) results$hedges_g[i] else results$cohens_d[i]

  print_line(sprintf("t-Test: %s%s%s\n", var_name, group_tag, weighted_tag))

  if (is.na(t_val)) {
    note <- if ("note" %in% names(results)) results$note[i] else NA_character_
    print_line(sprintf("  not computed (%s)\n",
                if (!is.na(note)) note else "see warning"))
  } else if (!is.na(g_val)) {
    g_interp <- if (abs(g_val) < 0.2) "negligible"
                else if (abs(g_val) < 0.5) "small"
                else if (abs(g_val) < 0.8) "medium"
                else "large"

    stats <- results$group_stats[[i]]
    n_total <- if (!is.null(stats) && !is.null(stats$group1)) {
      round(stats$group1$n + stats$group2$n)
    } else NA_real_

    print_line(sprintf("  t(%s) = %.*f, %s, g = %.*f (%s), N = %s\n",
                .fmt_df(df_val, 1), digits, t_val,
                format_p_stars(p_val, digits),
                digits, g_val, g_interp,
                formatC(n_total, format = "f", digits = 0)))
  } else {
    stats <- results$group_stats[[i]]
    n_str <- if (!is.null(stats$n)) {
      paste0(", N = ", formatC(round(stats$n), format = "f", digits = 0))
    } else ""
    print_line(sprintf("  t(%s) = %.*f, %s%s\n",
                .fmt_df(df_val, 1), digits, t_val,
                format_p_stars(p_val, digits), n_str))
  }
}

#' Summary method for t-test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including group descriptives, test results with both variance assumptions,
#' effect sizes, and confidence intervals.
#'
#' @param object A \code{t_test} result object.
#' @param descriptives Logical. Show group descriptive statistics? (Default: TRUE)
#' @param results Logical. Show test results table? (Default: TRUE)
#' @param effect_sizes Logical. Show effect size measures? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.t_test} object.
#'
#' @examples
#' result <- t_test(survey_data, life_satisfaction, group = gender)
#' summary(result)
#' summary(result, effect_sizes = FALSE)
#'
#' @seealso \code{\link{t_test}} for the main analysis function.
#' @export
#' @method summary t_test
summary.t_test <- function(object, descriptives = TRUE, results = TRUE,
                           effect_sizes = TRUE, digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(descriptives = descriptives, results = results,
                      effect_sizes = effect_sizes),
    digits     = digits,
    class_name = "summary.t_test"
  )
}

#' Print summary of t-test results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a t-test, with sections
#' controlled by the boolean parameters passed to
#' \code{\link{summary.t_test}}.  Sections include group descriptives,
#' test results (equal and unequal variances), and effect sizes.
#'
#' @param x A \code{summary.t_test} object created by
#'   \code{\link{summary.t_test}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- t_test(survey_data, life_satisfaction, group = gender)
#' summary(result)                        # all sections
#' summary(result, effect_sizes = FALSE)  # hide effect sizes
#'
#' @seealso \code{\link{t_test}} for the main analysis,
#'   \code{\link{summary.t_test}} for summary options.
#' @export
#' @method print summary.t_test
print.summary.t_test <- function(x, ...) {
  digits <- x$digits
  weights_name <- x$weights
  title <- get_standard_title("t-Test", weights_name, "Results")
  print_header(title, newline_before = FALSE)
  x$results$p_value <- as.numeric(x$results$p_value)
  x$results$sig <- sapply(x$results$p_value, add_significance_stars)
  .print_t_test_impl(x, digits)
  invisible(x)
}

