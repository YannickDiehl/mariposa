
#' Compare Multiple Groups: Are Their Averages Different?
#'
#' @description
#' \code{oneway_anova()} helps you determine if average values differ across
#' three or more groups. For example, does average income vary by education level?
#' Or is customer satisfaction different across regions?
#'
#' Think of it as:
#' - An extension of t-test for more than two groups
#' - A way to test if group membership affects outcomes
#' - A tool to identify meaningful group differences
#'
#' The test tells you:
#' - Whether at least one group is different from the others
#' - How much variation is explained by group membership
#' - Which variance assumption fits your data best
#'
#' @param data Your survey data (a data frame or tibble)
#' @param ... The numeric variables you want to analyze. You can list multiple
#'   variables or use helpers like \code{starts_with("income")}
#' @param group The categorical variable that defines your groups (e.g., education,
#'   region, age_group). Must have at least 3 groups for ANOVA.
#' @param weights Optional survey weights for population-representative
#'   results. Give a column name (unquoted or as a string), an expression such
#'   as \code{sampling_weight * 2}, or a numeric vector with one weight per row.
#' @param var.equal Deprecated and ignored (a warning is issued when set to
#'   FALSE). Like SPSS ONEWAY, the classical ANOVA table and Welch's robust
#'   test are always both computed and displayed.
#' @param conf.level Confidence level for intervals (Default: 0.95 = 95%)
#'
#' @return ANOVA results showing whether groups differ, including:
#' - F-statistic (\code{F_statistic}) and p-value (are groups different?)
#' - Effect sizes (how much do groups matter?)
#' - Group statistics (means and standard deviations)
#' - Both standard and Welch ANOVA results
#'   Use \code{summary()} for the full SPSS-style output with toggleable sections.
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: If p < 0.05, at least one group average is different
#' - p < 0.001: Very strong evidence of group differences
#' - p < 0.01: Strong evidence of group differences
#' - p < 0.05: Moderate evidence of group differences
#' - p >= 0.05: No significant group differences found
#'
#' **Effect Sizes** (How much do groups matter?):
#' - **Eta-squared**: Proportion of variance explained by groups
#'   - < 0.01: Negligible effect
#'   - 0.01-0.06: Small effect
#'   - 0.06-0.14: Medium effect
#'   - 0.14 or higher: Large effect
#' - **Omega-squared**: More conservative estimate (usually preferred)
#' - Omega-squared and epsilon-squared are truncated at 0; a negative raw
#'   estimate (which occurs when F < 1) is reported as 0.
#'
#' ## When to Use This
#'
#' Use ANOVA when:
#' - You have one numeric outcome (income, satisfaction score, etc.)
#' - You have one categorical grouping variable with 3+ groups
#' - You want to know if group averages differ
#' - Your data is roughly normally distributed within groups
#'
#' ## Variance Assumptions
#'
#' Like SPSS ONEWAY, both results are always shown for comparison:
#' - **Standard ANOVA**: valid when group variances are similar
#' - **Welch's ANOVA**: robust when group variances differ
#' - Use \code{\link{levene_test}} to check which situation applies
#'
#' ## What Comes Next?
#'
#' If ANOVA is significant:
#' 1. Look at group means to see the pattern
#' 2. Use \code{tukey_test()} to find which specific groups differ
#' 3. Consider effect sizes to judge practical importance
#'
#' ## Tips for Success
#'
#' - Check that each group has sufficient observations (ideally 20+)
#' - Look at both p-values and effect sizes
#' - Use Welch's ANOVA if group sizes are very unequal
#' - Follow up with post-hoc tests to identify specific differences
#' - Welch's robust test for equality of means
#' 
#' @seealso
#' \code{\link[stats]{aov}} for the base R ANOVA function.
#' 
#' \code{\link[stats]{oneway.test}} for Welch's ANOVA.
#' 
#' \code{\link{tukey_test}} for post-hoc pairwise comparisons.
#' 
#' \code{\link{levene_test}} for testing homogeneity of variances.
#'
#' \code{\link{summary.oneway_anova}} for detailed output with toggleable sections.
#'
#' @references
#' Cohen, J. (1988). Statistical Power Analysis for the Behavioral Sciences (2nd ed.). 
#' Lawrence Erlbaum Associates.
#' 
#' Welch, B. L. (1951). On the comparison of several mean values: an alternative approach. 
#' Biometrika, 38(3/4), 330-336.
#' 
#' Olejnik, S., & Algina, J. (2003). Generalized eta and omega squared statistics: 
#' measures of effect size for some common research designs. Psychological Methods, 8(4), 434-447.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#' 
#' # Basic one-way ANOVA (comparing across education levels)
#' survey_data %>%
#'   oneway_anova(life_satisfaction, group = education)
#' 
#' # Multiple dependent variables
#' survey_data %>%
#'   oneway_anova(life_satisfaction, trust_government, group = education)
#' 
#' # Using tidyselect helpers
#' survey_data %>%
#'   oneway_anova(starts_with("trust_"), group = education)
#' 
#' # Weighted analysis
#' survey_data %>%
#'   oneway_anova(income, group = education, weights = sampling_weight)
#' 
#' # Grouped analysis (separate ANOVA for each region)
#' survey_data %>%
#'   group_by(region) %>%
#'   oneway_anova(life_satisfaction, group = education)
#' 
#' # Store results for post-hoc analysis
#' result <- survey_data %>%
#'   oneway_anova(life_satisfaction, group = education)
#' 
#' # Follow up with post-hoc tests
#' result %>% tukey_test()
#' result %>% levene_test()  # Check homogeneity of variances
#'
#' # --- Three-layer output ---
#' result              # compact one-line overview
#' summary(result)     # full detailed output with all sections
#' summary(result, descriptives = FALSE)  # hide group statistics
#'
#' @family hypothesis_tests
#' @export
oneway_anova <- function(data, ..., group, weights = NULL, var.equal = TRUE, 
                      conf.level = 0.95) {
  .check_required(c("data", "group"))
  
  # Input validation
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }
  
  if (conf.level <= 0 || conf.level >= 1) {
    cli_abort("{.arg conf.level} must be between 0 and 1.")
  }

  if (!isTRUE(var.equal)) {
    cli_warn(c(
      "!" = "{.arg var.equal} has no effect: like SPSS ONEWAY, the classical ANOVA table and Welch's robust test are always both computed and displayed.",
      "i" = "The argument is deprecated and will be removed in a future release."
    ))
  }

  # Check if data is grouped
  is_grouped <- inherits(data, "grouped_df")
  grp_vars <- if (is_grouped) dplyr::group_vars(data) else NULL
  
  # Select variables using centralized helper
  vars <- .process_variables(data, ...)
  var_names <- names(vars)

  # Process group variable (required for ANOVA)
  group_quo <- enquo(group)
  if (quo_is_null(group_quo)) {
    cli_abort("{.arg group} is required for ANOVA.")
  }

  g_name <- .select_group(data, group_quo)
  var_names <- .drop_test_group(var_names, g_name)

  # Validate that selected variables are numeric
  for (vn in var_names) {
    if (!is.numeric(data[[vn]])) {
      cli_abort("Variable {.var {vn}} is not numeric. {.fn oneway_anova} requires numeric dependent variables.")
    }
  }

  # Process weights using centralized helper
  weights_info <- .process_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name
  
  # Validate and prepare grouping variable
  g_values <- data[[g_name]]
  
  # Handle different variable types for grouping
  if (!(is.factor(g_values) || is.character(g_values) || is.numeric(g_values))) {
    cli_abort("Grouping variable {.var {g_name}} must be numeric, character, or factor.")
  }
  # SPSS order (by code) and value labels instead of codes; the factor is
  # stored in $data, so tukey_test()/scheffe_test()/levene_test() on the
  # result see the same labels
  data[[g_name]] <- .group_factor(g_values)
  g_values <- data[[g_name]]
  g_levels <- levels(g_values)[levels(g_values) %in% g_values]
  
  if (length(g_levels) < 2) {
    cli_abort(c(
      "Grouping variable {.var {g_name}} must have at least 2 unique values for ANOVA.",
      "x" = "Found {length(g_levels)} level{?s}."
    ))
  }
  
  # Perform standard between-subjects ANOVA
  if (is_grouped) {
    # Split data by groups
    data_list <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)

    # Perform ANOVA for each group
    results_list <- lapply(seq_along(data_list), function(i) {
      group_data <- data_list[[i]]
      group_info <- group_keys[i, , drop = FALSE]

      # Perform ANOVA for each variable in this group
      group_results <- lapply(var_names, function(var_name) {
        tryCatch({
          anova_result <- .anova_single(group_data, var_name, g_name, w_name,
                                        conf.level)
          if (!is.na(anova_result$note)) {
            .warn_not_computed("oneway_anova", var_name, anova_result$note,
                               group_info)
          }
          .anova_result_row(anova_result, var_name, group_info)
        }, error = function(e) {
          # Unexpected failure in this group: say which group and why, and
          # keep an NA row so the other groups still report
          .warn_not_computed("oneway_anova", var_name, conditionMessage(e),
                             group_info)
          # Ensure var_name is scalar
          var_name_safe <- if(length(var_name) == 0) "unknown" else as.character(var_name[1])
          
          # Create error data frame with explicit dimensions
          error_df <- data.frame(
            Variable = var_name_safe,
            F_statistic = NA,
            df1 = NA,
            df2 = NA,
            p_value = NA,
            eta_squared = NA,
            epsilon_squared = NA,
            omega_squared = NA,
            group_stats = I(list(NULL)),
            anova_table = I(list(NULL)),
            welch_result = I(list(NULL)),
            is_weighted = NA,
            note = conditionMessage(e),
            stringsAsFactors = FALSE
          )
          
          # Combine with group_info
          cbind(group_info, error_df)
        })
      })

      do.call(rbind, group_results)
    })

    results_df <- do.call(rbind, results_list)

  } else {
    # Perform ANOVA for each variable (ungrouped)
    results_list <- lapply(var_names, function(var_name) {
      tryCatch({
        anova_result <- .anova_single(data, var_name, g_name, w_name,
                                      conf.level)
        if (!is.na(anova_result$note)) {
          .warn_not_computed("oneway_anova", var_name, anova_result$note)
        }
        .anova_result_row(anova_result, var_name)
      }, error = function(e) {
        cli_abort("{.fn oneway_anova} failed for {.var {var_name}}.",
                  parent = e, call = NULL)
      })
    })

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
      conf.level = conf.level,
      group_levels = g_levels,
      data = data[, unique(c(var_names, g_name, w_name, grp_vars)), drop = FALSE]
    ),
    class = "oneway_anova"
  )
}

# ==============================================================================
# INTERNAL HELPERS
# ==============================================================================

#' Descriptive statistics by group for a one-way ANOVA
#' @noRd
.anova_descriptives <- function(y, g, w, group_levels, conf.level) {
  if (is.null(w)) {
    # Descriptive statistics by group
    group_stats <- lapply(group_levels, function(level) {
      group_data <- y[g == level]
      n <- length(group_data)
      mean_val <- mean(group_data)
      sd_val <- sd(group_data)
      se_val <- sd_val / sqrt(n)

      # Confidence interval for mean (undefined for a one-case group)
      t_val <- if (n > 1) qt((1 + conf.level) / 2, df = n - 1) else NA_real_
      ci_lower <- mean_val - t_val * se_val
      ci_upper <- mean_val + t_val * se_val

      list(
        level = level,
        n = n,
        mean = mean_val,
        sd = sd_val,
        se = se_val,
        ci_lower = ci_lower,
        ci_upper = ci_upper
      )
    })
  } else {
    # Weighted descriptive statistics by group (SPSS frequency-weights spec)
    #
    # Earlier versions of this block had three bugs that produced systematic
    # drift from SPSS in weighted ANOVA descriptives:
    #   1. Variance divisor was sum(w) (population formula); SPSS uses
    #      (sum(w) - 1) sample formula.
    #   2. SE used sqrt(physical n); SPSS uses sqrt(sum(w)).
    #   3. CI t-critical-value used Kish design effective N; SPSS uses
    #      df = sum(w) - 1.
    # Fixed 2026-05-19. See VALIDATION_CHARTER.md §5.1.
    group_stats <- lapply(group_levels, function(level) {
      group_indices <- g == level
      group_data <- y[group_indices]
      group_weights <- w[group_indices]

      n <- length(group_data)              # physical count (for output)
      sw <- sum(group_weights)             # unrounded weighted N
      weighted_n_display <- round(sw)      # for display N column

      # Weighted mean
      weighted_mean <- sum(group_data * group_weights) / sw

      # Sample-formula weighted variance (divisor sw - 1; undefined for a
      # group whose weights sum to <= 1)
      weighted_var <- if (sw > 1) {
        sum(group_weights * (group_data - weighted_mean)^2) / (sw - 1)
      } else NA_real_
      weighted_sd <- sqrt(weighted_var)

      # SE = SD / sqrt(weighted N)
      weighted_se <- weighted_sd / sqrt(sw)

      # CI with df = sw - 1 (SPSS sample-formula convention)
      t_val <- if (sw > 1) qt((1 + conf.level) / 2, df = sw - 1) else NA_real_
      ci_lower <- weighted_mean - t_val * weighted_se
      ci_upper <- weighted_mean + t_val * weighted_se

      list(
        level = level,
        n = n,
        weighted_n = weighted_n_display,
        mean = weighted_mean,
        sd = weighted_sd,
        se = weighted_se,
        ci_lower = ci_lower,
        ci_upper = ci_upper
      )
    })
  }
  names(group_stats) <- group_levels
  group_stats
}

#' Classical one-way ANOVA: sums of squares, F test, and effect sizes
#' @noRd
.anova_classical <- function(y, g, w, group_levels) {
  if (is.null(w)) {
    # Standard ANOVA
    aov_result <- aov(y ~ g)
    aov_summary <- summary(aov_result)[[1]]

    # Extract ANOVA components
    ss_between <- aov_summary["g", "Sum Sq"]
    ss_within <- aov_summary["Residuals", "Sum Sq"]
    ss_total <- ss_between + ss_within
    df_between <- aov_summary["g", "Df"]
    df_within <- aov_summary["Residuals", "Df"]
    ms_between <- aov_summary["g", "Mean Sq"]
    ms_within <- aov_summary["Residuals", "Mean Sq"]
    f_stat <- aov_summary["g", "F value"]
    p_value <- aov_summary["g", "Pr(>F)"]
  } else {
    # Weighted ANOVA calculations
    # Overall weighted mean
    grand_mean <- sum(y * w) / sum(w)

    # Between-group sum of squares (weighted)
    ss_between <- 0
    for (level in group_levels) {
      group_indices <- g == level
      group_weights <- w[group_indices]
      group_mean <- sum(y[group_indices] * group_weights) / sum(group_weights)
      ss_between <- ss_between + sum(group_weights) * (group_mean - grand_mean)^2
    }

    # Within-group sum of squares (weighted)
    ss_within <- 0
    for (level in group_levels) {
      group_indices <- g == level
      group_data <- y[group_indices]
      group_weights <- w[group_indices]
      group_mean <- sum(group_data * group_weights) / sum(group_weights)
      ss_within <- ss_within + sum(group_weights * (group_data - group_mean)^2)
    }

    ss_total <- ss_between + ss_within
    df_between <- length(group_levels) - 1

    # For weighted analyses, df_within = floor(sum(w)) - k.
    # NB: SPSS ONEWAY uses floor(sum(w)) (truncation) here, NOT
    # round(sum(w)) and NOT unrounded sum(w). Empirically verified against
    # SPSS v29 ONEWAY output 2026-05-19 — see VALIDATION_CHARTER.md §5.1.
    # This differs from t_test's convention (which uses unrounded sum(w));
    # the inconsistency is a SPSS quirk reproduced here for compatibility.
    df_within <- floor(sum(w)) - length(group_levels)

    ms_between <- ss_between / df_between
    ms_within <- ss_within / df_within
    f_stat <- ms_between / ms_within
    p_value <- pf(f_stat, df_between, df_within, lower.tail = FALSE)
  }

  # Effect sizes
  eta_squared <- ss_between / ss_total
  epsilon_squared <- (ss_between - (df_between * ms_within)) / ss_total
  omega_squared <- (ss_between - (df_between * ms_within)) / (ss_total + ms_within)

  # Ensure effect sizes are non-negative
  epsilon_squared <- max(0, epsilon_squared)
  omega_squared <- max(0, omega_squared)

  list(
    ss_between = ss_between,
    ss_within = ss_within,
    ss_total = ss_total,
    df_between = df_between,
    df_within = df_within,
    ms_between = ms_between,
    ms_within = ms_within,
    f_stat = f_stat,
    p_value = p_value,
    eta_squared = eta_squared,
    epsilon_squared = epsilon_squared,
    omega_squared = omega_squared
  )
}

#' Weighted Welch robust test for equality of means (SPSS-compatible)
#' @noRd
.anova_welch_weighted <- function(y, g, w, group_levels) {
  # Weighted Welch test (SPSS-optimized)
  # Calculate group statistics for SPSS-compatible Welch test
  w_total_groups <- numeric(length(group_levels))
  group_means_welch <- numeric(length(group_levels))
  group_vars_welch <- numeric(length(group_levels))

  for (i in seq_along(group_levels)) {
    level <- group_levels[i]
    group_indices <- g == level
    group_data <- y[group_indices]
    group_weights <- w[group_indices]

    w_total_groups[i] <- sum(group_weights)
    group_means_welch[i] <- sum(group_data * group_weights) / sum(group_weights)

    # SPSS-compatible variance calculation
    group_vars_welch[i] <- sum(group_weights * (group_data - group_means_welch[i])^2) / (sum(group_weights) - 1)
  }

  # Classical Welch ANOVA with frequency weights (SPSS-compatible).
  # Welch weights = n_i / s_i^2; the Welch-weighted grand mean is used
  # as the centre for the F-statistic numerator (NOT the unweighted
  # grand mean).
  welch_weights    <- w_total_groups / group_vars_welch
  grand_mean_welch <- sum(welch_weights * group_means_welch) / sum(welch_weights)

  # Classical Welch F-statistic
  numerator_welch <- sum(welch_weights * (group_means_welch - grand_mean_welch)^2) / (length(group_levels) - 1)
  denominator_welch <- sum((1 - welch_weights / sum(welch_weights))^2 / (w_total_groups - 1))
  welch_f <- numerator_welch / (1 + 2 * (length(group_levels) - 2) / (length(group_levels)^2 - 1) * denominator_welch)

  df1_welch <- length(group_levels) - 1

  # Satterthwaite degrees of freedom approximation
  df2_welch <- (length(group_levels)^2 - 1) / (3 * denominator_welch)

  welch_p <- pf(welch_f, df1_welch, df2_welch, lower.tail = FALSE)

  list(
    statistic = welch_f,
    parameter = c(df1_welch, df2_welch),
    p.value = welch_p,
    method = "Weighted Welch ANOVA (Classical Formula)"
  )
}

#' One-way ANOVA for a single dependent variable
#'
#' Orchestrates .anova_descriptives(), .anova_classical(), and the Welch
#' robust test (weighted or unweighted), and assembles the SPSS-style
#' ANOVA table.
#' @noRd
.anova_single <- function(data, var_name, group_name, weight_name, conf.level) {
  # Get the variable values
  y <- data[[var_name]]
  g <- data[[group_name]]

  # Remove NA values
  valid_indices <- !is.na(y) & !is.na(g)
  w <- NULL
  if (!is.null(weight_name)) {
    w <- data[[weight_name]]
    valid_indices <- valid_indices & !is.na(w) & w > 0
    w <- w[valid_indices]
  }
  y <- y[valid_indices]
  g <- g[valid_indices]

  if (length(y) == 0) {
    return(.anova_not_computed("no non-missing values",
                               is_weighted = !is.null(weight_name)))
  }

  if (length(unique(g)) < 2) {
    present <- unique(as.character(g))
    return(.anova_not_computed(
      sprintf("only 1 group with valid data (%s); at least 2 are needed",
              present[1]),
      is_weighted = !is.null(weight_name)
    ))
  }

  # Get group levels (factor order; oneway_anova() converted `group`)
  g <- droplevels(.group_factor(g))
  group_levels <- levels(g)

  group_stats <- .anova_descriptives(y, g, w, group_levels, conf.level)

  # A constant DV (or one constant within every group) has SS = 0/0 up to
  # floating-point noise: F would be pure rounding error
  reason <- .dv_degenerate_reason(y, g)
  if (!is.null(reason)) {
    return(.anova_not_computed(reason, group_stats,
                               is_weighted = !is.null(weight_name)))
  }

  classical <- .anova_classical(y, g, w, group_levels)

  # Welch's robust test needs a variance estimate > 0 in every group; like
  # SPSS, it is not computed otherwise (oneway.test() aborted the whole
  # call on a one-case group, the weighted formula returned NaN)
  welch_reason <- .group_variance_reason(.group_variance_problems(y, g, w),
                                         weighted = !is.null(weight_name))
  if (!is.null(welch_reason)) {
    welch_result <- list(statistic = NA_real_,
                         parameter = c(NA_real_, NA_real_),
                         p.value = NA_real_,
                         method = "Welch",
                         note = welch_reason)
  } else if (is.null(weight_name)) {
    # Welch's ANOVA (robust test)
    welch_result <- oneway.test(y ~ g, var.equal = FALSE)
  } else {
    welch_result <- .anova_welch_weighted(y, g, w, group_levels)
  }

  # ANOVA table - always show classical ANOVA values like SPSS
  anova_table <- data.frame(
    Source = c("Between Groups", "Within Groups", "Total"),
    Sum_Squares = c(classical$ss_between, classical$ss_within, classical$ss_total),
    df = c(classical$df_between, classical$df_within,
           classical$df_between + classical$df_within),
    Mean_Square = c(classical$ms_between, classical$ms_within, ""),
    F = c(classical$f_stat, "", ""),
    p_value = c(classical$p_value, "", ""),
    stringsAsFactors = FALSE
  )

  # Always return classical ANOVA as primary (like SPSS), Welch test is separate
  list(
    f_stat = classical$f_stat,
    df1 = classical$df_between,
    df2 = classical$df_within,
    p_value = classical$p_value,
    eta_squared = classical$eta_squared,
    epsilon_squared = classical$epsilon_squared,
    omega_squared = classical$omega_squared,
    group_stats = group_stats,
    anova_table = anova_table,
    welch_result = welch_result,
    is_weighted = !is.null(weight_name),
    note = NA_character_
  )
}

#' Result of a one-way ANOVA that cannot be computed
#'
#' Same shape as a regular .anova_single() result, statistics NA, the
#' reason in `note` (printed as "not computed (<reason>)").
#' @noRd
.anova_not_computed <- function(reason, group_stats = NULL, is_weighted = FALSE) {
  list(
    f_stat = NA_real_, df1 = NA_real_, df2 = NA_real_, p_value = NA_real_,
    eta_squared = NA_real_, epsilon_squared = NA_real_,
    omega_squared = NA_real_,
    group_stats = group_stats, anova_table = NULL, welch_result = NULL,
    is_weighted = is_weighted,
    note = reason
  )
}

#' Build one row of the oneway_anova results data frame
#'
#' Shared by the grouped and ungrouped assembly paths; group_info (a
#' one-row data frame of group keys) is prepended for grouped results.
#' @noRd
.anova_result_row <- function(anova_result, var_name, group_info = NULL) {
  cols <- list(
    Variable = var_name,
    F_statistic = anova_result$f_stat,
    df1 = anova_result$df1,
    df2 = anova_result$df2,
    p_value = anova_result$p_value,
    eta_squared = anova_result$eta_squared,
    epsilon_squared = anova_result$epsilon_squared,
    omega_squared = anova_result$omega_squared
  )
  if (!is.null(group_info)) {
    cols <- c(list(group_info), cols)
  }
  result_df <- do.call(data.frame, cols)
  result_df$group_stats <- list(anova_result$group_stats)
  result_df$anova_table <- list(anova_result$anova_table)
  result_df$welch_result <- list(anova_result$welch_result)
  result_df$is_weighted <- anova_result$is_weighted
  result_df$note <- anova_result$note %||% NA_character_
  result_df
}

#' Print ANOVA test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"oneway_anova"}.
#' Shows a one-line summary per variable with F statistic, p-value,
#' effect size, and sample size.
#'
#' For the full detailed output, use \code{summary()}.
#'
#' @param x An object of class \code{"oneway_anova"} returned by \code{\link{oneway_anova}}.
#' @param digits Number of decimal places to display (default: 3).
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- oneway_anova(survey_data, life_satisfaction,
#'                        group = education)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print oneway_anova
print.oneway_anova <- function(x, digits = 3, ...) {

  weighted_tag <- if (!is.null(x$weights)) " [Weighted]" else ""
  group_tag <- paste0(" by ", x$group)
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
        .print_oneway_anova_compact(group_results, j, group_tag, weighted_tag, digits)
      }
    }
  } else {
    for (i in seq_len(nrow(results))) {
      if (is.na(results$Variable[i])) next
      .print_oneway_anova_compact(results, i, group_tag, weighted_tag, digits)
    }
  }

  print_summary_hint()
  invisible(x)
}

#' Print a compact one-line summary for a single ANOVA variable
#' @noRd
.print_oneway_anova_compact <- function(results, i, group_tag, weighted_tag, digits) {
  var_name <- results$Variable[i]
  f_val    <- results$F_statistic[i]
  df1_val  <- results$df1[i]
  df2_val  <- results$df2[i]
  p_val    <- as.numeric(results$p_value[i])
  eta_val  <- results$eta_squared[i]

  print_line(sprintf("One-Way ANOVA: %s%s%s\n", var_name, group_tag, weighted_tag))

  if (!is.na(f_val)) {
    eta_interp <- if (abs(eta_val) < 0.01) "negligible"
                  else if (abs(eta_val) < 0.06) "small"
                  else if (abs(eta_val) < 0.14) "medium"
                  else "large"

    # Calculate total N from group stats
    stats <- results$group_stats[[i]]
    if (!is.null(stats)) {
      if (!is.null(stats[[1]]$weighted_n)) {
        n_total <- round(sum(sapply(stats, function(s) s$weighted_n)))
      } else {
        n_total <- sum(sapply(stats, function(s) s$n))
      }
    } else {
      n_total <- df1_val + df2_val + 1
    }

    print_line(sprintf("  F(%s, %s) = %.*f, %s, eta2 = %.*f (%s), N = %s\n",
                .fmt_df(df1_val, 1), .fmt_df(df2_val, 1), digits, f_val,
                format_p_stars(p_val, digits),
                digits, eta_val, eta_interp,
                formatC(round(n_total), format = "f", digits = 0)))
  } else {
    note <- if ("note" %in% names(results)) results$note[i] else NA_character_
    print_line(sprintf("  not computed (%s)\n",
                if (!is.na(note)) note else "see warning"))
  }
}

# Internal implementation for verbose ANOVA output (used by both
# print.summary.oneway_anova and can be reused by print.oneway_anova
# if needed in the future).
.print_oneway_anova_impl <- function(x, digits = 3) {
  weights_name <- x$weights
  is_weighted <- !is.null(weights_name)

  # Print basic info
  cat("\n")
  multi_var_suffix <- ifelse(length(x$variables) > 1, " for each variable", "")
  test_info <- list(
    "Dependent variable" = if (!x$is_grouped && length(x$variables) == 1) x$variables[1] else NULL,
    "Grouping variable" = x$group,
    "Weights variable" = x$weights
  )
  print_info_section(test_info)
  test_params <- list(
    conf.level = x$conf.level
  )
  print_test_parameters(test_params)
  print_line(sprintf("- Null hypothesis: All group means are equal%s\n", multi_var_suffix))
  print_line(sprintf("- Alternative hypothesis: At least one group mean differs%s\n", multi_var_suffix))

  # Add significance stars
  p_values <- x$results$p_value
  if (is.character(p_values)) {
    p_numeric <- suppressWarnings(as.numeric(p_values))
    p_numeric[is.na(p_numeric)] <- 1
  } else {
    p_numeric <- p_values
  }
  x$results$sig <- sapply(p_numeric, add_significance_stars)

  ci_label <- paste0(format(100 * x$conf.level), "% CI")

  # Resolve show toggles (default TRUE when called without summary object)
  show_descriptives <- if (!is.null(x$show)) isTRUE(x$show$descriptives) else TRUE
  show_anova_table  <- if (!is.null(x$show)) isTRUE(x$show$anova_table) else TRUE
  show_effect_sizes <- if (!is.null(x$show)) isTRUE(x$show$effect_sizes) else TRUE

  # Internal helper: print a single variable block
  .print_var_block <- function(var_results, idx) {
    var <- var_results$Variable[idx]
    stats <- var_results$group_stats[[idx]]
    anova_table <- var_results$anova_table[[idx]]
    welch_result <- var_results$welch_result[[idx]]

    print_line(sprintf("\n--- %s ---\n", var))

    # Descriptive statistics (gated): SPSS ONEWAY "Descriptives" with the
    # confidence interval for each group mean at `conf.level`
    if (show_descriptives && !is.null(stats)) {
      print_line(sprintf("\n%sDescriptive Statistics:\n", if (is_weighted) "Weighted " else ""))
      num <- function(field) vapply(stats, function(st) {
        as.numeric(st[[field]] %||% NA_real_)
      }, numeric(1))
      n_shown <- if (is_weighted) num("weighted_n") else num("n")
      .print_table_utf8(data.frame(
        Group = names(stats),
        N = fmt_int(n_shown),
        Mean = fmt_num(num("mean"), digits),
        `Std. Deviation` = fmt_num(num("sd"), digits),
        `Std. Error` = fmt_num(num("se"), digits),
        Lower = fmt_num(num("ci_lower"), digits),
        Upper = fmt_num(num("ci_upper"), digits),
        check.names = FALSE, stringsAsFactors = FALSE
      ), col_labels = c(Group = x$group,
                        Lower = paste(ci_label, "Lower"),
                        Upper = paste(ci_label, "Upper")))
    }

    # ANOVA table (gated)
    if (show_anova_table) {
      if (!is.null(anova_table)) {
        print_line(sprintf("\n%s:\n", ifelse(is_weighted, "Weighted ANOVA Results", "ANOVA Results")))
        at_num <- function(col) suppressWarnings(as.numeric(anova_table[[col]]))
        f_p <- at_num("p_value")
        .print_table_utf8(data.frame(
          Source = anova_table$Source,
          `Sum of Squares` = fmt_num(at_num("Sum_Squares"), digits),
          df = .fmt_df(at_num("df"), digits),
          `Mean Square` = fmt_num(at_num("Mean_Square"), digits),
          F = fmt_num(at_num("F"), digits),
          Sig = fmt_p(f_p, digits),
          sig = add_significance_stars(f_p),
          check.names = FALSE, stringsAsFactors = FALSE
        ), col_labels = c(Source = "", sig = ""))
      }

      # Welch test (part of anova_table section). SPSS ONEWAY prints it as
      # "Robust Tests of Equality of Means" (not an assumption test), df2
      # with decimals.
      if (!is.null(welch_result)) {
        cat("\nRobust Tests of Equality of Means:\n")
        if (!is.null(welch_result$note) || is.na(welch_result$statistic)) {
          print_line(sprintf("  Welch: not computed (%s)\n",
                      welch_result$note %||% "see warning"))
        } else {
          welch_p <- as.numeric(welch_result$p.value)
          .print_table_utf8(data.frame(
            Test = "Welch",
            Statistic = fmt_num(as.numeric(welch_result$statistic), digits),
            df1 = .fmt_df(welch_result$parameter[1], digits),
            df2 = .fmt_df(welch_result$parameter[2], digits),
            Sig = fmt_p(welch_p, digits),
            sig = add_significance_stars(welch_p),
            stringsAsFactors = FALSE
          ), col_labels = c(Test = "", sig = ""))
        }
      }
    }

    # Not computed (constant DV, ...): say why instead of NA tables
    if (is.na(var_results$F_statistic[idx]) && (show_anova_table || show_effect_sizes)) {
      note <- if ("note" %in% names(var_results)) var_results$note[idx] else NA_character_
      print_line(sprintf("\nANOVA not computed (%s).\n",
                  if (!is.na(note)) note else "see warning"))
    }

    # Effect sizes (gated)
    if (show_effect_sizes) {
      eta_val <- var_results$eta_squared[idx]
      epsilon_val <- var_results$epsilon_squared[idx]
      omega_val <- var_results$omega_squared[idx]

      if (!is.na(eta_val)) {
        effect_size_category <- if (abs(eta_val) < 0.01) "negligible" else
                               if (abs(eta_val) < 0.06) "small" else
                               if (abs(eta_val) < 0.14) "medium" else "large"

        cat("\nEffect Sizes:\n")
        .print_table_utf8(data.frame(
          Variable = var,
          `Eta Squared` = fmt_num(eta_val, digits),
          `Epsilon Squared` = fmt_num(epsilon_val, digits),
          `Omega Squared` = fmt_num(omega_val, digits),
          Magnitude = effect_size_category,
          check.names = FALSE, stringsAsFactors = FALSE
        ))
      }
    }
  }

  # Template Standard: Dual grouped data detection
  is_grouped_data <- isTRUE(x$is_grouped)

  if (is_grouped_data) {
    groups <- unique(x$results[x$groups])
    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]

      group_results <- x$results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      if (nrow(group_results) == 0) next
      group_results <- group_results[!is.na(group_results$Variable), ]
      if (nrow(group_results) == 0) next

      print_group_header(group_values)

      for (j in seq_len(nrow(group_results))) {
        .print_var_block(group_results, j)
      }
    }
  } else {
    valid_results <- x$results[!is.na(x$results$Variable), ]
    for (i in seq_len(nrow(valid_results))) {
      .print_var_block(valid_results, i)
    }
  }

  # Footer sections
  if (show_anova_table) {
    print_significance_legend()
  }

  if (show_effect_sizes) {
    cat("\nEffect Size Interpretation:\n")
    print_line("- Eta-squared: Proportion of variance explained (biased upward)\n")
    cat("- Epsilon-squared: Less biased than eta-squared\n")
    print_line("- Omega-squared: Unbiased estimate (preferred for publication)\n")
    cat("- Small effect: eta-squared ~ 0.01\n")
    cat("- Medium effect: eta-squared ~ 0.06\n")
    cat("- Large effect: eta-squared ~ 0.14\n")
  }

  # Post-hoc note (always shown)
  if (x$is_grouped) {
    print_line("\nPost-hoc tests: Use tukey_test() for pairwise comparisons on each variable within each group\n")
  } else {
    print_line(sprintf("\nPost-hoc tests: Use tukey_test() for pairwise comparisons%s\n",
                ifelse(length(x$variables) > 1, " on each variable", "")))
  }
}

#' Summary method for one-way ANOVA results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including group descriptives, ANOVA table with Welch test, and effect sizes.
#'
#' @param object A \code{oneway_anova} result object.
#' @param descriptives Logical. Show group descriptive statistics? (Default: TRUE)
#' @param anova_table Logical. Show ANOVA results table and Welch test? (Default: TRUE)
#' @param effect_sizes Logical. Show effect size measures? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.oneway_anova} object.
#'
#' @examples
#' result <- oneway_anova(survey_data, life_satisfaction, group = education)
#' summary(result)
#' summary(result, effect_sizes = FALSE)
#'
#' @seealso \code{\link{oneway_anova}} for the main analysis function.
#' @export
#' @method summary oneway_anova
summary.oneway_anova <- function(object, descriptives = TRUE, anova_table = TRUE,
                                  effect_sizes = TRUE, digits = 3, ...) {
  build_summary_object(
    object = object,
    show = list(descriptives = descriptives, anova_table = anova_table,
                effect_sizes = effect_sizes),
    digits = digits,
    class_name = "summary.oneway_anova"
  )
}

#' Print summary of one-way ANOVA results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a one-way ANOVA, with sections
#' controlled by the boolean parameters passed to
#' \code{\link{summary.oneway_anova}}.  Sections include group descriptives,
#' ANOVA table, homogeneity of variances (Levene's test), and effect sizes.
#'
#' @param x A \code{summary.oneway_anova} object created by
#'   \code{\link{summary.oneway_anova}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- oneway_anova(survey_data, life_satisfaction, group = education)
#' summary(result)                        # all sections
#' summary(result, descriptives = FALSE)  # hide group statistics
#'
#' @seealso \code{\link{oneway_anova}} for the main analysis,
#'   \code{\link{summary.oneway_anova}} for summary options.
#' @export
#' @method print summary.oneway_anova
print.summary.oneway_anova <- function(x, ...) {
  digits <- x$digits
  weights_name <- x$weights
  title <- get_standard_title("One-Way ANOVA", weights_name, "Results")
  print_header(title, newline_before = FALSE)
  .print_oneway_anova_impl(x, digits)
  invisible(x)
}

