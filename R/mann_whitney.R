
#' Compare Two Groups Without Assuming Normal Data
#'
#' @description
#' \code{mann_whitney()} compares two groups when your data isn't normally
#' distributed or when you have ordinal data (like ratings or rankings). It's the
#' go-to alternative when t-tests aren't appropriate.
#'
#' Think of it as:
#' - A robust way to compare groups that works with any data shape
#' - Perfect for Likert scales, ratings, or skewed distributions
#' - A test that compares the typical values between groups
#'
#' The test tells you:
#' - Whether one group tends to have higher values than the other
#' - How strong the difference is (effect size)
#' - Which group has higher average ranks
#'
#' @param data Your survey data (a data frame or tibble)
#' @param ... The variables you want to compare between groups. You can list
#'   multiple variables or use helpers like \code{starts_with("satisfaction")}
#' @param group The categorical variable that defines your two groups (e.g., gender,
#'   treatment/control). Must have exactly two groups.
#' @param weights Optional survey weights, rounded to whole numbers as in
#'   SPSS (see "Weighted analyses"). Give a column name (unquoted or as a
#'   string), an expression such as \code{sampling_weight * 2}, or a numeric
#'   vector with one weight per row.
#' @param mu The hypothesized location shift of group 1 against group 2
#'   (Default: 0, meaning no difference; this is the SPSS test). As in
#'   \code{wilcox.test()}, group-1 values are shifted by \code{mu} before
#'   ranking, so U, W, Z, r and p all refer to the same hypothesis.
#' @param alternative Direction of the test:
#'   \itemize{
#'     \item \code{"two.sided"} (default): Test if groups are different.
#'       Z is reported as SPSS does, from the smaller U (never positive).
#'     \item \code{"greater"}: Test if group 1 > group 2
#'     \item \code{"less"}: Test if group 1 < group 2
#'   }
#'   For a one-sided test Z is directional (positive when group 1 tends to
#'   have higher values), so its sign matches the p-value.
#' @param conf.level Not used. Rank tests report no confidence interval
#'   (SPSS \code{NPAR TESTS} neither); kept for backward compatibility.
#' @param exact Also compute the exact permutation test (SPSS
#'   \code{/METHOD=EXACT})? Adds \code{p_exact_2sided},
#'   \code{p_exact_1sided} and \code{p_point} (Default: FALSE). See
#'   "Exact p-values".
#'
#' @return Test results showing whether groups differ, including:
#' - U and W statistics (test statistics)
#' - Z-score and p-value (are groups different?)
#' - \code{p_exact}: for small samples the exact p-value SPSS always prints
#'   (\code{"Exact Sig. [2*(1-tailed Sig.)]"}), otherwise \code{NA}
#' - With \code{exact = TRUE}: \code{p_exact_2sided}, \code{p_exact_1sided}
#'   and \code{p_point} (point probability)
#' - Effect size r (\code{r_effect}, how big is the difference?)
#' - Rank means for each group (which group is higher?)
#'   Use \code{summary()} for the full SPSS-style output with toggleable sections.
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: If p < 0.05, the groups are significantly different
#' - p < 0.001: Very strong evidence of difference
#' - p < 0.01: Strong evidence of difference
#' - p < 0.05: Moderate evidence of difference
#' - p >= 0.05: No significant difference found
#'
#' **Effect Size r** (How big is the difference?):
#' - |r| < 0.1: Negligible difference
#' - 0.1 to < 0.3: Small difference
#' - 0.3 to < 0.5: Medium difference
#' - 0.5 or higher: Large difference
#'
#' **Rank Mean Difference**:
#' - Positive: Group 1 tends to have higher values
#' - Negative: Group 2 tends to have higher values
#' - Zero: Groups have similar distributions
#'
#' ## When to Use This
#'
#' Use Mann-Whitney test when:
#' - Your data is not normally distributed (skewed, outliers)
#' - You have ordinal data (rankings, Likert scales)
#' - Sample sizes are small (< 30 per group)
#' - You want a robust alternative to the t-test
#' - You're comparing satisfaction ratings, income, or other skewed variables
#'
#' ## Advantages Over t-test
#'
#' - Works with any data distribution
#' - Not affected by outliers
#' - Valid for ordinal data
#' - No assumptions about variance
#' - More robust for real-world data
#'
#' ## Tips for Success
#'
#' - Each group should have at least 5 observations
#' - The test compares distributions, not just means
#' - Look at both p-values and effect sizes
#' - Consider plotting the data to see the pattern
#' - Use this for Likert scales and rating data
#'
#' ## Exact p-values
#'
#' The p-value in \code{p_value} uses the normal approximation, as SPSS's
#' "Asymp. Sig.". For small samples (\eqn{n_1 n_2 \le 400} and
#' \eqn{n_1 n_2 / 2 + \min(n_1, n_2) \le 220}) SPSS also prints the exact
#' p-value \code{"Exact Sig. [2*(1-tailed Sig.)]"}: twice the probability of a U as
#' small as the observed one, from the distribution of U without ties (SPSS
#' notes "Not corrected for ties"). \code{mann_whitney()} reports it as
#' \code{p_exact}; with a one-sided \code{alternative} it is the one tail.
#'
#' \code{exact = TRUE} adds the exact permutation test of SPSS
#' \code{/METHOD=EXACT}: the distribution of the rank sum over all ways to
#' split the cases into the two groups. Tied values keep their midranks, so
#' these p-values are exact also with ties. As in SPSS, the two-sided
#' p-value is the probability of a rank sum at least as far from its
#' expected value as the observed one, the one-sided p-value the
#' probability in the direction of the observed rank sum and the point
#' probability that of the observed rank sum itself. For large samples the
#' computation is skipped with a warning; the asymptotic p-value is then
#' accurate.
#'
#' ## Weighted analyses
#'
#' As SPSS \code{NPAR TESTS} does, \code{mann_whitney()} rounds each case
#' weight to a whole number and counts the case that many times. A weight
#' that rounds to 0 removes the case. Design weights close to 1 often all
#' round to 1; the result then equals the unweighted test, and a warning and
#' the output say so. For a design-based test with unrounded weights use
#' \code{survey::svyranktest()}.
#'
#' @seealso
#' \code{\link[stats]{wilcox.test}} for the base R Wilcoxon test function.
#' 
#' \code{\link[survey]{svyranktest}} for survey-weighted rank tests.
#' 
#' \code{\link{t_test}} for parametric t-tests.
#'
#' \code{\link{summary.mann_whitney}} for detailed output with toggleable sections.
#'
#' @references
#' Mann, H. B., & Whitney, D. R. (1947). On a test of whether one of two random 
#' variables is stochastically larger than the other. The Annals of Mathematical 
#' Statistics, 18(1), 50-60.
#' 
#' Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics
#' Bulletin, 1(6), 80-83.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#' 
#' # Basic Mann-Whitney test (non-parametric comparison)
#' survey_data %>%
#'   mann_whitney(age, group = gender)
#' 
#' # Multiple variables
#' survey_data %>%
#'   mann_whitney(age, income, life_satisfaction, group = region)
#' 
#' # Using tidyselect helpers
#' survey_data %>%
#'   mann_whitney(starts_with("trust_"), group = gender)
#' 
#' # Weights: here the number of respondents per combination of answers
#' survey_data %>%
#'   count(gender, life_satisfaction) %>%
#'   mann_whitney(life_satisfaction, group = gender, weights = n)
#' 
#' # Grouped analysis (separate tests for each education level)
#' survey_data %>%
#'   group_by(education) %>%
#'   mann_whitney(life_satisfaction, group = gender)
#' 
#' # One-sided test
#' survey_data %>%
#'   mann_whitney(life_satisfaction, group = region, alternative = "greater")
#'
#' # Small sample: exact p-values (SPSS /METHOD=EXACT)
#' survey_data %>%
#'   filter(id <= 16) %>%
#'   mann_whitney(life_satisfaction, group = gender, exact = TRUE)
#' 
#' # --- Three-layer output ---
#' result <- survey_data %>%
#'   mann_whitney(income, group = gender)
#' result              # compact one-line overview
#' summary(result)     # full detailed output with all sections
#' summary(result, effect_sizes = FALSE)  # hide effect sizes
#'
#' @family hypothesis_tests
#' @export
mann_whitney <- function(data, ..., group, weights = NULL, mu = 0, 
                             alternative = c("two.sided", "less", "greater"),
                             conf.level = 0.95, exact = FALSE) {
  .check_required("data")
  .check_flag_args("exact", data)
  .check_conf_level(conf.level)
  
  # Input validation
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }
  
  alternative <- .match_choice(alternative)
  
  # Check if data is grouped
  is_grouped <- inherits(data, "grouped_df")
  grp_vars <- if (is_grouped) dplyr::group_vars(data) else NULL
  
  # Select variables using centralized helper
  vars <- .process_variables(data, ...)
  var_names <- names(vars)

  # Process group variable (required for Mann-Whitney test)
  if (missing(group)) {
    cli_abort("{.arg group} is required for Mann-Whitney test.")
  }
  group_quo <- enquo(group)
  if (quo_is_null(group_quo)) {
    cli_abort("{.arg group} is required for Mann-Whitney test.")
  }

  g_name <- .select_group(data, group_quo)
  var_names <- .drop_test_group(var_names, g_name)
  # As t_test(): ungrouped data must have exactly 2 groups (3+ groups gave
  # a warning and an NA row per variable). Grouped data may use different
  # pairs per group_by() group (checked per variable below).
  g_all <- .group_factor(data[[g_name]])
  g_present <- levels(droplevels(g_all[!is.na(g_all)]))
  g_show <- cli::cli_vec(g_present, list("vec-last" = " and "))
  if (length(g_present) < 2 || (!is_grouped && length(g_present) != 2)) {
    cli_abort(c(
      "Grouping variable {.var {g_name}} must have exactly 2 groups.",
      "x" = if (length(g_present) > 0) {
        "Found {length(g_present)}: {.val {g_show}}."
      } else {
        "It has no non-missing values."
      },
      "i" = if (length(g_present) > 2) {
        "For 3 or more groups use {.fn kruskal_wallis}; to compare two of them, filter the data first."
      }
    ))
  }
  .np_check_rank_vars(data, var_names)

  # Case weights are rounded to whole numbers (SPSS NPAR TESTS)
  weights_info <- .process_rounded_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name
  w_col <- weights_info$column

  if (!is.numeric(mu) || length(mu) != 1 || !is.finite(mu)) {
    cli_abort("{.arg mu} must be a single finite number.")
  }
  if (!is.logical(exact) || length(exact) != 1 || is.na(exact)) {
    cli_abort("{.arg exact} must be {.code TRUE} or {.code FALSE}.")
  }

  # Helper function to perform Mann-Whitney test for a single variable
  perform_single_mann_whitney <- function(data, var_name, group_name, weight_name = NULL) {
    # Get the variable values (ordered factors ranked by level order)
    x <- .np_rank_values(data[[var_name]])
    # SPSS order (by code) and value labels instead of codes
    g <- .group_factor(data[[group_name]])
    
    # Valid cases; a case whose weight rounds to 0 does not exist for SPSS
    w <- if (is.null(weight_name)) rep(1, length(x)) else data[[weight_name]]
    valid_indices <- !is.na(x) & !is.na(g) & !is.na(w) & w > 0
    x <- x[valid_indices]
    g <- g[valid_indices]
    w <- w[valid_indices]
    .np_check_values(x, var_name)

    # Get unique levels preserving original order (SPSS convention)
    g_levels <- levels(droplevels(g))

    if (length(g_levels) != 2) {
      n_g <- length(g_levels)
      cli_abort(c(
        "{.var {group_name}} has {n_g} group{?s} with valid values; the Mann-Whitney test needs exactly 2.",
        "i" = if (n_g > 2) "For more than 2 groups, use {.fn kruskal_wallis}."
      ))
    }

    # Weights are whole numbers: each case counts w times (w = 1 unweighted)
    in1 <- g == g_levels[1]
    n1 <- sum(w[in1])
    n2 <- sum(w[!in1])
    N <- n1 + n2

    # H0: the distribution of group 1 is shifted by `mu` against group 2
    # (as in wilcox.test): rank group-1 values minus mu. U, W, Z, r and p
    # therefore all refer to the same hypothesis; mu = 0 is SPSS's test.
    values <- x
    values[in1] <- x[in1] - mu
    # Midranks over the same tie groups as the tie correction and the exact
    # distribution (values equal to 15 significant digits are ties, so
    # 0.1 + 0.2 and 0.3 tie), with and without weights
    ranks <- .weighted_midranks(values, if (is.null(weight_name)) rep(1, length(values)) else w)

    # Rank sums and rank means
    R1 <- sum((w * ranks)[in1])
    R2 <- sum((w * ranks)[!in1])
    rank_mean1 <- R1 / n1
    rank_mean2 <- R2 / n2

    # SPSS reports the smaller U and the rank sum of that group as W
    U1 <- R1 - n1 * (n1 + 1) / 2
    U2 <- R2 - n2 * (n2 + 1) / 2
    U <- min(U1, U2)
    W_report <- if (U1 < U2) R1 else R2

    # Variance of U with tie correction, t = cases per tied value (SPSS)
    ties <- as.numeric(tapply(w, factor(values), sum))
    var_U <- n1 * n2 * ((N + 1) - sum(ties^3 - ties) / (N * (N - 1))) / 12

    # Z without continuity correction (to match SPSS exactly).
    # Two-sided: SPSS reports Z from the smaller U (always <= 0).
    # One-sided: Z is directional (from group 1's U: positive when group
    # 1 tends to be larger), so that its sign matches the alternative.
    expected_U <- n1 * n2 / 2
    if (alternative == "two.sided") {
      Z <- (U - expected_U) / sqrt(var_U)
      p_value <- 2 * stats::pnorm(-abs(Z))
    } else {
      Z <- (U1 - expected_U) / sqrt(var_U)
      p_value <- stats::pnorm(Z, lower.tail = (alternative == "less"))
    }

    # Effect size
    r <- abs(Z) / sqrt(N)

    # SPSS "Exact Sig. [2*(1-tailed Sig.)]", printed for small samples
    # (n1 * n2 <= 400 and n1 * n2 / 2 + min(n1, n2) <= 220): twice the
    # exact lower tail of the smaller U, from the distribution without ties
    # ("Not corrected for ties"); one-sided alternatives: the one tail
    p_exact <- NA_real_
    if (n1 * n2 <= 400 && n1 * n2 / 2 + min(n1, n2) <= 220) {
      p_exact <- if (alternative == "two.sided") {
        min(1, 2 * stats::pwilcox(floor(U + 1e-7), n1, n2))
      } else if (alternative == "less") {
        stats::pwilcox(floor(U1 + 1e-7), n1, n2)
      } else {
        stats::pwilcox(ceiling(U1 - 1e-7) - 1, n1, n2, lower.tail = FALSE)
      }
    }

    # Exact permutation test (SPSS /METHOD=EXACT): distribution of the rank
    # sum of the smaller group over all splits of the cases, with the
    # midranks of tied values (exact also with ties)
    exact_p <- NULL
    if (exact) {
      tie_w <- tapply(w, factor(values), sum)
      t_j <- as.numeric(tie_w)
      r2_j <- 2 * (cumsum(t_j) - t_j) + t_j + 1     # doubled midranks
      small1 <- n1 <= n2
      dist <- .exact_rank_dist(r2_j, t_j, if (small1) n1 else n2, "rank_sum")
      if (is.null(dist)) {
        .warn_exact_too_large("Mann-Whitney test", var_name, N)
        exact_p <- list(p_2sided = NA_real_, p_1sided = NA_real_, p_point = NA_real_)
      } else {
        exact_p <- .exact_p_values(dist, 2 * (if (small1) R1 else R2))
      }
    }

    group_stats <- list(
      group1 = list(name = as.character(g_levels[1]), rank_mean = rank_mean1, n = n1),
      group2 = list(name = as.character(g_levels[2]), rank_mean = rank_mean2, n = n2)
    )

    return(list(
      U = U,
      W = W_report,
      Z = Z,
      p_value = p_value,
      p_exact = p_exact,
      exact_p = exact_p,
      effect_size_r = r,
      rank_mean_diff = rank_mean1 - rank_mean2,
      group_levels = g_levels,
      group_stats = group_stats
    ))
  }

  # Main computation function
  compute_results <- function(data, key = NULL) {
    results_list <- list()
    
    for (var_name in var_names) {
      results_list[[var_name]] <- tryCatch({
        result <- perform_single_mann_whitney(data, var_name, g_name, w_col)
        
        row <- tibble(
          Variable = var_name,
          U = result$U,
          W = result$W,
          Z = result$Z,
          p_value = result$p_value,
          p_exact = result$p_exact,
          r_effect = result$effect_size_r,
          rank_mean_diff = result$rank_mean_diff,
          group_stats = list(result$group_stats),
          reason = NA_character_
        )
        if (exact) {
          row$p_exact_2sided <- result$exact_p$p_2sided
          row$p_exact_1sided <- result$exact_p$p_1sided
          row$p_point <- result$exact_p$p_point
        }
        row

      }, error = function(e) {
        # Keep an all-NA row (returned as the tryCatch value: assignments
        # inside this handler would be local and the row lost)
        where <- .np_where(key)
        reason <- .np_error_reason(e)
        cli_warn(c(
          "Mann-Whitney test not computed for {.var {var_name}}{where}.",
          "x" = "{reason}."
        ))
        row <- tibble(
          Variable = var_name,
          U = NA_real_,
          W = NA_real_,
          Z = NA_real_,
          p_value = NA_real_,
          p_exact = NA_real_,
          r_effect = NA_real_,
          rank_mean_diff = NA_real_,
          group_stats = list(NULL),
          reason = reason
        )
        if (exact) {
          row$p_exact_2sided <- NA_real_
          row$p_exact_1sided <- NA_real_
          row$p_point <- NA_real_
        }
        row
      })
    }
    
    bind_rows(results_list)
  }

  # Execute computation
  if (is_grouped) {
    results <- data %>%
      group_modify(~ compute_results(.x, .y))
  } else {
    results <- compute_results(data)
  }

  # Get group levels for output
  if (!is.null(g_name)) {
    group_levels <- levels(droplevels(.group_factor(data[[g_name]])))
  } else {
    group_levels <- NULL
  }

  # Create result object
  result <- list(
    results = results,
    variables = var_names,
    group = g_name,
    weights = w_name,
    weights_no_effect = weights_info$no_effect,
    group_levels = group_levels,
    is_grouped = is_grouped,
    groups = grp_vars,
    mu = mu,
    alternative = alternative,
    conf.level = conf.level,
    exact = exact,
    data = data[, unique(c(var_names, g_name, w_name, grp_vars)), drop = FALSE]
  )
  
  class(result) <- "mann_whitney"
  return(result)
}

# Helper: print a single variable block (rank means + test table)
#' @noRd
.print_mw_variable_block <- function(var_name, row_data, stats, weights, digits,
                                     show_ranks = TRUE, show_results = TRUE,
                                     show_effect_sizes = TRUE,
                                     grouped = FALSE) {
  print_line(sprintf("\n--- %s ---\n", var_name))
  cat("\n")

  # Skipped at computation time (warned there): no NA tables
  if (is.na(row_data$U)) {
    txt <- .np_not_computed(row_data, 1, grouped)
    print_line(sprintf("  %s%s.\n", toupper(substr(txt, 1, 1)), substring(txt, 2)))
    return(invisible(NULL))
  }

  # Print group rank means (gated by ranks toggle); mean ranks with 2
  # decimals and integer N, as SPSS prints them
  if (show_ranks && !is.null(stats) && !is.null(stats$group1)) {
    grp <- list(stats$group1, stats$group2)
    names_w <- max(nchar(vapply(grp, function(s) as.character(s$name), ""),
                         type = "width"))
    for (gs in grp) {
      print_line(sprintf("  %s  rank mean = %s, n = %s\n",
                  pad_utf8(paste0(gs$name, ":"), names_w + 1),
                  fmt_num(gs$rank_mean, 2), .np_count(gs$n)))
    }
    if (show_results) cat("\n")
  }

  # Build and print results table (gated by results toggle)
  if (show_results) {
    results_df <- data.frame(
      Test = "Mann-Whitney U",
      U = row_data$U,
      W = row_data$W,
      Z = row_data$Z,
      p = row_data$p_value,
      r = row_data$r_effect,
      stars = add_significance_stars(row_data$p_value),
      stringsAsFactors = FALSE
    )

    label <- if (!is.null(weights)) "Weighted Mann-Whitney U Test Results" else "Mann-Whitney U Test Results"
    print_line(sprintf("%s:\n", label))
    print_stat_table(results_df, digits = digits, indent = 0,
                     col_types = c(Z = "num", r = "num"),
                     col_labels = c(Test = "", p = "p value", r = "Effect r",
                                    stars = ""))
    .print_exact_p_lines(row_data, digits, mann_whitney = TRUE)
  }

  # Effect size detail (gated by effect_sizes toggle, only in summary output)
  if (show_effect_sizes && !show_results) {
    # Stand-alone effect size when results table is hidden
    r_val <- row_data$r_effect
    if (!is.na(r_val)) {
      print_line(sprintf("  Effect size: r = %s (%s)\n", fmt_num(r_val, digits),
                  .interpret_r_effect(r_val)))
    }
  }
}

# Internal: compact one-line summary for a single Mann-Whitney variable
#' @noRd
.print_mw_compact <- function(results, i, group_tag, weighted_tag, digits,
                              grouped = FALSE) {
  var_name <- results$Variable[i]
  U_val    <- results$U[i]
  Z_val    <- results$Z[i]
  p_val    <- as.numeric(results$p_value[i])
  r_val    <- results$r_effect[i]

  print_line(sprintf("Mann-Whitney U Test: %s%s%s\n", var_name, group_tag, weighted_tag))

  if (is.na(U_val)) {
    print_line(sprintf("  %s\n", .np_not_computed(results, i, grouped)))
    return(invisible(NULL))
  }

  stats <- results$group_stats[[i]]
  n_part <- if (!is.null(stats) && !is.null(stats$group1)) {
    sprintf(", N = %s", .np_count(stats$group1$n + stats$group2$n))
  } else ""
  r_part <- if (!is.na(r_val)) {
    sprintf(", r = %s (%s)", fmt_num(r_val, digits), .interpret_r_effect(r_val))
  } else ""

  # no thousands separator (the summary table and SPSS print 776732)
  u_txt <- if (!is.na(U_val) && abs(U_val - round(U_val)) < 1e-8) {
    fmt_int(U_val)
  } else {
    fmt_num(U_val, 1)
  }
  print_line(sprintf("  U = %s, Z = %s, %s%s%s\n",
              u_txt,
              fmt_num(Z_val, digits),
              format_p_stars(p_val, digits), r_part, n_part))
  # small samples: SPSS's exact p next to the asymptotic one
  p_ex <- if ("p_exact" %in% names(results)) as.numeric(results$p_exact[i]) else NA_real_
  if (!is.na(p_ex)) {
    print_line(sprintf("  Exact (small sample): %s\n", format_p_stars(p_ex, digits)))
  }
}

#' Print Mann-Whitney test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"mann_whitney"}.
#' Shows a one-line summary per variable with test statistic, p-value,
#' effect size, and sample size.
#'
#' For the full detailed output, use \code{summary()}.
#'
#' @param x An object of class \code{"mann_whitney"} returned by
#'   \code{\link{mann_whitney}}.
#' @param digits Number of decimal places to display. Default is \code{3}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- mann_whitney(survey_data, life_satisfaction, group = gender)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print mann_whitney
print.mann_whitney <- function(x, digits = 3, ...) {
  weighted_tag <- .weights_tag(x)
  group_tag <- if (!is.null(x$group)) paste0(" by ", x$group) else ""
  results <- x$results
  results$p_value <- as.numeric(results$p_value)

  if (isTRUE(x$is_grouped)) {
    group_vars <- .np_group_cols(x, .mw_result_cols)
    groups <- unique(results[group_vars])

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
        .print_mw_compact(group_results, j, group_tag, weighted_tag, digits,
                          grouped = TRUE)
      }
    }
  } else {
    for (i in seq_len(nrow(results))) {
      if (is.na(results$Variable[i])) next
      .print_mw_compact(results, i, group_tag, weighted_tag, digits)
    }
  }

  cat("Use summary() for detailed output.\n")
  invisible(x)
}

#' Summary method for Mann-Whitney test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including rank statistics per group, test results table with U, W, Z
#' statistics, and effect size interpretation.
#'
#' @param object A \code{mann_whitney} result object.
#' @param ranks Logical. Show rank statistics per group? (Default: TRUE)
#' @param results Logical. Show test results table? (Default: TRUE)
#' @param effect_sizes Logical. Show effect size output and interpretation?
#'   (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.mann_whitney} object.
#'
#' @examples
#' result <- mann_whitney(survey_data, life_satisfaction, group = gender)
#' summary(result)
#' summary(result, effect_sizes = FALSE)
#'
#' @seealso \code{\link{mann_whitney}} for the main analysis function.
#' @export
#' @method summary mann_whitney
summary.mann_whitney <- function(object, ranks = TRUE, results = TRUE,
                                 effect_sizes = TRUE, digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(ranks = ranks, results = results,
                      effect_sizes = effect_sizes),
    digits     = digits,
    class_name = "summary.mann_whitney"
  )
}

#' Print summary of Mann-Whitney test results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a Mann-Whitney U test, with
#' sections controlled by the boolean parameters passed to
#' \code{\link{summary.mann_whitney}}.  Sections include rank statistics,
#' test results, and effect sizes (rank-biserial correlation).
#'
#' @param x A \code{summary.mann_whitney} object created by
#'   \code{\link{summary.mann_whitney}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- mann_whitney(survey_data, life_satisfaction, group = gender)
#' summary(result)                        # all sections
#' summary(result, effect_sizes = FALSE)  # hide effect sizes
#'
#' @seealso \code{\link{mann_whitney}} for the main analysis,
#'   \code{\link{summary.mann_whitney}} for summary options.
#' @export
#' @method print summary.mann_whitney
print.summary.mann_whitney <- function(x, ...) {
  digits <- x$digits
  weights_name <- .weights_title(x)
  title <- get_standard_title("Mann-Whitney U Test", weights_name, "Results")
  print_header(title, newline_before = FALSE)

  # Ensure p-values are numeric
  x$results$p_value <- as.numeric(x$results$p_value)

  # Add significance stars
  x$results$sig <- sapply(x$results$p_value, add_significance_stars)

  # Resolve show toggles
  show_ranks        <- if (!is.null(x$show)) isTRUE(x$show$ranks) else TRUE
  show_results      <- if (!is.null(x$show)) isTRUE(x$show$results) else TRUE
  show_effect_sizes <- if (!is.null(x$show)) isTRUE(x$show$effect_sizes) else TRUE

  is_grouped_data <- isTRUE(x$is_grouped)

  # Print info about grouping variable if present
  if (!is.null(x$group)) {
    group_levels <- x$group_levels
    if (length(group_levels) >= 2) {
      cat("\n")
      test_info <- list(
        "Grouping variable" = x$group,
        "Groups compared" = sprintf("%s vs. %s",
                                    as.character(group_levels[1]),
                                    as.character(group_levels[2])),
        "Weights variable" = .weights_info(x)
      )
      print_info_section(test_info)
      # No confidence interval is computed for rank tests, so no
      # confidence level is shown; mu only when a shift was tested.
      print_test_parameters(list(
        alternative = x$alternative,
        mu = if (!is.null(x$mu) && x$mu != 0) x$mu
      ))
    }
  }

  if (is_grouped_data) {
    # Get unique groups
    group_vars <- .np_group_cols(x, .mw_result_cols)
    groups <- unique(x$results[group_vars])

    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      print_group_header(group_values)

      # Filter results for current group
      group_results <- x$results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      group_results <- group_results[!is.na(group_results$Variable), ]
      if (nrow(group_results) == 0) next

      for (j in seq_len(nrow(group_results))) {
        .print_mw_variable_block(
          var_name         = group_results$Variable[j],
          row_data         = group_results[j, ],
          stats            = group_results$group_stats[[j]],
          weights          = weights_name,
          digits           = digits,
          show_ranks       = show_ranks,
          show_results     = show_results,
          show_effect_sizes = show_effect_sizes,
          grouped          = TRUE
        )
      }
    }
  } else {
    valid_results <- x$results[!is.na(x$results$Variable), ]

    for (i in seq_len(nrow(valid_results))) {
      .print_mw_variable_block(
        var_name         = valid_results$Variable[i],
        row_data         = valid_results[i, ],
        stats            = valid_results$group_stats[[i]],
        weights          = weights_name,
        digits           = digits,
        show_ranks       = show_ranks,
        show_results     = show_results,
        show_effect_sizes = show_effect_sizes
      )
    }
  }

  # Weighted note (show when ranks or results are shown)
  if (show_ranks || show_results) {
    print_rounded_weights_note(x)
  }

  # Significance legend (show when results are shown)
  if (show_results) {
    print_significance_legend()
  }

  # Effect size interpretation footer (gated by effect_sizes toggle)
  if (show_effect_sizes) {
    .print_r_effect_legend()
  }

  invisible(x)
}

# Non-group columns of mann_whitney()$results
.mw_result_cols <- c("Variable", "U", "W", "Z", "p_value", "p_exact",
                     "p_exact_2sided", "p_exact_1sided", "p_point", "r_effect",
                     "rank_mean_diff", "group_stats")
