
#' Compare Three or More Related Measurements Without Assuming Normality
#'
#' @description
#' \code{friedman_test()} compares three or more related measurements from the
#' same subjects when your data isn't normally distributed. It's the non-parametric
#' alternative to repeated-measures ANOVA.
#'
#' Think of it as:
#' - Comparing ratings of multiple items by the same respondents
#' - Testing whether scores change across three or more time points
#' - A robust repeated-measures comparison that works with any data shape
#'
#' The test tells you:
#' - Whether at least one measurement is significantly different from the others
#' - Which measurements tend to be rated higher or lower (via mean ranks)
#' - The strength of the overall effect (Kendall's W)
#'
#' @param data Your survey data (a data frame or tibble) in wide format,
#'   with one row per subject and each measurement in a separate column
#' @param ... The measurement variables to compare (at least 3). You can list
#'   them individually or use helpers like \code{starts_with("trust_")}
#' @param weights Optional survey weights, rounded to whole numbers as in
#'   SPSS (see "Weighted analyses"). Give a column name (unquoted or as a
#'   string), an expression such as \code{sampling_weight * 2}, or a numeric
#'   vector with one weight per row.
#' @param conf.level Not used. Rank tests report no confidence interval (SPSS
#'   \code{NPAR TESTS} neither); kept for backward compatibility.
#'
#' @return Test results showing whether the measurements differ, including:
#' - Chi-Square statistic (\code{chi_squared}, the Friedman test statistic)
#' - Degrees of freedom (number of measurements minus 1)
#' - P-value (are measurements different?)
#' - Kendall's W (effect size: how strong is the overall pattern?)
#' - Mean rank for each measurement (which measurements are higher/lower?)
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: If p < 0.05, at least one measurement is significantly different
#' - p < 0.001: Very strong evidence of differences
#' - p < 0.01: Strong evidence of differences
#' - p < 0.05: Moderate evidence of differences
#' - p > 0.05: No significant differences found
#'
#' **Kendall's W** (Effect size: How consistent is the pattern?):
#' - < 0.1: Negligible agreement/effect
#' - 0.1 - 0.3: Weak agreement
#' - 0.3 - 0.5: Moderate agreement
#' - 0.5 or higher: Strong agreement
#'
#' **Mean Ranks**:
#' - Higher mean rank = measurement tends to have higher values
#' - Lower mean rank = measurement tends to have lower values
#' - Compare mean ranks to see which measurements stand out
#'
#' ## When to Use This
#'
#' Use the Friedman test when:
#' - You have 3 or more related measurements from the same subjects
#' - Your data is not normally distributed
#' - You have ordinal data (ratings, rankings)
#' - You want a robust alternative to repeated-measures ANOVA
#' - You're comparing multiple ratings by the same respondents
#'
#' ## Relationship to Other Tests
#'
#' - For 2 related measurements: Use \code{\link{wilcoxon_test}()} instead
#' - For normally distributed repeated measures: Use repeated-measures ANOVA
#' - For independent groups: Use \code{\link{kruskal_wallis}()} instead
#'
#' ## Weighted analyses
#'
#' As SPSS \code{NPAR TESTS} does, \code{friedman_test()} rounds each case
#' weight to a whole number and counts the case that many times. A weight
#' that rounds to 0 removes the case. Design weights close to 1 often all
#' round to 1; the result then equals the unweighted test, and a warning and
#' the output say so.
#'
#' @seealso
#' \code{\link[stats]{friedman.test}} for the base R Friedman test.
#'
#' \code{\link{wilcoxon_test}} for comparing two related measurements.
#'
#' \code{\link{kruskal_wallis}} for comparing independent groups.
#'
#' @references
#' Friedman, M. (1937). The use of ranks to avoid the assumption of normality
#' implicit in the analysis of variance. Journal of the American Statistical
#' Association, 32(200), 675-701.
#'
#' Kendall, M. G., & Babington Smith, B. (1939). The problem of m rankings.
#' The Annals of Mathematical Statistics, 10(3), 275-287.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#'
#' # Compare three trust items (rated by same respondents)
#' survey_data %>%
#'   friedman_test(trust_government, trust_media, trust_science)
#'
#' # Using tidyselect helpers
#' survey_data %>%
#'   friedman_test(starts_with("trust_"))
#'
#' # Weights: here the number of respondents per combination of answers
#' survey_data %>%
#'   count(trust_government, trust_media, trust_science) %>%
#'   friedman_test(trust_government, trust_media, trust_science, weights = n)
#'
#' # Grouped analysis (separate test per region)
#' survey_data %>%
#'   group_by(region) %>%
#'   friedman_test(trust_government, trust_media, trust_science)
#'
#' @family hypothesis_tests
#' @export
friedman_test <- function(data, ..., weights = NULL, conf.level = 0.95) {
  .check_required("data")
  .check_conf_level(conf.level)

  # Input validation
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }

  # Check if data is grouped
  is_grouped <- inherits(data, "grouped_df")
  grp_vars <- if (is_grouped) dplyr::group_vars(data) else NULL

  # Select variables using centralized helper
  vars <- .process_variables(data, ...)
  var_names <- names(vars)
  .np_check_rank_vars(data, var_names)

  # Friedman requires at least 3 related measurements
  if (length(var_names) < 3) {
    cli_abort(c(
      "Friedman test requires at least 3 related measurements.",
      "x" = "Found {length(var_names)} variable{?s}.",
      "i" = "For 2 measurements, use {.fn wilcoxon_test} instead."
    ))
  }

  # Case weights are rounded to whole numbers (SPSS NPAR TESTS)
  weights_info <- .process_rounded_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name
  w_col <- weights_info$column

  # Helper function to perform Friedman test
  perform_single_friedman <- function(data, var_names, weight_name = NULL) {
    # Build matrix of measurements (rows = subjects, cols = variables);
    # ordered factors enter with their level codes
    mat <- do.call(cbind, lapply(var_names, function(v) {
      as.numeric(.np_rank_values(data[[v]]))
    }))
    colnames(mat) <- var_names

    # Remove rows with any NA (listwise deletion, matching SPSS)
    if (!is.null(weight_name)) {
      # a case whose weight rounds to 0 does not exist for SPSS
      w <- data[[weight_name]]
      valid_rows <- complete.cases(mat) & !is.na(w) & w > 0
      w <- w[valid_rows]
    } else {
      valid_rows <- complete.cases(mat)
    }
    mat <- mat[valid_rows, , drop = FALSE]

    n <- if (is.null(weight_name)) nrow(mat) else sum(w)
    k <- ncol(mat)

    if (n < 2) {
      cli_abort("{n} complete case{?s}; the Friedman test needs at least 2")
    }
    # Every case with the same value on all variables: all ranks are tied,
    # the tie correction is 0 and the statistic 0/0 (friedman.test() gave
    # NaN without a word)
    if (all(apply(mat, 1, function(r) all(r == r[1])))) {
      cli_abort("every case has the same value on all variables, so all ranks are tied and the test statistic is undefined")
    }

    if (is.null(weight_name)) {
      # ----------------------------------------------------------------
      # Unweighted Friedman Test
      # ----------------------------------------------------------------

      # Use stats::friedman.test with matrix input
      fr_result <- friedman.test(mat)

      chi_sq <- fr_result$statistic[[1]]
      df <- fr_result$parameter[[1]]
      p_value <- fr_result$p.value

      # Compute mean ranks per variable (rank within each subject)
      rank_mat <- t(apply(mat, 1, rank))
      mean_ranks <- colMeans(rank_mat)

    } else {
      # ----------------------------------------------------------------
      # Weighted Friedman Test
      # ----------------------------------------------------------------
      # Weights are whole numbers (rounded case weights): each case counts
      # w times, so the result equals friedman.test() on the replicated
      # cases.

      # Rank within each subject (row)
      rank_mat <- t(apply(mat, 1, rank))

      # Weighted mean ranks
      mean_ranks <- colSums(w * rank_mat) / n

      # Weighted Friedman chi-squared with tie correction
      # (matches stats::friedman.test handling of ties within subjects)
      expected_rank <- (k + 1) / 2
      chi_sq_raw <- (12 * n) / (k * (k + 1)) *
        sum((mean_ranks - expected_rank)^2)

      # Tie correction: sum over subjects of sum_g(t_g^3 - t_g) where t_g
      # is the tied-rank group size within each subject's k measurements.
      ties_per_subject <- apply(rank_mat, 1, function(r) {
        tab <- table(r)
        sum(tab^3 - tab)
      })
      tie_term <- sum(w * ties_per_subject)
      tie_corr <- 1 - tie_term / (n * (k^3 - k))
      chi_sq <- chi_sq_raw / tie_corr

      df <- k - 1
      p_value <- pchisq(chi_sq, df = df, lower.tail = FALSE)
    }

    # Effect size: Kendall's W = Chi^2 / (N * (k - 1))
    kendall_w <- chi_sq / (n * (k - 1))

    # Build mean_ranks as named list
    mean_ranks_list <- as.list(round(mean_ranks, 4))
    names(mean_ranks_list) <- var_names

    return(list(
      chi_sq = chi_sq,
      df = df,
      p_value = p_value,
      kendall_w = kendall_w,
      n = n,
      k = k,
      mean_ranks = mean_ranks_list
    ))
  }

  # Main computation function
  compute_results <- function(data, key = NULL) {
    tryCatch({
      result <- perform_single_friedman(data, var_names, w_col)

      tibble(
        chi_squared = result$chi_sq,
        df = result$df,
        p_value = result$p_value,
        kendall_w = result$kendall_w,
        n = result$n,
        k = result$k,
        mean_ranks = list(result$mean_ranks),
        reason = NA_character_
      )
    }, error = function(e) {
      where <- .np_where(key)
      reason <- .np_error_reason(e)
      cli_warn(c(
        "Friedman test not computed{where}.",
        "x" = "{reason}."
      ))
      tibble(
        chi_squared = NA_real_,
        df = NA_real_,
        p_value = NA_real_,
        kendall_w = NA_real_,
        n = NA_real_,
        k = NA_real_,
        mean_ranks = list(NULL),
        reason = reason
      )
    })
  }

  # Execute computation (with or without group_by)
  if (is_grouped) {
    results <- data %>%
      group_modify(~ compute_results(.x, .y))
  } else {
    results <- compute_results(data)
  }

  # Create result object
  result <- list(
    results = results,
    variables = var_names,
    weights = w_name,
    weights_no_effect = weights_info$no_effect,
    is_grouped = is_grouped,
    groups = grp_vars,
    conf.level = conf.level,
    data = data[, unique(c(var_names, w_name, grp_vars)), drop = FALSE]
  )

  class(result) <- "friedman_test"
  return(result)
}

# Helper: print the rank table and test statistics for a Friedman test
#' @noRd
.print_friedman_block <- function(row_data, var_names, weights, digits,
                                  show_ranks = TRUE, show_results = TRUE,
                                  grouped = FALSE) {
  if (is.na(row_data$chi_squared)) {
    txt <- .np_not_computed(row_data, 1, grouped)
    print_line(sprintf("\n  %s%s.\n", toupper(substr(txt, 1, 1)), substring(txt, 2)))
    return(invisible(NULL))
  }

  # Print rank table (gated by ranks toggle): mean ranks with 2 decimals
  if (show_ranks) {
    cat("\n  Ranks:\n")
    mean_ranks <- row_data$mean_ranks[[1]]
    rank_df <- data.frame(
      Variable = var_names,
      mean_rank = vapply(var_names, function(v) as.numeric(mean_ranks[[v]]),
                         numeric(1)),
      stringsAsFactors = FALSE,
      row.names = NULL
    )
    print_stat_table(rank_df, digits = 2, indent = 2,
                     col_types = c(mean_rank = "num"),
                     col_labels = c(mean_rank = "Mean Rank"))
  }

  # Print test statistics table (gated by results toggle)
  if (show_results) {
    test_df <- data.frame(
      N = .np_count(row_data$n),
      chi = row_data$chi_squared,
      df = row_data$df,
      p = row_data$p_value,
      W = row_data$kendall_w,
      stars = add_significance_stars(row_data$p_value),
      stringsAsFactors = FALSE
    )
    label <- if (!is.null(weights)) "Weighted Test Statistics:" else "Test Statistics:"
    print_line(sprintf("\n  %s\n", label))
    print_stat_table(test_df, digits = digits, indent = 2,
                     col_types = c(N = "char", chi = "num", df = "int",
                                   W = "num"), left = 0L,
                     col_labels = c(chi = "Chi-Square", p = "p value",
                                    W = "Kendall's W", stars = ""))
  }
}

# Internal: compact one-line summary for a single Friedman test row
#' @noRd
.print_friedman_compact <- function(results, i, var_label, weighted_tag, digits,
                                    grouped = FALSE) {
  print_line(sprintf("Friedman Test: %s%s\n", var_label, weighted_tag))
  if (is.na(results$chi_squared[i])) {
    print_line(sprintf("  %s\n", .np_not_computed(results, i, grouped)))
    return(invisible(NULL))
  }
  print_line(sprintf("  chi2(%s) = %s, %s, Kendall's W = %s (%s), N = %s\n",
              formatC(as.integer(results$df[i]), format = "d"),
              fmt_num(results$chi_squared[i], digits),
              format_p_stars(results$p_value[i], digits),
              fmt_num(results$kendall_w[i], digits),
              .interpret_kendall_w(results$kendall_w[i]),
              .np_count(results$n[i])))
}

#' Print Friedman test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"friedman_test"}.
#' Shows a one-line summary with the chi-square statistic, p-value,
#' Kendall's W, and sample size.
#'
#' For the full detailed output (rank tables, test statistics), use
#' \code{summary()}.
#'
#' @param x A friedman_test object
#' @param digits Number of decimal places to display (default: 3)
#' @param ... Additional arguments (not used)
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print friedman_test
print.friedman_test <- function(x, digits = 3, ...) {
  weighted_tag <- .weights_tag(x)
  var_label <- paste(x$variables, collapse = ", ")
  results <- x$results
  results$p_value <- as.numeric(results$p_value)

  if (isTRUE(x$is_grouped)) {
    group_vars <- .np_group_cols(x, .fr_result_cols)
    groups <- unique(results[group_vars])

    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      group_label <- .format_group_label(group_values)
      print_line(sprintf("[%s]\n", group_label))

      group_results <- results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      if (nrow(group_results) == 0) next
      .print_friedman_compact(group_results, 1, var_label, weighted_tag, digits,
                              grouped = TRUE)
    }
  } else {
    .print_friedman_compact(results, 1, var_label, weighted_tag, digits)
  }

  cat("Use summary() for detailed output.\n")
  invisible(x)
}

#' Summary method for Friedman test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including the mean rank table per measurement and the test statistics
#' table with chi-square, p-value, and Kendall's W.
#'
#' @param object A \code{friedman_test} result object.
#' @param ranks Logical. Show the mean rank table? (Default: TRUE)
#' @param results Logical. Show test statistics table? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.friedman_test} object.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science)
#' summary(result)
#' summary(result, ranks = FALSE)
#'
#' @seealso \code{\link{friedman_test}} for the main analysis function.
#' @export
#' @method summary friedman_test
summary.friedman_test <- function(object, ranks = TRUE, results = TRUE,
                                  digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(ranks = ranks, results = results),
    digits     = digits,
    class_name = "summary.friedman_test"
  )
}

#' Print summary of Friedman test results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a Friedman test, with
#' sections controlled by the boolean parameters passed to
#' \code{\link{summary.friedman_test}}.  Sections include the mean rank
#' table and the test statistics table with effect size interpretation.
#'
#' @param x A \code{summary.friedman_test} object created by
#'   \code{\link{summary.friedman_test}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science)
#' summary(result)                # all sections
#' summary(result, ranks = FALSE) # hide rank table
#'
#' @seealso \code{\link{friedman_test}} for the main analysis,
#'   \code{\link{summary.friedman_test}} for summary options.
#' @export
#' @method print summary.friedman_test
print.summary.friedman_test <- function(x, ...) {
  digits <- x$digits

  # Determine test type using standardized helper
  weights_name <- .weights_title(x)
  test_type <- get_standard_title("Friedman Test", weights_name, "Results")
  print_header(test_type, newline_before = FALSE)

  # Ensure p-values are numeric
  x$results$p_value <- as.numeric(x$results$p_value)

  # Add significance stars
  x$results$sig <- sapply(x$results$p_value, add_significance_stars)

  # Resolve show toggles
  show_ranks   <- isTRUE(x$show$ranks)
  show_results <- isTRUE(x$show$results)

  is_grouped_data <- isTRUE(x$is_grouped)

  # Print info section
  cat("\n")
  test_info <- list(
    "Variables" = .info_list("Variables", x$variables),
    "Number of conditions" = length(x$variables),
    "Weights variable" = .weights_info(x)
  )
  print_info_section(test_info)

  if (is_grouped_data) {
    # Get unique groups
    group_vars <- .np_group_cols(x, .fr_result_cols)
    groups <- unique(x$results[group_vars])

    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      print_group_header(group_values)

      # Filter results for current group
      group_results <- x$results
      for (g in names(group_values)) {
        group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
      }
      if (nrow(group_results) == 0) next

      .print_friedman_block(
        row_data = group_results[1, ],
        var_names = x$variables,
        weights = weights_name,
        digits = digits,
        show_ranks = show_ranks,
        show_results = show_results,
        grouped = TRUE
      )
    }
  } else {
    .print_friedman_block(
      row_data = x$results[1, ],
      var_names = x$variables,
      weights = weights_name,
      digits = digits,
      show_ranks = show_ranks,
      show_results = show_results
    )
  }

  if (show_ranks || show_results) {
    print_rounded_weights_note(x)
  }

  if (show_results) {
    print_significance_legend()

    cat("\nEffect Size Interpretation (Kendall's W):\n")
    cat("- Negligible: < 0.1\n")
    cat("- Weak agreement: 0.1 - 0.3\n")
    cat("- Moderate agreement: 0.3 - 0.5\n")
    cat("- Strong agreement: >= 0.5\n")
  }

  invisible(x)
}

# Non-group columns of friedman_test()$results
.fr_result_cols <- c("chi_squared", "df", "p_value", "kendall_w", "n", "k",
                     "mean_ranks")
