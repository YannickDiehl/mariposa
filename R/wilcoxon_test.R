
#' Compare Two Related Measurements Without Assuming Normality
#'
#' @description
#' \code{wilcoxon_test()} compares two paired measurements from the same
#' subjects when your data isn't normally distributed. It's the non-parametric
#' alternative to the paired t-test.
#'
#' Think of it as:
#' - A way to test whether scores changed between two time points
#' - Comparing ratings of two items from the same respondents
#' - A robust paired comparison that works with any data shape
#'
#' The test tells you:
#' - Whether scores are significantly different between the two measurements
#' - How many subjects increased, decreased, or stayed the same
#' - The strength of the effect (effect size r)
#'
#' @param data Your survey data (a data frame or tibble) in wide format,
#'   with one row per subject and the two measurements in separate columns
#' @param x The first measurement variable (e.g., pre-test, trust in government)
#' @param y The second measurement variable (e.g., post-test, trust in media).
#'   The difference is computed as \code{y - x}
#' @param weights Optional survey weights, rounded to whole numbers as in
#'   SPSS (see "Weighted analyses"). Give a column name (unquoted or as a
#'   string), an expression such as \code{sampling_weight * 2}, or a numeric
#'   vector with one weight per row.
#' @param conf.level Not used. Rank tests report no confidence interval (SPSS
#'   \code{NPAR TESTS} neither); kept for backward compatibility.
#' @param exact Also compute the exact test (SPSS \code{/METHOD=EXACT})?
#'   Adds \code{p_exact_2sided}, \code{p_exact_1sided} and \code{p_point}
#'   (Default: FALSE). See "Exact p-values".
#'
#' @return Test results showing whether the two measurements differ, including:
#' - Z statistic (standardized test statistic, normal approximation)
#' - P-value (is there a significant difference?)
#' - With \code{exact = TRUE}: \code{p_exact_2sided}, \code{p_exact_1sided}
#'   and \code{p_point} (point probability)
#' - Effect size r (how strong is the difference?)
#' - Rank statistics (negative ranks, positive ranks, ties)
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: If p < 0.05, the two measurements are significantly different
#' - p < 0.001: Very strong evidence of a difference
#' - p < 0.01: Strong evidence of a difference
#' - p < 0.05: Moderate evidence of a difference
#' - p > 0.05: No significant difference found
#'
#' **Effect Size r** (How strong is the difference?):
#' - < 0.1: Negligible effect
#' - 0.1 - 0.3: Small effect
#' - 0.3 - 0.5: Medium effect
#' - 0.5 or higher: Large effect
#'
#' **Rank Categories**:
#' - Negative Ranks: subjects where y < x (decreased)
#' - Positive Ranks: subjects where y > x (increased)
#' - Ties: subjects where y = x (no change)
#'
#' **Z**: as in SPSS, computed from the smaller of the two rank sums, so it
#' is never positive; \code{z_based_on} ("negative ranks" or "positive
#' ranks") names that sum, like SPSS's footnote. "Based on negative ranks"
#' means that increases (y > x) dominate.
#'
#' ## Exact p-values
#'
#' The p-value in \code{p_value} uses the normal approximation, as SPSS's
#' "Asymp. Sig.". \code{exact = TRUE} adds the exact test of SPSS
#' \code{/METHOD=EXACT}: under the null hypothesis each nonzero difference
#' is positive or negative with probability 1/2, which gives the exact
#' distribution of the sum of positive ranks. Tied differences keep their
#' midranks, so the p-values are exact also with ties; zero differences
#' are left out, as in the asymptotic test. As in SPSS, the two-sided
#' p-value is the probability of a rank sum at least as far from its
#' expected value as the observed one, the one-sided p-value the
#' probability in the direction of the observed sum and the point
#' probability that of the observed sum itself. For large samples the
#' computation is skipped with a warning; the asymptotic p-value is then
#' accurate.
#'
#' ## When to Use This
#'
#' Use Wilcoxon signed-rank test when:
#' - Comparing two related measurements from the same subjects
#' - Your data is not normally distributed
#' - You have ordinal data (ratings, rankings)
#' - Sample size is small
#' - You want a robust alternative to the paired t-test
#'
#' ## Relationship to Other Tests
#'
#' - For normally distributed paired data: Use paired t-test instead
#' - For independent groups: Use \code{\link{mann_whitney}()} instead
#' - For 3+ related measurements: Use \code{friedman_test()} instead
#'
#' ## Weighted analyses
#'
#' As SPSS \code{NPAR TESTS} does, \code{wilcoxon_test()} rounds each case
#' weight to a whole number and counts the case that many times. A weight
#' that rounds to 0 removes the case. Design weights close to 1 often all
#' round to 1; the result then equals the unweighted test, and a warning and
#' the output say so.
#'
#' @seealso
#' \code{\link[stats]{wilcox.test}} for the base R Wilcoxon test.
#'
#' \code{\link{mann_whitney}} for comparing two independent groups.
#'
#' @references
#' Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics
#' Bulletin, 1(6), 80-83.
#'
#' Fritz, C. O., Morris, P. E., & Richler, J. J. (2012). Effect size estimates:
#' current use, calculations, and interpretation. Journal of Experimental
#' Psychology: General, 141(1), 2.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#'
#' # Compare trust in government vs trust in media
#' survey_data %>%
#'   wilcoxon_test(x = trust_government, y = trust_media)
#'
#' # Weights: here the number of respondents per combination of answers
#' survey_data %>%
#'   count(trust_government, trust_media) %>%
#'   wilcoxon_test(x = trust_government, y = trust_media, weights = n)
#'
#' # Grouped analysis (separate test per region)
#' survey_data %>%
#'   group_by(region) %>%
#'   wilcoxon_test(x = trust_government, y = trust_media)
#'
#' @family hypothesis_tests
#' @export
wilcoxon_test <- function(data, x, y, weights = NULL, conf.level = 0.95,
                          exact = FALSE) {
  .check_required("data")
  .check_conf_level(conf.level)
  .reject_partial_args()
  if (!is.logical(exact) || length(exact) != 1 || is.na(exact)) {
    cli_abort("{.arg exact} must be {.code TRUE} or {.code FALSE}.")
  }

  # Input validation
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }

  # Check if data is grouped
  is_grouped <- inherits(data, "grouped_df")
  grp_vars <- if (is_grouped) dplyr::group_vars(data) else NULL

  # Process x and y variables
  if (missing(x) || missing(y)) {
    cli_abort("Both {.arg x} and {.arg y} are required for the Wilcoxon signed-rank test.")
  }

  x_quo <- enquo(x)
  y_quo <- enquo(y)

  # One variable each: a selection of several used to run silently with the
  # first one only
  x_name <- .select_vars(data, x_quo, "x")
  y_name <- .select_vars(data, y_quo, "y")
  .np_check_rank_vars(data, c(x_name, y_name))
  if (is.ordered(data[[x_name]]) && is.ordered(data[[y_name]]) &&
      !identical(levels(data[[x_name]]), levels(data[[y_name]]))) {
    cli_abort(c(
      "{.var {x_name}} and {.var {y_name}} are ordered factors with different levels.",
      "i" = "Paired differences need the same scale; give both the same levels."
    ))
  }

  # Case weights are rounded to whole numbers (SPSS NPAR TESTS)
  weights_info <- .process_rounded_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name
  w_col <- weights_info$column

  # Helper function to perform Wilcoxon signed-rank test for a single pair
  perform_single_wilcoxon <- function(data, x_name, y_name, weight_name = NULL) {
    # ordered factors are compared by their level codes
    x_vals <- .np_rank_values(data[[x_name]])
    y_vals <- .np_rank_values(data[[y_name]])

    # Remove NA values (pairwise deletion)
    valid_indices <- !is.na(x_vals) & !is.na(y_vals)
    if (!is.null(weight_name)) {
      # a case whose weight rounds to 0 does not exist for SPSS
      w <- data[[weight_name]]
      valid_indices <- valid_indices & !is.na(w) & w > 0
      w <- w[valid_indices]
    }
    x_vals <- x_vals[valid_indices]
    y_vals <- y_vals[valid_indices]

    # Compute differences (y - x, matching SPSS convention)
    d <- y_vals - x_vals

    # Separate into ranks categories
    neg_idx <- d < 0   # y < x (decreased)
    pos_idx <- d > 0   # y > x (increased)
    tie_idx <- d == 0  # y == x (no change)

    n_neg <- sum(neg_idx)
    n_pos <- sum(pos_idx)
    n_ties <- sum(tie_idx)
    n_total <- length(d)

    if (n_total == 0) {
      cli_abort("no valid pairs of {.var {x_name}} and {.var {y_name}}")
    }

    # Remove ties for rank computation
    d_no_ties <- d[!tie_idx]
    n_ranked <- length(d_no_ties)

    if (n_ranked == 0) {
      # Every pair tied (e.g. identical variables): no evidence of a
      # difference. SPSS reports Z = 0 and p = 1 with empty rank rows.
      if (!is.null(weight_name)) {
        n_ties <- sum(w)
        n_total <- n_ties
      }
      return(list(
        Z = 0, p_value = 1, r_effect = 0, z_based_on = NA_character_,
        n_neg = 0, n_pos = 0, n_ties = n_ties, n_total = n_total,
        mean_rank_neg = 0, mean_rank_pos = 0,
        sum_rank_neg = 0, sum_rank_pos = 0,
        V = 0,
        exact_p = list(p_2sided = 1, p_1sided = 1, p_point = 1)
      ))
    }

    if (is.null(weight_name)) {
      # ------------------------------------------------------------------
      # Unweighted Wilcoxon Signed-Rank Test
      # ------------------------------------------------------------------

      # Rank absolute differences
      abs_d <- abs(d_no_ties)
      # Midranks over the same tie groups as the tie correction and the
      # exact distribution (equal to 15 significant digits = tied)
      ranks <- .weighted_midranks(abs_d, rep(1, length(abs_d)))

      # Assign ranks to positive and negative groups
      pos_in_ranked <- d_no_ties > 0
      neg_in_ranked <- d_no_ties < 0

      sum_rank_pos <- sum(ranks[pos_in_ranked])
      sum_rank_neg <- sum(ranks[neg_in_ranked])

      # SPSS prints .00 for an empty rank category
      mean_rank_pos <- if (n_pos > 0) sum_rank_pos / n_pos else 0
      mean_rank_neg <- if (n_neg > 0) sum_rank_neg / n_neg else 0

      V <- sum_rank_pos  # V = W+ (sum of positive ranks)

      # Z statistic (normal approximation with tie correction)
      # E(W+) = N*(N+1)/4
      # Var(W+) = N*(N+1)*(2N+1)/24 - tie_correction/48
      N <- n_ranked
      E_V <- N * (N + 1) / 4

      # Tie correction for variance
      tie_groups <- table(abs_d)
      tie_correction <- sum(tie_groups^3 - tie_groups)
      Var_V <- N * (N + 1) * (2 * N + 1) / 24 - tie_correction / 48

      if (Var_V > 0) {
        Z <- (V - E_V) / sqrt(Var_V)
      } else {
        Z <- 0
      }

      p_value <- 2 * pnorm(abs(Z), lower.tail = FALSE)

    } else {
      # ------------------------------------------------------------------
      # Weighted Wilcoxon Signed-Rank Test
      # ------------------------------------------------------------------
      # Weights are whole numbers (rounded case weights): each case counts
      # w times, which reproduces the test on the replicated cases.

      w_no_ties <- w[!tie_idx]

      # Shared core: frequency-expansion mid-ranks, V, E(V), tie-corrected
      # variance, Z and two-sided p (see .weighted_signed_rank_z in
      # helpers.R; also used by pairwise_wilcoxon so the math cannot drift)
      core <- .weighted_signed_rank_z(d_no_ties, w_no_ties)
      rankhat <- core$rankhat
      V <- core$V
      Z <- core$Z
      p_value <- core$p_value

      # Display statistics: weighted rank sums/means per sign group
      pos_in_ranked <- d_no_ties > 0
      neg_in_ranked <- d_no_ties < 0
      sum_rank_pos <- sum(w_no_ties[pos_in_ranked] * rankhat[pos_in_ranked])
      sum_rank_neg <- sum(w_no_ties[neg_in_ranked] * rankhat[neg_in_ranked])

      n_pos_w <- sum(w[pos_idx])
      n_neg_w <- sum(w[neg_idx])
      n_ties_w <- sum(w[tie_idx])

      mean_rank_pos <- if (n_pos_w > 0) sum_rank_pos / n_pos_w else 0
      mean_rank_neg <- if (n_neg_w > 0) sum_rank_neg / n_neg_w else 0

      n_neg <- n_neg_w
      n_pos <- n_pos_w
      n_ties <- n_ties_w
      n_total <- sum(w)
      n_ranked <- core$N_pop
    }

    # SPSS computes Z from the smaller rank sum, so Z <= 0, and names that
    # sum in a footnote ("Based on negative ranks")
    z_based_on <- if (sum_rank_neg <= sum_rank_pos) "negative ranks" else "positive ranks"
    Z <- -abs(Z)

    # Effect size: r = Z / sqrt(N)
    r_effect <- abs(Z) / sqrt(n_ranked)

    # Exact test (SPSS /METHOD=EXACT): every nonzero difference positive or
    # negative with probability 1/2; distribution of the sum of positive
    # (mid)ranks, exact also with tied differences. Zero differences are
    # left out, as in the asymptotic test.
    exact_p <- NULL
    if (exact) {
      w_nz <- if (is.null(weight_name)) rep(1, length(d_no_ties)) else w[!tie_idx]
      t_j <- as.numeric(tapply(w_nz, factor(abs(d_no_ties)), sum))
      r2_j <- 2 * (cumsum(t_j) - t_j) + t_j + 1     # doubled midranks
      dist <- .exact_rank_dist(r2_j, t_j, type = "signed")
      if (is.null(dist)) {
        .warn_exact_too_large("Wilcoxon signed-rank test",
                              paste(y_name, "-", x_name), sum(w_nz))
        exact_p <- list(p_2sided = NA_real_, p_1sided = NA_real_, p_point = NA_real_)
      } else {
        exact_p <- .exact_p_values(dist, 2 * sum_rank_pos)
      }
    }

    return(list(
      Z = Z,
      p_value = p_value,
      r_effect = r_effect,
      z_based_on = z_based_on,
      n_neg = n_neg,
      n_pos = n_pos,
      n_ties = n_ties,
      n_total = n_total,
      mean_rank_neg = mean_rank_neg,
      mean_rank_pos = mean_rank_pos,
      sum_rank_neg = sum_rank_neg,
      sum_rank_pos = sum_rank_pos,
      V = V,
      exact_p = exact_p
    ))
  }

  # Main computation function
  compute_results <- function(data, key = NULL) {
    tryCatch({
      result <- perform_single_wilcoxon(data, x_name, y_name, w_col)

      row <- tibble(
        pair = paste(y_name, "-", x_name),
        Z = result$Z,
        p_value = result$p_value,
        r_effect = result$r_effect,
        z_based_on = result$z_based_on,
        n_neg = result$n_neg,
        n_pos = result$n_pos,
        n_ties = result$n_ties,
        n_total = result$n_total,
        mean_rank_neg = result$mean_rank_neg,
        mean_rank_pos = result$mean_rank_pos,
        sum_rank_neg = result$sum_rank_neg,
        sum_rank_pos = result$sum_rank_pos,
        V = result$V,
        reason = NA_character_
      )
      if (exact) {
        row$p_exact_2sided <- result$exact_p$p_2sided
        row$p_exact_1sided <- result$exact_p$p_1sided
        row$p_point <- result$exact_p$p_point
      }
      row
    }, error = function(e) {
      where <- .np_where(key)
      reason <- .np_error_reason(e)
      cli_warn(c(
        "Wilcoxon signed-rank test not computed for {.var {y_name}} - {.var {x_name}}{where}.",
        "x" = "{reason}."
      ))
      row <- tibble(
        pair = paste(y_name, "-", x_name),
        Z = NA_real_, p_value = NA_real_, r_effect = NA_real_,
        z_based_on = NA_character_,
        n_neg = NA_real_, n_pos = NA_real_,
        n_ties = NA_real_, n_total = NA_real_,
        mean_rank_neg = NA_real_, mean_rank_pos = NA_real_,
        sum_rank_neg = NA_real_, sum_rank_pos = NA_real_,
        V = NA_real_,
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
    x_name = x_name,
    y_name = y_name,
    weights = w_name,
    weights_no_effect = weights_info$no_effect,
    is_grouped = is_grouped,
    groups = grp_vars,
    conf.level = conf.level,
    exact = exact
  )

  class(result) <- "wilcoxon_test"
  return(result)
}

# Helper: print the rank table and test statistics for one comparison
#' @noRd
.print_wt_block <- function(row_data, x_name, y_name, weights, digits,
                            show_ranks = TRUE, show_results = TRUE,
                            grouped = FALSE) {
  print_header(paste(y_name, "-", x_name))

  if (is.na(row_data$Z)) {
    txt <- .np_not_computed(row_data, 1, grouped)
    print_line(sprintf("  %s%s.\n", toupper(substr(txt, 1, 1)), substring(txt, 2)))
    return(invisible(NULL))
  }

  # Rank table (gated by ranks toggle): SPSS layout, empty cells blank
  if (show_ranks) {
    cat("  Ranks:\n")
    rank_df <- data.frame(
      Ranks = c("Negative Ranks (a)", "Positive Ranks (b)", "Ties (c)",
                "Total"),
      N = .np_count(c(row_data$n_neg, row_data$n_pos, row_data$n_ties,
                      row_data$n_total)),
      mean_rank = c(row_data$mean_rank_neg, row_data$mean_rank_pos, NA, NA),
      sum_rank = c(row_data$sum_rank_neg, row_data$sum_rank_pos, NA, NA),
      stringsAsFactors = FALSE
    )
    print_stat_table(rank_df, digits = 2, indent = 2,
                     col_types = c(N = "char", mean_rank = "num",
                                   sum_rank = "num"),
                     col_labels = c(Ranks = "", mean_rank = "Mean Rank",
                                    sum_rank = "Sum of Ranks"))
    cat("\n")

    # Direction note
    print_line(sprintf("  (a) %s < %s\n", y_name, x_name))
    print_line(sprintf("  (b) %s > %s\n", y_name, x_name))
    print_line(sprintf("  (c) %s = %s\n", y_name, x_name))
    if (show_results) cat("\n")
  }

  # Test statistics table (gated by results toggle)
  if (show_results) {
    test_df <- data.frame(
      Z = row_data$Z,
      p = row_data$p_value,
      r = row_data$r_effect,
      stars = add_significance_stars(row_data$p_value),
      stringsAsFactors = FALSE
    )
    label <- if (!is.null(weights)) "Weighted Test Statistics:" else "Test Statistics:"
    print_line(sprintf("  %s\n", label))
    print_stat_table(test_df, digits = digits, indent = 2,
                     col_types = c(Z = "num", r = "num"),
                     col_labels = c(p = "p value", r = "Effect r", stars = ""))
    based_on <- row_data[["z_based_on"]]
    if (!is.null(based_on) && !is.na(based_on)) {
      print_line(sprintf("  Z is based on %s (the smaller rank sum), as in SPSS.\n", based_on))
    }
    .print_exact_p_lines(row_data, digits)
  }
}

# Internal: compact one-line summary for a single Wilcoxon comparison
#' @noRd
.print_wt_compact <- function(results, i, pair_label, weighted_tag, digits,
                              grouped = FALSE) {
  Z_val <- results$Z[i]
  p_val <- as.numeric(results$p_value[i])
  r_val <- results$r_effect[i]

  print_line(sprintf("Wilcoxon Signed-Rank Test: %s%s\n", pair_label, weighted_tag))
  if (is.na(Z_val)) {
    print_line(sprintf("  %s\n", .np_not_computed(results, i, grouped)))
    return(invisible(NULL))
  }

  print_line(sprintf("  Z = %s, %s, r = %s (%s), N = %s\n",
              fmt_num(Z_val, digits),
              format_p_stars(p_val, digits),
              fmt_num(r_val, digits), .interpret_r_effect(r_val),
              .np_count(results$n_total[i])))
}

#' Print Wilcoxon signed-rank test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"wilcoxon_test"}.
#' Shows a one-line summary per comparison with the Z statistic, p-value,
#' effect size r, and sample size.
#'
#' For the full detailed output (rank tables, test statistics), use
#' \code{summary()}.
#'
#' @param x A wilcoxon_test object
#' @param digits Number of decimal places to display (default: 3)
#' @param ... Additional arguments (not used)
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- wilcoxon_test(survey_data, x = trust_government, y = trust_media)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print wilcoxon_test
print.wilcoxon_test <- function(x, digits = 3, ...) {
  weighted_tag <- .weights_tag(x)
  pair_label <- paste(x$y_name, "-", x$x_name)
  results <- x$results
  results$p_value <- as.numeric(results$p_value)

  if (isTRUE(x$is_grouped)) {
    group_vars <- .np_group_cols(x, .wt_result_cols)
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
      .print_wt_compact(group_results, 1, pair_label, weighted_tag, digits,
                        grouped = TRUE)
    }
  } else {
    .print_wt_compact(results, 1, pair_label, weighted_tag, digits)
  }

  cat("Use summary() for detailed output.\n")
  invisible(x)
}

#' Summary method for Wilcoxon signed-rank test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including the rank table (negative/positive ranks, ties) and the test
#' statistics table with Z, p-value, and effect size r.
#'
#' @param object A \code{wilcoxon_test} result object.
#' @param ranks Logical. Show the rank table? (Default: TRUE)
#' @param results Logical. Show test statistics table? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.wilcoxon_test} object.
#'
#' @examples
#' result <- wilcoxon_test(survey_data, x = trust_government, y = trust_media)
#' summary(result)
#' summary(result, ranks = FALSE)
#'
#' @seealso \code{\link{wilcoxon_test}} for the main analysis function.
#' @export
#' @method summary wilcoxon_test
summary.wilcoxon_test <- function(object, ranks = TRUE, results = TRUE,
                                  digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(ranks = ranks, results = results),
    digits     = digits,
    class_name = "summary.wilcoxon_test"
  )
}

#' Print summary of Wilcoxon signed-rank test results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a Wilcoxon signed-rank test,
#' with sections controlled by the boolean parameters passed to
#' \code{\link{summary.wilcoxon_test}}.  Sections include the rank table
#' and the test statistics table with effect size interpretation.
#'
#' @param x A \code{summary.wilcoxon_test} object created by
#'   \code{\link{summary.wilcoxon_test}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- wilcoxon_test(survey_data, x = trust_government, y = trust_media)
#' summary(result)                # all sections
#' summary(result, ranks = FALSE) # hide rank table
#'
#' @seealso \code{\link{wilcoxon_test}} for the main analysis,
#'   \code{\link{summary.wilcoxon_test}} for summary options.
#' @export
#' @method print summary.wilcoxon_test
print.summary.wilcoxon_test <- function(x, ...) {
  digits <- x$digits

  # Determine test type using standardized helper
  weights_name <- .weights_title(x)
  test_type <- get_standard_title("Wilcoxon Signed-Rank Test", weights_name, "Results")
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
    "Pair" = paste(x$y_name, "vs", x$x_name),
    "Weights variable" = .weights_info(x)
  )
  print_info_section(test_info)

  if (is_grouped_data) {
    group_vars <- .np_group_cols(x, .wt_result_cols)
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

      .print_wt_block(
        row_data = group_results[1, ],
        x_name = x$x_name,
        y_name = x$y_name,
        weights = weights_name,
        digits = digits,
        show_ranks = show_ranks,
        show_results = show_results,
        grouped = TRUE
      )
    }
  } else {
    .print_wt_block(
      row_data = x$results[1, ],
      x_name = x$x_name,
      y_name = x$y_name,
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

    .print_r_effect_legend()
  }

  invisible(x)
}

# Non-group columns of wilcoxon_test()$results
.wt_result_cols <- c("pair", "Z", "p_value", "r_effect", "n_neg", "n_pos",
                     "n_ties", "n_total", "mean_rank_neg", "mean_rank_pos",
                     "sum_rank_neg", "sum_rank_pos", "V", "z_based_on",
                     "p_exact_2sided", "p_exact_1sided", "p_point")
