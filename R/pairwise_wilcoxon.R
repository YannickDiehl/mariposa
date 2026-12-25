
#' Find Which Specific Measurements Differ After Friedman Test
#'
#' @description
#' \code{pairwise_wilcoxon()} tells you exactly which pairs of measurements differ
#' from each other after the Friedman test finds overall differences. It performs
#' all pairwise Wilcoxon signed-rank tests with p-value correction.
#'
#' Think of it as:
#' - Friedman says "there are differences somewhere among the measurements"
#' - Pairwise Wilcoxon says "specifically, Measurement A differs from Measurement C"
#' - A way to make all possible pairwise comparisons for repeated measures
#'
#' @param x Friedman test results from \code{friedman_test()}
#' @param ... Additional arguments passed to methods. The method for
#'   \code{friedman_test} objects accepts \code{p_adjust} (character):
#'   method for adjusting p-values for multiple comparisons.
#'   Options: \code{"bonferroni"} (default, most conservative),
#'   \code{"holm"}, \code{"BH"}, \code{"hochberg"}, \code{"hommel"},
#'   \code{"BY"}, \code{"fdr"}, \code{"none"}.
#'
#' @return Pairwise comparison results showing:
#' - Which measurement pairs are significantly different
#' - Z-statistics from Wilcoxon signed-rank tests
#' - Adjusted p-values (controlling for multiple comparisons)
#' - The number of cases of each pair (\code{n})
#'
#' The comparison table (one row per pair) is stored as \code{$results}
#' (also available as \code{$comparisons}).
#'
#' @details
#' ## Understanding the Results
#'
#' **Z-Statistics**: Based on the Wilcoxon signed-rank test for each pair
#' - Large absolute Z values indicate big differences between two measurements
#' - Z is computed from the differences \code{var2 - var1}, like
#'   \code{wilcoxon_test(x = var1, y = var2)} and the SPSS pair
#'   "var2 - var1"
#' - As in SPSS, Z comes from the smaller rank sum and is never positive;
#'   \code{z_based_on} names that sum (SPSS's footnote)
#' - Based on negative ranks: values in var2 (Var 2) tend to be higher
#' - Based on positive ranks: values in var1 (Var 1) tend to be higher
#'
#' **Adjusted P-values**: Control for multiple comparisons
#' - p < 0.05: Measurements are significantly different
#' - p >= 0.05: No significant difference between these measurements
#'
#' ## The Wilcoxon Signed-Rank Test
#'
#' For each pair of measurements, the Wilcoxon signed-rank test:
#' 1. Computes differences between the two measurements
#' 2. Ranks the absolute differences
#' 3. Computes a Z-statistic based on the rank sums
#' 4. Uses normal approximation with tie correction
#'
#' ## Which Cases Are Used
#'
#' Each pair uses all cases with valid values on both of its variables
#' (pairwise deletion), exactly like the individual SPSS
#' \code{NPAR TESTS /WILCOXON} tests these results are validated against.
#' \code{friedman_test()} uses only cases complete on all variables
#' (listwise, as SPSS \code{/FRIEDMAN}), so a pair's \code{n} can be larger
#' than the Friedman N.
#'
#' ## P-Value Adjustment Methods
#'
#' - **Bonferroni** (default): Most conservative, multiplies p by number of comparisons
#' - **Holm**: Step-down method, less conservative than Bonferroni
#' - **BH**: Controls false discovery rate, good for many comparisons
#'
#' ## When to Use This
#'
#' Use pairwise Wilcoxon when:
#' - Your Friedman test shows significant differences (p < 0.05)
#' - You want to know which specific measurements differ
#' - Your data are ordinal or violate normality assumptions
#' - You have repeated measures or matched groups
#'
#' ## Relationship to Other Tests
#'
#' - Non-parametric post-hoc for repeated measures (like Dunn is for
#'   independent groups)
#' - Follow-up to \code{\link{friedman_test}()}, like \code{\link{dunn_test}()}
#'   follows \code{\link{kruskal_wallis}()}
#' - Each pairwise comparison uses \code{\link{wilcoxon_test}()} logic internally
#'
#' ## Weighted analyses
#'
#' When the \code{\link{friedman_test}()} result is weighted, the comparisons
#' use the same weights: each case weight is rounded to a whole number and the
#' case counts that many times.
#'
#' @seealso
#' \code{\link{friedman_test}} for performing Friedman tests.
#'
#' \code{\link{wilcoxon_test}} for individual paired Wilcoxon tests.
#'
#' \code{\link{dunn_test}} for post-hoc comparisons after Kruskal-Wallis.
#'
#' @references
#' Wilcoxon, F. (1945). Individual comparisons by ranking methods. Biometrics
#' Bulletin, 1(6), 80-83.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#'
#' # Perform Friedman followed by pairwise Wilcoxon post-hoc
#' friedman_result <- survey_data %>%
#'   friedman_test(trust_government, trust_media, trust_science)
#'
#' # Pairwise Wilcoxon comparisons (default: Bonferroni)
#' friedman_result %>% pairwise_wilcoxon()
#'
#' # With Holm correction (less conservative)
#' friedman_result %>% pairwise_wilcoxon(p_adjust = "holm")
#'
#' # With Benjamini-Hochberg (controls false discovery rate)
#' friedman_result %>% pairwise_wilcoxon(p_adjust = "BH")
#'
#' # With weights (here the number of respondents per combination)
#' fw_weighted <- survey_data %>%
#'   count(trust_government, trust_media, trust_science) %>%
#'   friedman_test(trust_government, trust_media, trust_science, weights = n)
#'
#' fw_weighted %>% pairwise_wilcoxon()
#'
#' # Grouped analysis
#' fw_grouped <- survey_data %>%
#'   group_by(region) %>%
#'   friedman_test(trust_government, trust_media, trust_science)
#'
#' fw_grouped %>% pairwise_wilcoxon()
#'
#' @family posthoc
#' @export
pairwise_wilcoxon <- function(x, ...) {
  .posthoc_data_arg(environment(), first = "friedman_test")
  .check_required("x", hint = "Pass the result of {.fn friedman_test}, e.g. {.code friedman_test(data, t1, t2, t3) |> pairwise_wilcoxon()}.")
  UseMethod("pairwise_wilcoxon")
}

#' @rdname pairwise_wilcoxon
#' @export
pairwise_wilcoxon.default <- function(x, ...) {
  cls <- paste(class(x), collapse = "/")
  cli_abort(c(
    "{.fn pairwise_wilcoxon} is not available for objects of class {.cls {cls}}.",
    "i" = "Pairwise Wilcoxon requires results from {.fn friedman_test}.",
    "i" = "Example: {.code friedman_test(data, var1, var2, var3) |> pairwise_wilcoxon()}"
  ))
}

#' @export
pairwise_wilcoxon.friedman_test <- function(x, p_adjust = "bonferroni", ...) {
  .check_dots_unused(...)

  # Input validation
  valid_methods <- c("bonferroni", "holm", "BH", "hochberg",
                     "hommel", "BY", "fdr", "none")
  if (!p_adjust %in% valid_methods) {
    cli_abort(c(
      "{.arg p_adjust} must be one of {.or {.val {valid_methods}}}.",
      "x" = "Got {.val {p_adjust}}."
    ))
  }

  # Helper function to perform a single paired Wilcoxon signed-rank test
  # Reuses the exact algorithm from wilcoxon_test.R
  perform_single_pw_wilcoxon <- function(data, var1_name, var2_name,
                                         weight_name = NULL) {
    x_vals <- .np_rank_values(data[[var1_name]])
    y_vals <- .np_rank_values(data[[var2_name]])

    # Remove NA values (pairwise deletion)
    valid_indices <- !is.na(x_vals) & !is.na(y_vals)
    if (!is.null(weight_name)) {
      # rounded to whole numbers as in friedman_test(); a case whose weight
      # rounds to 0 does not exist for SPSS
      w <- .w_round_case_weights(data[[weight_name]])
      valid_indices <- valid_indices & !is.na(w) & w > 0
      w <- w[valid_indices]
    }
    x_vals <- x_vals[valid_indices]
    y_vals <- y_vals[valid_indices]
    # N of the pair (pairwise deletion, as SPSS NPAR TESTS /WILCOXON)
    n_pair <- if (is.null(weight_name)) length(x_vals) else sum(w)

    # Compute differences (y - x, matching SPSS convention)
    d <- y_vals - x_vals

    # Separate into rank categories
    neg_idx <- d < 0
    pos_idx <- d > 0
    tie_idx <- d == 0

    n_total <- length(d)

    # Remove ties for rank computation
    d_no_ties <- d[!tie_idx]
    n_ranked <- length(d_no_ties)

    if (n_pair == 0) {
      cli_abort("no valid pairs")
    }
    if (n_ranked == 0) {
      # every pair tied: no difference (SPSS: Z = 0, p = 1)
      return(list(z = 0, p = 1, n = n_pair, based_on = NA_character_))
    }

    if (is.null(weight_name)) {
      # ----------------------------------------------------------------
      # Unweighted Wilcoxon Signed-Rank Test
      # ----------------------------------------------------------------

      # Rank absolute differences
      abs_d <- abs(d_no_ties)
      # Midranks over the same tie groups as the tie correction below
      ranks <- .weighted_midranks(abs_d, rep(1, length(abs_d)))

      # Assign ranks to positive and negative groups
      pos_in_ranked <- d_no_ties > 0

      sum_rank_pos <- sum(ranks[pos_in_ranked])
      V <- sum_rank_pos

      # Z statistic (normal approximation with tie correction)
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
      # ----------------------------------------------------------------
      # Weighted Wilcoxon Signed-Rank Test
      # ----------------------------------------------------------------

      # Shared core (identical math to wilcoxon_test's weighted branch)
      core <- .weighted_signed_rank_z(d_no_ties, w[!tie_idx])
      Z <- core$Z
      p_value <- core$p_value
    }

    # SPSS convention: Z from the smaller rank sum, so Z <= 0; Z >= 0 above
    # means the positive ranks (var2 > var1) have the larger sum
    return(list(z = -abs(Z), p = p_value, n = n_pair,
                based_on = if (Z >= 0) "negative ranks" else "positive ranks"))
  }

  # Generate all pairs of variables
  vars <- x$variables
  pairs <- combn(seq_along(vars), 2)
  n_total_pairs <- ncol(pairs)

  # Main execution logic
  all_results <- list()

  if (x$is_grouped) {
    # Get original data and split by groups
    data <- x$data
    data_list <- dplyr::group_split(data)
    group_keys_df <- dplyr::group_keys(data)

    for (i in seq_along(data_list)) {
      group_data <- data_list[[i]]
      group_info <- group_keys_df[i, , drop = FALSE]

      # Compute all pairwise Wilcoxon tests for this group
      pair_results <- vector("list", n_total_pairs)

      for (idx in seq_len(n_total_pairs)) {
        v1 <- pairs[1, idx]
        v2 <- pairs[2, idx]

        tryCatch({
          result <- perform_single_pw_wilcoxon(
            group_data, vars[v1], vars[v2], x$weights
          )

          pair_results[[idx]] <- data.frame(
            var1 = vars[v1],
            var2 = vars[v2],
            n = result$n,
            z = result$z,
            z_based_on = result$based_on,
            p = result$p,
            stringsAsFactors = FALSE
          )
        }, error = function(e) {
          where <- .np_where(group_info)
          cli_warn(c(
            "Pairwise Wilcoxon test skipped for {.var {vars[v1]}} vs {.var {vars[v2]}}{where}.",
            "x" = "{(.np_error_reason(e))}."
          ))
        })
      }

      pair_df <- do.call(rbind, pair_results[!sapply(pair_results, is.null)])

      if (!is.null(pair_df) && nrow(pair_df) > 0) {
        # Adjust p-values within this group
        pair_df$p_adj <- p.adjust(pair_df$p, method = p_adjust)

        # Add group information
        n_rows <- nrow(pair_df)
        group_info_expanded <- group_info[rep(1, n_rows), , drop = FALSE]
        rownames(group_info_expanded) <- NULL
        result_with_groups <- cbind(group_info_expanded, pair_df)
        all_results <- append(all_results, list(result_with_groups))
      }
    }

  } else {
    # Ungrouped: compute all pairwise Wilcoxon tests
    pair_results <- vector("list", n_total_pairs)

    for (idx in seq_len(n_total_pairs)) {
      v1 <- pairs[1, idx]
      v2 <- pairs[2, idx]

      tryCatch({
        result <- perform_single_pw_wilcoxon(
          x$data, vars[v1], vars[v2], x$weights
        )

        pair_results[[idx]] <- data.frame(
          var1 = vars[v1],
          var2 = vars[v2],
          n = result$n,
          z = result$z,
          z_based_on = result$based_on,
          p = result$p,
          stringsAsFactors = FALSE
        )
      }, error = function(e) {
        cli_warn(c(
          "Pairwise Wilcoxon test skipped for {.var {vars[v1]}} vs {.var {vars[v2]}}.",
          "x" = "{(.np_error_reason(e))}."
        ))
      })
    }

    pair_df <- do.call(rbind, pair_results[!sapply(pair_results, is.null)])

    if (!is.null(pair_df) && nrow(pair_df) > 0) {
      # Adjust p-values
      pair_df$p_adj <- p.adjust(pair_df$p, method = p_adjust)
      all_results <- append(all_results, list(pair_df))
    }
  }

  # Combine all results
  if (length(all_results) > 0) {
    results_df <- do.call(rbind, all_results)
    rownames(results_df) <- NULL
  } else {
    results_df <- data.frame()
  }

  # Number of pairwise comparisons (per group)
  n_comps <- n_total_pairs

  # Create S3 object
  structure(
    list(
      comparisons = results_df,
      # Same table under the name every other result class uses
      # (x$results was NULL here, so code written against the common
      # shape silently received nothing)
      results = results_df,
      variables = x$variables,
      weights = x$weights,
      weights_no_effect = x$weights_no_effect,
      groups = if (x$is_grouped) dplyr::group_vars(x$data) else NULL,
      is_grouped = x$is_grouped,
      p_adjust_method = p_adjust,
      n_comparisons = as.integer(n_comps),
      friedman_results = x
    ),
    class = "pairwise_wilcoxon"
  )
}

#' Print pairwise Wilcoxon post-hoc test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"pairwise_wilcoxon"}.
#' Shows one line per group combination with the number of pairwise
#' comparisons and how many are significant at the .05 level.
#'
#' For the full comparison tables (Z-statistics, adjusted p-values), use
#' \code{summary()}.
#'
#' @param x An object of class \code{"pairwise_wilcoxon"} returned by
#'   \code{\link{pairwise_wilcoxon}}.
#' @param digits Number of decimal places to display (default: 3)
#' @param ... Additional arguments passed to \code{\link[base]{print}}.
#'   Currently unused.
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science) |> pairwise_wilcoxon()
#' result              # compact overview
#' summary(result)     # full comparison tables
#'
#' @export
#' @method print pairwise_wilcoxon
print.pairwise_wilcoxon <- function(x, digits = 3, ...) {
  weighted_tag <- .weights_tag(x)
  adjust_label <- .p_adjust_label(x$p_adjust_method)
  title <- sprintf("Pairwise Wilcoxon Post-Hoc Test (%s)%s",
                   adjust_label, weighted_tag)

  # Shared compact print core in R/posthoc-pairwise.R
  .print_posthoc_compact(
    title      = title,
    results    = x$comparisons,
    p_col      = "p_adj",
    group_vars = if (isTRUE(x$is_grouped)) x$groups else NULL,
    by_col     = NULL
  )
  invisible(x)
}

#' Summary method for pairwise Wilcoxon post-hoc test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including the pairwise comparison tables with Z-statistics, unadjusted
#' and adjusted p-values, and interpretation.
#'
#' @param object A \code{pairwise_wilcoxon} result object.
#' @param comparisons Logical. Show the pairwise comparison tables?
#'   (Default: TRUE)
#' @param interpretation Logical. Show the interpretation section?
#'   (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.pairwise_wilcoxon} object.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science) |> pairwise_wilcoxon()
#' summary(result)
#' summary(result, interpretation = FALSE)
#'
#' @seealso \code{\link{pairwise_wilcoxon}} for the main analysis function.
#' @export
#' @method summary pairwise_wilcoxon
summary.pairwise_wilcoxon <- function(object, comparisons = TRUE,
                                      interpretation = TRUE, digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(comparisons = comparisons,
                      interpretation = interpretation),
    digits     = digits,
    class_name = "summary.pairwise_wilcoxon"
  )
}

#' Print summary of pairwise Wilcoxon post-hoc test results (detailed output)
#'
#' @description
#' Displays the detailed output for pairwise Wilcoxon comparisons, with
#' sections controlled by the boolean parameters passed to
#' \code{\link{summary.pairwise_wilcoxon}}. The display includes:
#' \itemize{
#'   \item Pairwise measurement comparisons with Z-statistics
#'   \item Adjusted p-values controlling for multiple comparisons
#'   \item Significance indicators (* p < 0.05, ** p < 0.01, *** p < 0.001)
#' }
#'
#' For grouped analyses, results are displayed separately for each group.
#'
#' @param x A \code{summary.pairwise_wilcoxon} object created by
#'   \code{\link{summary.pairwise_wilcoxon}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- friedman_test(survey_data, trust_government, trust_media,
#'                         trust_science) |> pairwise_wilcoxon()
#' summary(result)                       # all sections
#' summary(result, comparisons = FALSE)  # hide comparison tables
#'
#' @seealso \code{\link{pairwise_wilcoxon}} for the main analysis,
#'   \code{\link{summary.pairwise_wilcoxon}} for summary options.
#' @export
#' @method print summary.pairwise_wilcoxon
print.summary.pairwise_wilcoxon <- function(x, ...) {
  digits <- x$digits

  # Resolve show toggles
  show_comparisons    <- isTRUE(x$show$comparisons)
  show_interpretation <- isTRUE(x$show$interpretation)

  # Determine test type using standardized helper
  weights_name <- .weights_title(x)
  adjust_label <- .p_adjust_label(x$p_adjust_method)

  title_name <- paste0("Pairwise Wilcoxon Post-Hoc Test (", adjust_label, ")")
  test_type <- get_standard_title(title_name, weights_name, "Results")
  print_header(test_type, newline_before = FALSE)

  # Print basic info using standardized helpers
  cat("\n")
  test_info <- list(
    "Variables" = .info_list("Variables", x$variables),
    "Weights variable" = .weights_info(x),
    "P-value adjustment" = adjust_label,
    "Number of comparisons" = as.character(x$n_comparisons)
  )
  print_info_section(test_info)

  if (nrow(x$comparisons) == 0) {
    cat("\nNo post-hoc comparisons available.\n")
    return(invisible(x))
  }

  # Add significance stars
  x$comparisons$sig <- sapply(x$comparisons$p_adj, add_significance_stars)

  is_grouped_data <- isTRUE(x$is_grouped)

  if (show_comparisons) {
    if (is_grouped_data) {
      # Get unique groups
      groups <- unique(x$comparisons[x$groups])

      for (i in seq_len(nrow(groups))) {
        group_values <- groups[i, , drop = FALSE]

        # Print group header using standardized helper
        print_group_header(group_values)

        # Filter results for current group
        group_results <- x$comparisons
        for (g in names(group_values)) {
          group_results <- group_results[.group_match(group_results[[g]], group_values[[g]]), ]
        }

        if (nrow(group_results) == 0) next

        .print_pw_table(group_results, digits)
      }
    } else {
      .print_pw_table(x$comparisons, digits)
    }

    fr_n <- if (!is_grouped_data && !is.null(x$friedman_results)) {
      x$friedman_results$results$n[1]
    }
    print_line("\nNote: Each pair uses all cases with values on both variables\n")
    print_line("(pairwise deletion, as SPSS NPAR TESTS /WILCOXON), so N can exceed\n")
    if (!is.null(fr_n) && !is.na(fr_n)) {
      print_line(sprintf("the Friedman test's N = %s (cases complete on all variables).\n",
                  fmt_int(fr_n)))
    } else {
      print_line("the Friedman test's N (cases complete on all variables).\n")
    }

    print_rounded_weights_note(x)
    print_significance_legend()
  }

  if (show_interpretation) {
    cat("\nInterpretation:\n")
    print_line("- Z is based on second minus first variable and, as in SPSS, on the\n")
    cat("  smaller rank sum (so it is never positive)\n")
    print_line("- Based on negative ranks: the second variable tends to be higher\n")
    print_line("- Based on positive ranks: the first variable tends to be higher\n")
    cat("- p-values are adjusted for multiple comparisons\n")
  }

  invisible(x)
}

#' Print a pairwise Wilcoxon comparison table
#' @param pw_results Data frame with comparison results
#' @param digits Number of decimal places
#' @noRd
.print_pw_table <- function(pw_results, digits = 3) {
  display_table <- data.frame(
    var1 = pw_results$var1,
    var2 = pw_results$var2,
    n = if (!is.null(pw_results$n)) pw_results$n else NA_real_,
    z = pw_results$z,
    based_on = if (!is.null(pw_results$z_based_on)) {
      ifelse(is.na(pw_results$z_based_on), "",
             sub(" ranks$", "", pw_results$z_based_on))
    } else "",
    p = pw_results$p,
    p_adj = pw_results$p_adj,
    stars = pw_results$sig,
    stringsAsFactors = FALSE
  )
  if (all(is.na(display_table$n))) display_table$n <- NULL
  cat("\n")
  print_stat_table(
    display_table, digits = digits, indent = 0,
    col_types = c(z = "num", n = "int"),
    col_labels = c(var1 = "Var 1", var2 = "Var 2", n = "N", z = "Z",
                   based_on = "Based on", p = "p (unadj)",
                   p_adj = "p (adj)", stars = "")
  )
}
