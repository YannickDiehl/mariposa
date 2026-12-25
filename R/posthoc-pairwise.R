# =============================================================================
# Shared pairwise post-hoc engine (Tukey HSD / Scheffe)
# =============================================================================
# tukey_test() and scheffe_test() share ~95% of their machinery: per-variable
# and per-group execution, weighted group statistics, pooled within-group MSE,
# and the printed report. Only the ~25-line critical-value / p-value / CI
# cores differ. This file hosts:
#
#   .pairwise_posthoc()        engine behind *_test.oneway_anova methods
#   .pairwise_posthoc_single() one variable: group stats + pooled MSE + core
#   .tukey_stats()             studentized-range core (qtukey/ptukey)
#   .scheffe_stats()           (k-1)*F core (qf/pf)
#   .print_posthoc_compact()   shared compact print (Layer 1)
#   .print_pairwise_posthoc()  shared verbose implementation (Layer 3)
#
# The statistical code paths are copied verbatim from the original
# R/tukey_test.R and R/scheffe_test.R — do not "improve" any formula here;
# the SPSS validation suite depends on bit-identical behavior.
# =============================================================================

#' Tukey HSD critical-value / p-value / CI core
#'
#' Studentized range distribution: q_crit for the CI margin, and the
#' t-statistic converted to a q-statistic for the adjusted p-value.
#'
#' @param diff Mean difference (group1 - group2)
#' @param se Standard error of the difference
#' @param n_groups Number of groups k
#' @param df Error degrees of freedom of the ANOVA (weighted: floor(sum(w)) - k)
#' @param conf.level Confidence level
#' @return List with stat (t), conf_low, conf_high, p_adjusted
#' @noRd
.tukey_stats <- function(diff, se, n_groups, df, conf.level) {
  # t-statistic
  t_stat <- diff / se

  # Critical value from studentized range distribution
  q_crit <- .qtukey_precise(conf.level, n_groups, df) / sqrt(2)

  # Confidence interval
  margin <- q_crit * se
  conf_low <- diff - margin
  conf_high <- diff + margin

  # Adjusted p-value using studentized range distribution
  # Convert t-statistic to q-statistic: q = t * sqrt(2)
  q_stat <- abs(t_stat) * sqrt(2)
  p_adjusted <- ptukey(q_stat, n_groups, df, lower.tail = FALSE)

  list(
    stat = t_stat,
    conf_low = conf_low,
    conf_high = conf_high,
    p_adjusted = p_adjusted
  )
}

#' Studentized range quantile to full precision
#'
#' qtukey() is accurate to about 1e-8 relative, which moves 4-decimal SPSS
#' confidence limits of large differences (income: 214.4432484 instead of
#' SPSS's 214.4433). Refined by inverting ptukey() around qtukey()'s value.
#'
#' @param p Probability (confidence level)
#' @param nmeans Number of groups
#' @param df Error degrees of freedom
#' @return Quantile q
#' @noRd
.qtukey_precise <- function(p, nmeans, df) {
  q0 <- stats::qtukey(p, nmeans, df)
  f <- function(q) stats::ptukey(q, nmeans, df) - p
  lower <- q0 * (1 - 1e-4)
  upper <- q0 * (1 + 1e-4)
  if (!is.finite(q0) || f(lower) * f(upper) > 0) return(q0)
  stats::uniroot(f, c(lower, upper), tol = 1e-13)$root
}

#' Scheffe critical-value / p-value / CI core
#'
#' Scheffe F-statistic with (k-1)*F critical value for the CI margin.
#'
#' @param diff Mean difference (group1 - group2)
#' @param se Standard error of the difference
#' @param mse Pooled within-group mean square error
#' @param eff_n1,eff_n2 Effective group sample sizes
#' @param k Number of groups
#' @param df2 Error degrees of freedom of the ANOVA (weighted: floor(sum(w)) - k)
#' @param conf.level Confidence level
#' @return List with stat (F), conf_low, conf_high, p_adjusted
#' @noRd
.scheffe_stats <- function(diff, se, mse, eff_n1, eff_n2, k, df2, conf.level) {
  # Scheffe F-statistic
  # F = (mean_diff^2) / ((k-1) * MSE * (1/n1 + 1/n2))
  f_stat <- (diff^2) / ((k - 1) * mse * (1/eff_n1 + 1/eff_n2))

  # Degrees of freedom
  df1 <- k - 1

  # P-value from F-distribution
  p_value <- pf(f_stat, df1, df2, lower.tail = FALSE)

  # Critical value for Scheffe test
  # S = sqrt((k-1) * F_critical)
  f_critical <- qf(conf.level, df1, df2)
  s_critical <- sqrt((k - 1) * f_critical)

  # Confidence interval
  margin <- s_critical * se
  conf_low <- diff - margin
  conf_high <- diff + margin

  list(
    stat = f_stat,
    conf_low = conf_low,
    conf_high = conf_high,
    p_adjusted = p_value
  )
}

#' Pairwise post-hoc test for a single variable
#'
#' Shared scaffolding (NA removal, group levels, weighted group statistics,
#' pooled MSE) with method-specific cores. The unweighted Tukey path
#' delegates to stats::TukeyHSD(), exactly as the original implementation.
#'
#' @param data Data frame
#' @param var_name Dependent variable name
#' @param group_name Grouping factor name
#' @param weight_name Optional weights variable name
#' @param method "tukey" or "scheffe"
#' @param conf.level Confidence level
#' @return data.frame of pairwise comparisons, or NULL if < 2 groups
#' @noRd
.pairwise_posthoc_single <- function(data, var_name, group_name,
                                     weight_name = NULL,
                                     method = c("tukey", "scheffe"),
                                     conf.level = 0.95) {
  method <- match.arg(method)

  # Get the variable values
  y <- data[[var_name]]
  g <- data[[group_name]]

  # Remove NA values
  valid_indices <- !is.na(y) & !is.na(g)
  if (!is.null(weight_name)) {
    w <- data[[weight_name]]
    valid_indices <- valid_indices & !is.na(w) & w > 0
    w <- w[valid_indices]
  }
  y <- y[valid_indices]
  g <- g[valid_indices]

  # Get group levels (factor order, value labels; unused levels dropped so
  # that TukeyHSD() sees only groups with data)
  g <- droplevels(.group_factor(g))
  group_levels <- levels(g)

  if (length(group_levels) < 2) {
    .not_computed(sprintf(
      "only %d group with valid data; at least 2 are needed",
      length(group_levels)
    ))
  }

  # A constant DV has MSE = 0 up to floating-point noise: no comparisons
  reason <- .dv_degenerate_reason(y, g)
  if (!is.null(reason)) .not_computed(reason)

  # Unweighted Tukey HSD: delegate to stats::TukeyHSD (verbatim original
  # path), re-oriented to the SPSS "(I) - (J)" convention of the other paths
  if (method == "tukey" && is.null(weight_name)) {
    aov_result <- aov(y ~ g)
    tukey_result <- TukeyHSD(aov_result, conf.level = conf.level)
    mse <- sum(stats::residuals(aov_result)^2) / aov_result$df.residual

    results_df <- .tukeyhsd_to_ij(tukey_result$g, group_levels,
                                  n = as.numeric(table(g)[group_levels]),
                                  mse = mse, df = aov_result$df.residual,
                                  conf.level = conf.level)
    results_df <- cbind(Variable = var_name, results_df,
                        stringsAsFactors = FALSE)

    return(results_df)
  }

  # Calculate group statistics
  if (is.null(weight_name)) {
    # Unweighted statistics (Scheffe only; Tukey returned above)
    group_stats <- lapply(group_levels, function(level) {
      group_indices <- g == level
      group_data <- y[group_indices]

      n <- length(group_data)
      mean_val <- mean(group_data, na.rm = TRUE)
      var_val <- var(group_data, na.rm = TRUE)

      list(
        level = level,
        n = n,
        eff_n = n,
        mean = mean_val,
        var = var_val
      )
    })
  } else {
    # Weighted statistics: sum of weights as group n (SPSS frequency
    # weights), kernel mean/variance (Bessel denominator sum(w) - 1)
    group_stats <- lapply(group_levels, function(level) {
      group_indices <- g == level
      group_data <- y[group_indices]
      group_weights <- w[group_indices]

      list(
        level = level,
        n = length(group_data),
        eff_n = sum(group_weights),
        weighted_n = sum(group_weights),
        mean = .w_mean(group_data, group_weights),
        var = .w_var(group_data, group_weights)
      )
    })
  }
  names(group_stats) <- group_levels

  # Error mean square and df of the ANOVA table: within-group sum of squares
  # over df = N - k. With weights SPSS ONEWAY uses N = floor(sum(w)), as
  # oneway_anova() does; the pooled df of the group statistics (unrounded
  # sum(w) - k) moved SE, CI and Sig. off SPSS in the 4th significant digit.
  ss_within <- sum(vapply(group_stats, function(st) (st$eff_n - 1) * st$var,
                          numeric(1)))
  df_error <- if (is.null(weight_name)) {
    length(y) - length(group_levels)
  } else {
    floor(sum(w)) - length(group_levels)
  }
  mse <- ss_within / df_error

  # Number of groups
  n_groups <- length(group_levels)

  # Generate all pairwise comparisons
  comparisons <- combn(group_levels, 2, simplify = FALSE)

  results_list <- lapply(comparisons, function(pair) {
    g1 <- pair[1]
    g2 <- pair[2]

    stat1 <- group_stats[[g1]]
    stat2 <- group_stats[[g2]]

    # Mean difference
    diff <- stat1$mean - stat2$mean

    # Standard error using SPSS formula: SE = sqrt(MSE * (1/n1 + 1/n2))
    se <- sqrt(mse * (1/stat1$eff_n + 1/stat2$eff_n))

    if (method == "tukey") {
      core <- .tukey_stats(diff, se, n_groups, df_error, conf.level)

      data.frame(
        Variable = var_name,
        Comparison = paste(g1, "-", g2),
        Estimate = diff,
        SE = se,
        t_value = core$stat,
        conf_low = core$conf_low,
        conf_high = core$conf_high,
        p_adjusted = core$p_adjusted,
        stringsAsFactors = FALSE
      )
    } else {
      core <- .scheffe_stats(diff, se, mse, stat1$eff_n, stat2$eff_n,
                             n_groups, df_error, conf.level)

      data.frame(
        Variable = var_name,
        Comparison = paste(g1, "-", g2),
        Estimate = diff,
        SE = se,
        F_value = core$stat,
        conf_low = core$conf_low,
        conf_high = core$conf_high,
        p_adjusted = core$p_adjusted,
        stringsAsFactors = FALSE
      )
    }
  })

  results_df <- do.call(rbind, results_list)
  return(results_df)
}

#' TukeyHSD() rows in the SPSS "(I) - (J)" orientation
#'
#' TukeyHSD() reports "B-A" = mean(B) - mean(A) for every pair (later level
#' minus earlier level, unspaced separator). SPSS Multiple Comparisons list
#' "(I) - (J)" = mean(I) - mean(J) with I before J in the category order,
#' which is what the weighted and Scheffe paths always did. TukeyHSD() rows
#' come in the order of utils::combn(levels, 2) (lower triangle, column
#' major), so row r is the pair combn(levels, 2)[, r]: no need to parse
#' the (ambiguous, for hyphenated labels) row names. Sign and interval are
#' flipped; the adjusted p-value is symmetric.
#'
#' @param tk One TukeyHSD() matrix (diff, lwr, upr, p adj)
#' @param levels Factor levels in order
#' @param n Group sizes (same order as levels)
#' @param mse Error mean square of the ANOVA (for the SPSS Std. Error)
#' @param df Error degrees of freedom of the ANOVA
#' @param conf.level Confidence level
#' @return data.frame Comparison, Estimate, SE, t_value, conf_low,
#'   conf_high, p_adjusted
#' @noRd
.tukeyhsd_to_ij <- function(tk, levels, n, mse, df, conf.level) {
  pairs <- utils::combn(seq_along(levels), 2)
  i <- pairs[1, ]
  j <- pairs[2, ]
  est <- -as.numeric(tk[, "diff"])
  se <- sqrt(mse * (1 / n[i] + 1 / n[j]))
  # Same limits as TukeyHSD(), with the precise studentized range quantile
  margin <- .qtukey_precise(conf.level, length(levels), df) / sqrt(2) * se
  data.frame(
    Comparison = paste(levels[i], "-", levels[j]),
    Estimate = est,
    SE = se,
    t_value = est / se,
    conf_low = est - margin,
    conf_high = est + margin,
    p_adjusted = as.numeric(tk[, "p adj"]),
    stringsAsFactors = FALSE
  )
}

#' Pairwise post-hoc engine for oneway_anova results
#'
#' Shared per-variable / per-group execution behind
#' tukey_test.oneway_anova() and scheffe_test.oneway_anova().
#'
#' @param x A oneway_anova result object
#' @param method "tukey" or "scheffe"
#' @param conf.level Confidence level for intervals
#' @return Object of class "tukey_test" or "scheffe_test"
#' @noRd
.pairwise_posthoc <- function(x, method = c("tukey", "scheffe"),
                              conf.level = 0.95) {
  method <- match.arg(method)

  # Input validation
  if (conf.level <= 0 || conf.level >= 1) {
    cli_abort("{.arg conf.level} must be between 0 and 1.")
  }

  # Main execution logic
  all_results <- list()

  if (x$is_grouped) {
    # Get original data and split by groups
    data <- x$data
    data_list <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)

    # Perform post-hoc test for each group
    for (i in seq_along(data_list)) {
      group_data <- data_list[[i]]
      group_info <- group_keys[i, , drop = FALSE]

      # Perform test for each variable in this group
      for (var_name in x$variables) {
        tryCatch({
          single_result <- .pairwise_posthoc_single(
            group_data, var_name, x$group, x$weights, method, conf.level
          )

          if (!is.null(single_result)) {
            # Add group information - repeat group_info for each result row
            n_rows <- nrow(single_result)
            group_info_expanded <- group_info[rep(1, n_rows), , drop = FALSE]
            result_with_groups <- cbind(group_info_expanded, single_result)
            all_results <- append(all_results, list(result_with_groups))
          }
        }, mariposa_not_computed = function(e) {
          .warn_not_computed(paste0(method, "_test"), var_name,
                             conditionMessage(e), group_info)
        }, error = function(e) {
          .warn_not_computed(paste0(method, "_test"), var_name,
                             conditionMessage(e), group_info)
        })
      }
    }

  } else {
    # Perform test for each variable (ungrouped)
    for (var_name in x$variables) {
      tryCatch({
        single_result <- .pairwise_posthoc_single(
          x$data, var_name, x$group, x$weights, method, conf.level
        )

        if (!is.null(single_result)) {
          all_results <- append(all_results, list(single_result))
        }
      }, mariposa_not_computed = function(e) {
        .warn_not_computed(paste0(method, "_test"), var_name,
                           conditionMessage(e))
      }, error = function(e) {
        .warn_not_computed(paste0(method, "_test"), var_name,
                           conditionMessage(e))
      })
    }
  }

  # Combine all results
  if (length(all_results) > 0) {
    results_df <- do.call(rbind, all_results)
  } else {
    results_df <- data.frame()
  }

  # Create S3 object
  structure(
    list(
      results = results_df,
      variables = x$variables,
      group = x$group,
      weights = x$weights,
      groups = x$groups,
      is_grouped = x$is_grouped,
      conf.level = conf.level,
      anova_results = x  # Store original ANOVA results
    ),
    class = paste0(method, "_test")
  )
}

# =============================================================================
# Shared compact print implementation (Layer 1)
# =============================================================================

#' Compact overview for pairwise post-hoc results
#'
#' Shared Layer-1 print core used by all four post-hoc classes
#' (tukey_test, scheffe_test, dunn_test, pairwise_wilcoxon). Prints a
#' title line, then one line per variable (or factor, or group x
#' variable combination) with the number of comparisons and how many are
#' significant at the .05 level, followed by a summary() hint.
#'
#' @param title Pre-built title line (test name + by-group + weighted tag)
#' @param results Comparison data frame (one row per pairwise comparison)
#' @param p_col Name of the adjusted p-value column
#' @param group_vars Character vector of grouping columns (grouped
#'   analyses) or NULL
#' @param by_col Column defining per-line blocks ("Variable", "Factor")
#'   or NULL for a single unlabelled line (pairwise_wilcoxon)
#' @param note Optional note line (e.g. factors without post-hoc tests)
#' @return invisible(NULL)
#' @noRd
.print_posthoc_compact <- function(title, results, p_col,
                                   group_vars = NULL, by_col = NULL,
                                   note = NULL) {
  cat(title, "\n", sep = "")

  if (is.null(results) || nrow(results) == 0) {
    cat("  No post-hoc comparisons available.\n")
    if (!is.null(note)) print_line(sprintf("  %s\n", note))
    cat("Use summary() for the full comparison table.\n")
    return(invisible(NULL))
  }

  p_vals <- as.numeric(results[[p_col]])
  results$.sig05 <- !is.na(p_vals) & p_vals < 0.05

  line_for <- function(label, rows) {
    n_comp <- nrow(rows)
    print_line(sprintf("  %s%d comparison%s, %d significant (p < .05)\n",
                if (nzchar(label)) paste0(label, ": ") else "",
                n_comp, if (n_comp == 1) "" else "s",
                sum(rows$.sig05)))
  }

  emit_block <- function(rows) {
    if (!is.null(by_col) && by_col %in% names(rows)) {
      for (v in unique(rows[[by_col]])) {
        line_for(v, rows[rows[[by_col]] == v, , drop = FALSE])
      }
    } else {
      line_for("", rows)
    }
  }

  if (!is.null(group_vars) && length(group_vars) > 0 &&
      all(group_vars %in% names(results))) {
    groups <- unique(results[group_vars])
    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      group_label <- .format_group_label(group_values)
      print_line(sprintf("[%s]\n", group_label))
      rows <- results
      for (g in names(group_values)) {
        rows <- rows[.group_match(rows[[g]], group_values[[g]]), , drop = FALSE]
      }
      emit_block(rows)
    }
  } else {
    emit_block(results)
  }

  if (!is.null(note)) print_line(sprintf("  %s\n", note))
  cat("Use summary() for the full comparison table.\n")
  invisible(NULL)
}

#' Note on the factors of a factorial post-hoc test that were not tested
#'
#' SPSS UNIANOVA performs no post-hoc test for a factor with fewer than
#' three levels (two means: the F test of the factor is the comparison).
#' @param x tukey_test / scheffe_test object
#' @return Note text or NULL
#' @noRd
.posthoc_skipped_note <- function(x) {
  skipped <- x$skipped_factors
  if (length(skipped) == 0) return(NULL)
  sprintf("No post-hoc test for %s: fewer than three groups (the F test of the factor compares the two means).",
          paste(skipped, collapse = ", "))
}

# =============================================================================
# Shared verbose print implementation (Layer 3)
# =============================================================================

#' Render one pairwise-comparison table
#'
#' Single table renderer used by all three display branches (factorial,
#' grouped, ungrouped) that were previously pasted three times per print
#' method.
#'
#' @param rows Result rows containing Comparison/Estimate/conf_low/
#'   conf_high/p_adjusted/sig
#' @param digits Decimal places
#' @return invisible(NULL)
#' @noRd
.print_posthoc_table <- function(rows, digits) {
  p <- as.numeric(rows$p_adjusted)
  se <- if ("SE" %in% names(rows)) as.numeric(rows$SE) else rep(NA_real_, nrow(rows))
  # SPSS Multiple Comparisons layout: "(I) - (J)", Mean Difference (I-J),
  # Std. Error, adjusted Sig., confidence interval. Display-width padding
  # keeps labels with umlauts aligned (print_stat_table() pads by bytes).
  tbl <- data.frame(
    Comparison = rows$Comparison,
    Difference = fmt_num(as.numeric(rows$Estimate), digits),
    SE = fmt_num(se, digits),
    Sig = fmt_p(p, digits),
    Lower = fmt_num(as.numeric(rows$conf_low), digits),
    Upper = fmt_num(as.numeric(rows$conf_high), digits),
    sig = add_significance_stars(p),
    stringsAsFactors = FALSE
  )
  if (all(is.na(se))) tbl$SE <- NULL
  .print_table_utf8(tbl, col_labels = c(
    Comparison = "(I) - (J)", Difference = "Mean Difference (I-J)",
    SE = "Std. Error", Sig = "p-value", Lower = "Lower CI",
    Upper = "Upper CI", sig = ""
  ))
  invisible(NULL)
}

#' Shared verbose print implementation for tukey_test / scheffe_test objects
#'
#' Parameterized by the method-specific title, notes, results label, and
#' interpretation lines; everything else (factorial branch, grouped branch,
#' ungrouped branch, empty-results message, significance legend) is common.
#' Invoked from print.summary.tukey_test / print.summary.scheffe_test with
#' the summary object's \code{$show} toggles.
#'
#' @param x A "tukey_test"/"scheffe_test" object or its summary counterpart
#' @param digits Decimal places
#' @param title Base title, e.g. "Tukey HSD Post-Hoc Test"
#' @param method_notes Character vector of note lines printed after the
#'   test parameters (indented, one per line)
#' @param results_label Label used in per-variable blocks, e.g. "Tukey"
#'   ("Tukey Results" / "Weighted Tukey Results")
#' @param interpretation_notes Character vector of method-specific
#'   interpretation lines appended after the shared ones
#' @param show Named list of logical section toggles: \code{parameters}
#'   (confidence level + method notes), \code{comparisons} (pairwise
#'   tables + significance legend), \code{interpretation}
#' @return invisible(x)
#' @noRd
.print_pairwise_posthoc <- function(x, digits = 3, title, method_notes,
                                    results_label, interpretation_notes,
                                    show = list(parameters = TRUE,
                                                comparisons = TRUE,
                                                interpretation = TRUE)) {
  show_parameters     <- isTRUE(show$parameters)
  show_comparisons    <- isTRUE(show$comparisons)
  show_interpretation <- isTRUE(show$interpretation)

  # Determine test type using standardized helper
  test_type <- get_standard_title(title, .weights_title(x), "Results")
  print_header(test_type, newline_before = FALSE)

  print_method_notes <- function() {
    for (note in method_notes) {
      print_line(sprintf("- %s\n", note))
    }
  }

  print_interpretation <- function() {
    cat("\nInterpretation:\n")
    print_line("- (I) - (J): mean of the first group (I) minus mean of the second (J)\n")
    print_line("- Positive differences: First group > Second group\n")
    print_line("- Negative differences: First group < Second group\n")
    print_line("- Confidence intervals not containing 0 indicate significant differences\n")
    for (line in interpretation_notes) {
      print_line(sprintf("%s\n", line))
    }
  }

  # --- Factorial ANOVA post-hoc: results grouped by Factor column -----------
  if (isTRUE(x$is_factorial)) {
    cat("\n")
    test_info <- list(
      "Dependent variable" = x$call_info$dv,
      "Factors" = x$group,
      "Weights variable" = .weights_info(x)
    )
    print_info_section(test_info)
    if (show_parameters) {
      test_params <- list(conf.level = x$conf.level)
      print_test_parameters(test_params)
      print_method_notes()
      print_line("- Based on observed means; error term: Mean Square(Error) of the full model\n")
    }
    note <- .posthoc_skipped_note(x)
    if (!is.null(note)) print_line(sprintf("\n%s\n", note))

    x$results$sig <- sapply(x$results$p_adjusted, add_significance_stars)

    if (show_comparisons) {
      factor_tables <- function(rows) {
        for (fct in unique(rows$Factor)) {
          print_line(sprintf("\n--- Factor: %s ---\n", fct))
          cat("\n")
          .print_posthoc_table(rows[rows$Factor == fct, ], digits)
        }
      }
      if (isTRUE(x$is_grouped) && length(x$groups) > 0 &&
          all(x$groups %in% names(x$results))) {
        for_each_group(x$results, x$groups, function(rows, group_values) {
          factor_tables(rows)
        })
      } else {
        factor_tables(x$results)
      }

      print_significance_legend()
    }
    if (show_interpretation) print_interpretation()
    return(invisible(x))
  }

  # Print basic info using standardized helpers
  cat("\n")
  test_info <- list(
    "Dependent variable" = if (!x$is_grouped && length(x$variables) == 1) x$variables[1] else NULL,
    "Grouping variable" = x$group,
    "Weights variable" = x$weights
  )
  print_info_section(test_info)
  if (show_parameters) {
    test_params <- list(conf.level = x$conf.level)
    print_test_parameters(test_params)
    print_method_notes()
  }

  if (nrow(x$results) == 0) {
    cat("\nNo post-hoc comparisons available.\n")
    cat("This may occur when:\n")
    cat("- ANOVA was not significant\n")
    cat("- Groups have insufficient sample sizes\n")
    cat("- Data contains only missing values\n")
    return(invisible(x))
  }

  # Add significance stars using standardized helper
  x$results$sig <- sapply(x$results$p_adjusted, add_significance_stars)

  # Print each variable as separate block (shared by grouped and ungrouped)
  print_variable_blocks <- function(rows) {
    for (var in x$variables) {
      var_results <- rows[rows$Variable == var, , drop = FALSE]
      if (nrow(var_results) == 0) next

      print_line(sprintf("\n--- %s ---\n", var))
      cat("\n")  # Add blank line after variable name

      print_line(sprintf("%s:\n", ifelse(!is.null(x$weights),
                                  paste("Weighted", results_label, "Results"),
                                  paste(results_label, "Results"))))
      .print_posthoc_table(var_results, digits)
    }
  }

  if (show_comparisons) {
    if (isTRUE(x$is_grouped)) {
      for_each_group(x$results, x$groups, function(rows, group_values) {
        # Print group header using standardized helper
        print_group_header(group_values)
        print_variable_blocks(rows)
      }, header = FALSE)
    } else {
      print_variable_blocks(x$results)
    }

    print_significance_legend()
  }
  if (show_interpretation) print_interpretation()

  invisible(x)
}
