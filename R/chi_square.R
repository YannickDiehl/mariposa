
#' Test If Two Categories Are Related
#'
#' @description
#' \code{chi_square()} helps you discover if two categorical variables are
#' related or independent. For example, is education level related to voting
#' preference? Or are they independent of each other?
#'
#' The test tells you:
#' - Whether the relationship is statistically significant
#' - How strong the relationship is (effect sizes)
#' - What patterns exist in your data
#'
#' @param data Your survey data (a data frame or tibble)
#' @param ... Two categorical variables to test (e.g., gender, region)
#' @param weights Optional survey weights for population-representative
#'   results. Give a column name (unquoted or as a string), an expression such
#'   as \code{sampling_weight * 2}, or a numeric vector with one weight per row.
#' @param correct Apply Yates' continuity correction to a 2x2 table?
#'   (Default: FALSE). The corrected statistic is reported as
#'   \code{chi_squared}; as in SPSS (which prints "Pearson Chi-Square" and
#'   "Continuity Correction" side by side), the uncorrected Pearson value is
#'   kept in \code{pearson_chi_squared} and Phi / Cramer's V are always
#'   computed from it.
#'
#' @return Test results showing whether the variables are related, including:
#' - Chi-squared statistic and p-value
#' - Observed vs expected frequencies
#' - Effect sizes to measure relationship strength
#'   Use \code{summary()} for the full SPSS-style output with toggleable sections.
#'
#' @details
#' ## Understanding the Results
#'
#' **P-value**: If p < 0.05, the variables are likely related (not independent)
#' - p < 0.001: Very strong evidence of relationship
#' - p < 0.01: Strong evidence of relationship
#' - p < 0.05: Moderate evidence of relationship
#' - p >= 0.05: No significant relationship found
#'
#' **Effect Sizes** (How strong is the relationship?):
#' - **Cramer's V**: Works for any table size (0 = no relationship, 1 = perfect relationship)
#'   - < 0.1: Negligible relationship
#'   - 0.1 to < 0.3: Small relationship
#'   - 0.3 to < 0.5: Medium relationship
#'   - 0.5 or higher: Large relationship
#' - **Phi**: sqrt(chi-squared / N). Reported for every table, as SPSS
#'   does; in a 2x2 table it equals Cramer's V, in larger tables it can
#'   exceed 1 (use Cramer's V there)
#' - **Gamma**: For two ordinal variables (-1 to +1, shows the direction of
#'   the relationship). Shown by \code{summary()} only when both variables
#'   are ordered factors or numeric; for nominal variables its sign depends
#'   on the arbitrary category order. \code{goodman_gamma()} always
#'   computes it. Its absolute value is labelled with the same limits as
#'   Cramer's V.
#'
#' ## When to Use This
#'
#' Use chi-squared test when:
#' - Both variables are categorical (gender, region, education level, etc.)
#' - You want to know if they're related or independent
#' - You have at least 5 observations in most cells
#'
#' ## Reading the Frequency Tables
#'
#' - **Observed**: What you actually found in your data
#' - **Expected**: What you'd expect if variables were independent
#' - Large differences suggest a relationship exists
#'
#' ## Tips for Success
#'
#' - Check that most cells have at least 5 observations
#' - Use weights for population estimates
#' - Look at both significance (p-value) and strength (effect sizes)
#' - Consider using crosstab() for detailed percentage breakdowns
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#' 
#' # Basic chi-squared test for independence
#' survey_data %>% chi_square(gender, region)
#' 
#' # With weights
#' survey_data %>% chi_square(gender, education, weights = sampling_weight)
#' 
#' # Grouped analysis
#' survey_data %>% 
#'   group_by(region) %>% 
#'   chi_square(gender, employment)
#' 
#' # With continuity correction
#' survey_data %>% chi_square(gender, region, correct = TRUE)
#'
#' # --- Three-layer output ---
#' result <- chi_square(survey_data, gender, education)
#' result              # compact one-line overview
#' summary(result)     # full detailed output with all sections
#' summary(result, observed = FALSE, expected = FALSE)  # hide the tables
#'
#' @seealso
#' \code{\link[stats]{chisq.test}} for the base R chi-squared test.
#'
#' \code{\link{crosstab}} for detailed cross-tabulation tables.
#'
#' \code{\link{frequency}} for single-variable frequency tables.
#'
#' \code{\link{summary.chi_square}} for detailed output with toggleable sections.
#'
#' @references
#' Pearson, K. (1900). On the criterion that a given system of deviations from
#' the probable in the case of a correlated system of variables is such that it
#' can be reasonably supposed to have arisen from random sampling.
#' \emph{Philosophical Magazine}, 50(302), 157--175.
#'
#' Cramer, H. (1946). \emph{Mathematical Methods of Statistics}. Princeton
#' University Press.
#'
#' IBM Corp. (2023). IBM SPSS Statistics 29 Algorithms. IBM Corporation.
#'
#' @family hypothesis_tests
#' @export
chi_square <- function(data, ..., weights = NULL, correct = FALSE) {
  .check_required("data")
  .check_flag_args("correct", data)
  
  # Get data structure
  is_grouped <- inherits(data, "grouped_df")
  group_vars <- if (is_grouped) dplyr::group_vars(data) else NULL

  # Select variables using centralized helper
  vars <- .process_variables(data, ...)
  var_names <- names(vars)

  .check_two_vars(var_names, "chi_square")

  # Process weights using centralized helper
  weights_info <- .process_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name

  # Gamma is an ordinal measure: shown only when both variables are
  # ordinal (ordered factor) or numeric; for nominal variables its sign
  # depends on the arbitrary category order
  is_ordinal <- function(v) is.ordered(v) || (is.numeric(v) && !is.factor(v))
  ordinal <- is_ordinal(data[[var_names[1]]]) && is_ordinal(data[[var_names[2]]])

  # One test per data slice (the whole data or one group_by() group)
  run_slice <- function(slice, key = NULL) {
    w <- if (!is.null(w_name)) slice[[w_name]] else NULL
    .chi_square_one(slice[[var_names[1]]], slice[[var_names[2]]], w,
                    correct = correct, var_names = var_names, key = key)
  }

  if (is_grouped) {
    data_list <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)
    results_list <- lapply(seq_along(data_list), function(i) {
      key <- group_keys[i, , drop = FALSE]
      cbind(key, run_slice(data_list[[i]], key))
    })
    results_df <- do.call(rbind, results_list)
    rownames(results_df) <- NULL
  } else {
    results_df <- run_slice(data)
  }

  # Create result object
  result <- list(
    results = results_df,
    variables = var_names,
    weights = w_name,
    correct = correct,
    is_grouped = is_grouped,
    groups = group_vars,
    ordinal = ordinal
  )
  
  class(result) <- "chi_square"
  return(result)
}

#' Chi-square test and effect sizes for one data slice
#'
#' Builds the contingency table from the observed categories only (SPSS
#' CROSSTABS: empty factor levels, e.g. left over after filter(), are not
#' categories; with weights the cell counts are rounded as SPSS does and a
#' category whose rounded count is 0 is dropped). A table with fewer than
#' two rows or columns (constant variable) is not testable: the row is
#' returned with NA statistics, a `reason`, and a warning naming the
#' variables and group.
#'
#' @param v1,v2 The two variables (one slice)
#' @param w Weights or NULL
#' @param correct Yates continuity correction (2x2 only, as chisq.test)
#' @param var_names Names of the two variables
#' @param key One-row group key or NULL
#' @return One-row data frame
#' @noRd
.chi_square_one <- function(v1, v2, w, correct, var_names, key = NULL) {
  where <- .np_where(key)
  # observed categories, SPSS-rounded weighted cell counts
  tbl <- .np_crosstab(v1, v2, w, var_names)
  n <- sum(tbl)
  r <- nrow(tbl)
  c <- ncol(tbl)

  empty_row <- function(reason) {
    data.frame(
      chi_squared = NA_real_, df = NA_real_, p_value = NA_real_,
      n = n,
      pearson_chi_squared = NA_real_, pearson_p_value = NA_real_,
      continuity_correction = FALSE,
      observed = I(list(tbl)), expected = I(list(NULL)),
      residuals = I(list(NULL)),
      cramers_v = NA_real_, phi = NA_real_, gamma = NA_real_,
      contingency_c = NA_real_,
      table_rows = r, table_cols = c,
      phi_p_value = NA_real_, cramers_v_p_value = NA_real_,
      gamma_p_value = NA_real_,
      reason = reason,
      stringsAsFactors = FALSE
    )
  }

  if (r < 2 || c < 2) {
    one_cat <- var_names[c(r < 2, c < 2)]
    reason <- if (n == 0) {
      "no valid cases"
    } else {
      paste0(paste(one_cat, collapse = " and "),
             if (length(one_cat) == 1) " has" else " have",
             " only one observed category")
    }
    cli_warn(c(
      "Chi-squared test not computed for {.var {var_names[1]}} x {.var {var_names[2]}}{where}.",
      "x" = "{reason}."
    ))
    return(empty_row(reason))
  }

  test_result <- .chisq_test_quiet(tbl, correct = correct)
  chi_squared <- as.numeric(test_result$statistic)
  p_value <- test_result$p.value

  # SPSS reports the Pearson chi-square next to the continuity correction
  # (2x2 only) and derives Phi / Cramer's V and their significance from
  # the Pearson statistic, never from the corrected one.
  corrected <- isTRUE(correct) && r == 2 && c == 2
  if (corrected) {
    pearson <- .chisq_test_quiet(tbl, correct = FALSE)
    pearson_chi <- as.numeric(pearson$statistic)
    pearson_p <- pearson$p.value
  } else {
    pearson_chi <- chi_squared
    pearson_p <- p_value
  }

  # SPSS footnotes cells with an expected count below 5
  exp_tbl <- test_result$expected
  n_low <- sum(exp_tbl < 5)
  if (n_low > 0) {
    pct_low <- round(100 * n_low / length(exp_tbl), 1)
    cli_warn(
      "{n_low} cell{?s} ({pct_low}%){where} ha{?s/ve} expected count < 5. Chi-squared approximation may be unreliable.",
      class = "mariposa_low_expected"
    )
  }

  gam <- .goodman_gamma_stats(tbl)

  # Phi: sqrt(chi^2 / N); in a 2x2 table SPSS prints it with the sign of
  # the association (ad - bc), as the correlation of the two dichotomies
  phi_value <- sqrt(pearson_chi / n)
  if (r == 2 && c == 2) {
    phi_value <- phi_value * sign(tbl[1, 1] * tbl[2, 2] - tbl[1, 2] * tbl[2, 1])
  }

  data.frame(
    chi_squared = chi_squared,
    df = as.numeric(test_result$parameter),
    p_value = p_value,
    n = n,
    pearson_chi_squared = pearson_chi,
    pearson_p_value = pearson_p,
    continuity_correction = corrected,
    observed = I(list(test_result$observed)),
    expected = I(list(exp_tbl)),
    residuals = I(list(test_result$residuals)),
    # Phi and Cramer's V (and their p-value) from the Pearson chi-square
    cramers_v = sqrt(pearson_chi / (n * min(r - 1, c - 1))),
    phi = phi_value,
    gamma = gam$gamma,
    contingency_c = sqrt(pearson_chi / (pearson_chi + n)),
    table_rows = r,
    table_cols = c,
    phi_p_value = pearson_p,
    cramers_v_p_value = pearson_p,
    gamma_p_value = gam$p_value,
    reason = NA_character_,
    stringsAsFactors = FALSE
  )
}

#' chisq.test() without its "approximation may be incorrect" warning
#'
#' mariposa warns about expected counts below 5 itself (naming the cells,
#' in English); the base warning said the same again, translated under
#' non-English locales. Only that specific warning is muffled - matched
#' through R's own translation catalog, so it works in every locale.
#'
#' @param tbl Contingency table
#' @param correct Continuity correction flag passed to chisq.test()
#' @return The htest object
#' @noRd
.chisq_test_quiet <- function(tbl, correct) {
  approx_msg <- gettext("Chi-squared approximation may be incorrect",
                        domain = "R-stats")
  withCallingHandlers(
    stats::chisq.test(tbl, correct = correct),
    warning = function(w) {
      if (conditionMessage(w) %in%
          c(approx_msg, "Chi-squared approximation may be incorrect")) {
        invokeRestart("muffleWarning")
      }
    }
  )
}

#' Goodman and Kruskal's gamma with its ASE0-based p-value (SPSS)
#'
#' SPSS CROSSTABS algorithm: for every cell (i, j)
#'   C_ij = cases above-left + cases below-right (concordant with the cell)
#'   D_ij = cases above-right + cases below-left (discordant with the cell)
#'   P = sum n_ij C_ij, Q = sum n_ij D_ij  (each pair counted twice)
#'   gamma = (P - Q) / (P + Q)
#'   ASE0 = 2 / (P + Q) * sqrt(sum n_ij (C_ij - D_ij)^2 - (P - Q)^2 / N)
#' and the approximate significance is 2 * pnorm(-|gamma / ASE0|). The four
#' quadrant sums come from 2-D cumulative sums (O(r * c); the former
#' element-wise loop over `[.table` took ~50 s on age x income).
#'
#' @param obs_table Contingency table (rows and columns in category order)
#' @return list(gamma, p_value)
#' @noRd
.goodman_gamma_stats <- function(obs_table) {
  n <- matrix(as.numeric(obs_table), nrow = nrow(obs_table))
  r <- nrow(n)
  k <- ncol(n)
  rr <- r:1
  kk <- k:1

  # inclusive 2-D cumulative sum from the top-left corner
  cum2 <- function(m) {
    if (nrow(m) > 1) for (i in 2:nrow(m)) m[i, ] <- m[i, ] + m[i - 1, ]
    if (ncol(m) > 1) for (j in 2:ncol(m)) m[, j] <- m[, j] + m[, j - 1]
    m
  }
  # strictly above-left of each cell: the cumulative sum shifted by (1, 1)
  above_left <- function(m) {
    s <- cum2(m)
    out <- matrix(0, nrow(m), ncol(m))
    if (nrow(m) > 1 && ncol(m) > 1) {
      out[-1, -1] <- s[-nrow(m), -ncol(m), drop = FALSE]
    }
    out
  }

  C_mat <- above_left(n) +
    above_left(n[rr, kk, drop = FALSE])[rr, kk, drop = FALSE]  # below-right
  D_mat <- above_left(n[, kk, drop = FALSE])[, kk, drop = FALSE] +  # above-right
    above_left(n[rr, , drop = FALSE])[rr, , drop = FALSE]           # below-left

  P <- sum(n * C_mat)
  Q <- sum(n * D_mat)
  if ((P + Q) == 0) return(list(gamma = 0, p_value = NA_real_))

  gamma <- (P - Q) / (P + Q)
  inner <- sum(n * (C_mat - D_mat)^2) - (P - Q)^2 / sum(n)
  p_value <- if (inner > 0) {
    ase0 <- (2 / (P + Q)) * sqrt(inner)
    2 * stats::pnorm(-abs(gamma / ase0))
  } else {
    NA_real_
  }
  list(gamma = gamma, p_value = p_value)
}

# Helper functions for print method

#' Print chi-square effect sizes table
#' @param df Data frame containing effect size columns
#' @param i Row index to extract from
#' @param digits Number of decimal places
#' @noRd
.print_chi_effect_sizes <- function(df, i, digits, show_gamma = TRUE) {
  cramers_v <- df$cramers_v[i]
  if (is.na(cramers_v)) return(invisible(NULL))

  rows <- df$table_rows[i]
  cols <- df$table_cols[i]
  is_2x2 <- (rows == 2 && cols == 2)
  n <- df$n[i]

  # SPSS Symmetric Measures: Phi and Cramer's V for every table (Phi is
  # not bounded by 1 beyond 2x2, so it gets no verbal label there);
  # Gamma only for two ordinal variables.
  measure <- c("Phi", "Cramer's V", if (show_gamma) "Gamma")
  value <- c(df$phi[i], cramers_v, if (show_gamma) df$gamma[i])
  p <- c(df$phi_p_value[i], df$cramers_v_p_value[i],
         if (show_gamma) df$gamma_p_value[i])
  interp <- c(if (is_2x2) .interpret_phi(df$phi[i]) else "",
              .interpret_cramers_v(cramers_v),
              if (show_gamma) .interpret_gamma(df$gamma[i]))

  effect_table <- data.frame(
    Measure = measure,
    Value = value,
    p = p,
    stars = add_significance_stars(p),
    Interpretation = interp,
    stringsAsFactors = FALSE
  )

  cat("\nEffect Sizes:\n")
  print_stat_table(effect_table, digits = digits, indent = 0,
                   col_types = c(Value = "num"),
                   col_labels = c(p = "p value", stars = ""))
  print_line(sprintf("Table size: %d x %d | N = %s\n", as.integer(rows),
              as.integer(cols), fmt_int(n)))
  if (!show_gamma) {
    print_line("Note: Gamma is shown for two ordinal variables (ordered factor or numeric) only.\n")
  }
}

# One set of thresholds for the three measures of one table: Gamma had its
# own words and limits ("Moderate" from 0.1 on, below a "Small" Cramer's V)
.interpret_cramers_v <- function(v) {
  if (is.na(v)) return("-")
  v <- abs(v)
  if (v < 0.1) return("Negligible")
  if (v < 0.3) return("Small")
  if (v < 0.5) return("Medium")
  return("Large")
}

.interpret_phi <- .interpret_cramers_v
.interpret_gamma <- .interpret_cramers_v

#' Print chi-squared test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"chi_square"}.
#' Shows a one-line summary per test with test statistic, p-value,
#' effect size, and sample size.
#'
#' For the full detailed output, use \code{summary()}.
#'
#' @param x An object of class \code{"chi_square"} returned by
#'   \code{\link{chi_square}}.
#' @param digits Number of decimal places to display. Default is \code{3}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- chi_square(survey_data, gender, education)
#' result              # compact one-line overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print chi_square
print.chi_square <- function(x, digits = 3, ...) {
  weighted_tag <- if (!is.null(x$weights)) " [Weighted]" else ""
  var_label <- paste(x$variables[1], "x", x$variables[2])

  if (isTRUE(x$is_grouped)) {
    groups <- unique(x$results[x$groups])
    for (i in seq_len(nrow(groups))) {
      group_values <- groups[i, , drop = FALSE]
      group_label <- .format_group_label(group_values)
      print_line(sprintf("[%s]\n", group_label))

      # Find row matching this group
      group_row <- x$results
      for (g in names(group_values)) {
        group_row <- group_row[.group_match(group_row[[g]], group_values[[g]]), ]
      }
      for (j in seq_len(nrow(group_row))) {
        .print_chi_square_compact(group_row, j, var_label, weighted_tag, digits)
      }
    }
  } else {
    for (i in seq_len(nrow(x$results))) {
      .print_chi_square_compact(x$results, i, var_label, weighted_tag, digits)
    }
  }

  cat("Use summary() for detailed output.\n")
  invisible(x)
}

#' Print a compact one-line summary for a single chi-squared test
#' @param results Data frame with chi-squared results
#' @param i Row index
#' @param var_label Variable label string (e.g. "gender x region")
#' @param weighted_tag Weighted tag string (e.g. " \[Weighted\]" or "")
#' @param digits Number of decimal places
#' @noRd
.print_chi_square_compact <- function(results, i, var_label, weighted_tag, digits) {
  chi_val <- results$chi_squared[i]
  df_val  <- results$df[i]
  p_val   <- results$p_value[i]
  v_val   <- results$cramers_v[i]
  n_val   <- results$n[i]

  print_line(sprintf("Chi-Squared Test: %s%s\n", var_label, weighted_tag))

  if (is.na(chi_val)) {
    reason <- results$reason[i]
    print_line(sprintf("  not computed (%s)\n",
                if (is.null(reason) || is.na(reason)) "see warning" else reason))
    return(invisible(NULL))
  }

  cc_tag <- if (isTRUE(results$continuity_correction[i])) " (continuity-corrected)" else ""
  v_part <- if (!is.na(v_val)) {
    sprintf(", V = %s (%s)", fmt_num(v_val, digits),
            tolower(.interpret_cramers_v(v_val)))
  } else ""
  print_line(sprintf("  chi2(%s) = %s%s, %s%s, N = %s\n",
              formatC(as.integer(df_val), format = "d"),
              fmt_num(chi_val, digits), cc_tag,
              format_p_stars(p_val, digits), v_part,
              fmt_int(n_val)))
}

#' Summary method for chi-squared test results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including observed and expected frequency tables, test results, and
#' effect size measures.
#'
#' @param object A \code{chi_square} result object.
#' @param observed Logical. Show observed frequency table? (Default: TRUE)
#' @param expected Logical. Show expected frequency table? (Default: TRUE)
#' @param results Logical. Show chi-squared test results table? (Default: TRUE)
#' @param effect_sizes Logical. Show effect size measures? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.chi_square} object.
#'
#' @examples
#' result <- chi_square(survey_data, gender, education)
#' summary(result)
#' summary(result, expected = FALSE)
#'
#' @seealso \code{\link{chi_square}} for the main analysis function.
#' @export
#' @method summary chi_square
summary.chi_square <- function(object, observed = TRUE, expected = TRUE,
                               results = TRUE, effect_sizes = TRUE,
                               digits = 3, ...) {
  build_summary_object(
    object = object,
    show = list(observed = observed, expected = expected,
                results = results, effect_sizes = effect_sizes),
    digits = digits,
    class_name = "summary.chi_square"
  )
}

#' Print summary of chi-squared test results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a chi-squared test, with
#' sections controlled by the boolean parameters passed to
#' \code{\link{summary.chi_square}}.  Sections include cross-tabulation,
#' test results, and effect sizes (Cramer's V, Phi).
#'
#' @param x A \code{summary.chi_square} object created by
#'   \code{\link{summary.chi_square}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- chi_square(survey_data, gender, education)
#' summary(result)                          # all sections
#' summary(result, observed = FALSE) # hide the observed counts
#'
#' @seealso \code{\link{chi_square}} for the main analysis,
#'   \code{\link{summary.chi_square}} for summary options.
#' @export
#' @method print summary.chi_square
print.summary.chi_square <- function(x, ...) {
  digits <- x$digits

  # Header
  test_type <- get_standard_title("Chi-Squared Test of Independence", x$weights, "")
  print_header(test_type)

  # Resolve show toggles (default TRUE when called without summary object)
  show <- list(
    observed     = if (!is.null(x$show)) isTRUE(x$show$observed) else TRUE,
    expected     = if (!is.null(x$show)) isTRUE(x$show$expected) else TRUE,
    results      = if (!is.null(x$show)) isTRUE(x$show$results) else TRUE,
    effect_sizes = if (!is.null(x$show)) isTRUE(x$show$effect_sizes) else TRUE
  )

  cat("\n")
  test_info <- list(
    "Variables" = paste(x$variables[1], "x", x$variables[2]),
    "Grouped by" = if (isTRUE(x$is_grouped)) paste(x$groups, collapse = ", "),
    "Weights variable" = x$weights,
    "Continuity correction" = if (isTRUE(x$correct)) "Yates' correction applied (2x2 tables)" else NULL
  )
  print_info_section(test_info)
  # Objects from before the `ordinal` flag existed: keep showing gamma
  show_gamma <- !isFALSE(x$ordinal)

  if (!isTRUE(x$is_grouped)) {
    .print_chi_block(x$results, 1, digits, show, show_gamma)
  } else {
    for (i in seq_len(nrow(x$results))) {
      print_group_header(x$results[i, x$groups, drop = FALSE])
      .print_chi_block(x$results, i, digits, show, show_gamma)
    }
  }

  if (show$results || show$effect_sizes) {
    print_significance_legend()
  }

  invisible(x)
}

#' Print the tables of one chi-square test (one slice)
#' @param results Results data frame
#' @param i Row index
#' @param digits Decimal places
#' @param show Named list of section toggles
#' @noRd
.print_chi_block <- function(results, i, digits, show, show_gamma = TRUE) {
  obs <- results$observed[[i]]

  if (show$observed && !is.null(obs)) {
    cat("\nObserved Frequencies:\n")
    .print_chi_matrix(obs, digits = 0)
  }

  if (is.na(results$chi_squared[i])) {
    reason <- results$reason[i]
    print_line(sprintf("\nChi-squared test not computed (%s).\n",
                if (is.null(reason) || is.na(reason)) "see warning" else reason))
    return(invisible(NULL))
  }

  if (show$expected) {
    cat("\nExpected Frequencies:\n")
    .print_chi_matrix(results$expected[[i]], digits = digits)
  }

  if (show$results) {
    cat("\nChi-Squared Test Results:\n")
    corrected <- isTRUE(results$continuity_correction[i])
    pearson_chi <- if (corrected) results$pearson_chi_squared[i] else results$chi_squared[i]
    pearson_p <- if (corrected) results$pearson_p_value[i] else results$p_value[i]
    tab <- data.frame(
      Statistic = c("Pearson Chi-Square", if (corrected) "Continuity Correction"),
      Value = c(pearson_chi, if (corrected) results$chi_squared[i]),
      df = results$df[i],
      p = c(pearson_p, if (corrected) results$p_value[i]),
      stringsAsFactors = FALSE
    )
    tab$stars <- add_significance_stars(tab$p)
    print_stat_table(tab, digits = digits, indent = 0,
                     col_types = c(Value = "num", df = "int"),
                     col_labels = c(Statistic = "", p = "p value", stars = ""))
  }

  if (show$effect_sizes) {
    .print_chi_effect_sizes(results, i, digits, show_gamma = show_gamma)
  }
  invisible(NULL)
}

#' Print a contingency matrix with fixed decimals and full labels
#' @param mat Table/matrix with named dimnames
#' @param digits Decimals (0 for counts)
#' @noRd
.print_chi_matrix <- function(mat, digits) {
  vals <- unclass(mat)
  out <- matrix(formatC(as.numeric(vals), format = "f", digits = digits),
                nrow = nrow(vals), dimnames = dimnames(vals))
  print(out, quote = FALSE, right = TRUE)
}

# ---- phi(), cramers_v(), goodman_gamma() -------------------------------------

#' Effect Sizes for Contingency Tables
#'
#' @description
#' How strong is the relationship between two categorical variables?
#' \itemize{
#'   \item \code{phi()}: sqrt(chi-squared / N). In a 2x2 table signed like
#'     SPSS's Phi, negative when the first row goes with the second column;
#'     bounded by 1 only in 2x2 tables.
#'   \item \code{cramers_v()}: normalized to 0-1 for any table size.
#'   \item \code{goodman_gamma()}: for two ordinal variables, from -1 to +1.
#' }
#' As in SPSS, Phi and Cramer's V are computed for any table size. For the
#' full test output (chi-square statistic, frequencies, all effect sizes),
#' use \code{\link{chi_square}}.
#'
#' @param data Your survey data (a data frame or tibble)
#' @param ... Exactly two categorical variables, as in \code{chi_square()}
#'   (not used by \code{print()} and \code{summary()})
#' @param weights Optional survey weights. Give a column name (unquoted or as
#'   a string), an expression such as \code{sampling_weight * 2}, or a numeric
#'   vector with one weight per row.
#'
#' @return The effect size as a number (one named element per group for
#'   grouped data). It prints with its p-value and N, \code{summary()} shows
#'   the details, and in calculations it is a plain number.
#'
#' @details
#' ## Understanding the Results
#'
#' The absolute value is labelled as negligible (below 0.1), small (below
#' 0.3), medium (below 0.5) or large. Phi gets a label in 2x2 tables only.
#'
#' The p-value of Phi and Cramer's V is that of the Pearson chi-squared test;
#' a warning appears when expected counts below 5 make it unreliable. Gamma
#' has its own test, reported by SPSS as "Approximate Significance".
#'
#' @examples
#' data(survey_data)
#' phi(survey_data, gender, region)
#' cramers_v(survey_data, education, region)
#'
#' result <- goodman_gamma(survey_data, education, life_satisfaction)
#' result              # value, p-value and N
#' summary(result)     # detailed output
#' round(result, 2)    # a plain number in calculations
#'
#' @seealso \code{\link{chi_square}}
#' @family effect_sizes
#' @export
phi <- function(data, ..., weights = NULL) {
  .check_required("data")
  .check_dot_names(names(rlang::enquos(...)))
  .check_two_vars(names(suppressMessages(.process_variables(data, ...))), "phi")
  res <- chi_square(data, ..., weights = {{ weights }})
  .chi_effect_size(res, "phi")
}

#' @rdname phi
#' @export
cramers_v <- function(data, ..., weights = NULL) {
  .check_required("data")
  .check_dot_names(names(rlang::enquos(...)))
  .check_two_vars(names(suppressMessages(.process_variables(data, ...))), "cramers_v")
  res <- chi_square(data, ..., weights = {{ weights }})
  .chi_effect_size(res, "cramers_v")
}

#' @rdname phi
#' @export
goodman_gamma <- function(data, ..., weights = NULL) {
  .check_required("data")
  .check_dot_names(names(rlang::enquos(...)))
  .check_two_vars(names(suppressMessages(.process_variables(data, ...))), "goodman_gamma")
  # Neither Gamma nor its p-value uses the chi-squared approximation
  res <- withCallingHandlers(
    chi_square(data, ..., weights = {{ weights }}),
    mariposa_low_expected = function(w) invokeRestart("muffleWarning")
  )
  .chi_effect_size(res, "gamma")
}

#' chi_square() and its effect sizes need exactly two variables
#' @noRd
.check_two_vars <- function(var_names, fn, call = rlang::caller_env()) {
  if (length(var_names) == 2) return(invisible(TRUE))
  cli_abort(c(
    "{.fn {fn}} needs exactly two variables.",
    "x" = if (length(var_names) == 0) "None selected." else
      "Selected {length(var_names)}: {.var {var_names}}."
  ), call = call)
}

#' Effect size of a chi_square() result as a printable number
#'
#' A double (named by the group values for grouped input) that carries the
#' p-value, N and variables for its print() and summary() methods. Anything
#' computed from it is a plain number again: the p-value and N belong to the
#' original value only.
#'
#' @param res A chi_square result
#' @param measure "phi", "cramers_v" or "gamma"
#' @return Double of class "chi_effect_size"; attribute "result" is the list
#'   behind summary()
#' @noRd
.chi_effect_size <- function(res, measure) {
  df <- res$results
  out <- df[[measure]]
  if (isTRUE(res$is_grouped) && length(res$groups) > 0 && nrow(df) > 1) {
    label_cols <- intersect(res$groups, names(df))
    if (length(label_cols) > 0) {
      names(out) <- apply(df[label_cols], 1, paste, collapse = ":")
    }
  }
  results <- cbind(
    df[res$groups],
    data.frame(
      var1 = res$variables[1],
      var2 = res$variables[2],
      measure = .chi_effect_spec(measure)$label,
      value = df[[measure]],
      p_value = df[[paste0(measure, "_p_value")]],
      n = df$n,
      table_rows = df$table_rows,
      table_cols = df$table_cols,
      reason = df$reason,
      stringsAsFactors = FALSE
    )
  )
  structure(out, class = "chi_effect_size", result = list(
    results = results,
    measure = measure,
    variables = res$variables,
    weights = res$weights,
    is_grouped = res$is_grouped,
    groups = res$groups,
    ordinal = res$ordinal
  ))
}

#' Names and labels of the three measures
#' @noRd
.chi_effect_spec <- function(measure) {
  switch(measure,
    phi = list(title = "Phi", label = "Phi", symbol = "phi",
               test = "Pearson chi-square test"),
    cramers_v = list(title = "Cramer's V", label = "Cramer's V", symbol = "V",
                     test = "Pearson chi-square test"),
    gamma = list(title = "Goodman-Kruskal Gamma", label = "Gamma",
                 symbol = "gamma", test = "asymptotic test of Gamma")
  )
}

#' Verbal label of one effect size ("" for Phi beyond 2x2, where it can
#' exceed 1)
#' @noRd
.chi_effect_label <- function(measure, results, i) {
  if (measure == "phi" &&
      !(results$table_rows[i] == 2 && results$table_cols[i] == 2)) {
    return("")
  }
  .interpret_cramers_v(results$value[i])
}

#' The bare number behind a chi_effect_size (names kept)
#' @noRd
.plain_effect_size <- function(x) {
  nm <- names(x)
  attributes(x) <- NULL
  names(x) <- nm
  x
}

#' @export
Ops.chi_effect_size <- function(e1, e2) {
  f <- get(.Generic, mode = "function")
  if (inherits(e1, "chi_effect_size")) e1 <- .plain_effect_size(e1)
  if (missing(e2)) return(f(e1))
  if (inherits(e2, "chi_effect_size")) e2 <- .plain_effect_size(e2)
  f(e1, e2)
}

#' @export
Math.chi_effect_size <- function(x, ...) {
  get(.Generic, mode = "function")(.plain_effect_size(x), ...)
}

#' @export
`[.chi_effect_size` <- function(x, i) {
  .plain_effect_size(x)[i]
}

# dplyr combines the values of summarise() and bind_rows() with vctrs; the
# result is a plain double (registered in R/zzz.R)
.effect_size_ptype2 <- function(x, y, ...) double()
.effect_size_cast <- function(x, to, ...) as.double(x)

#' Print one effect size in the compact format
#' @noRd
.print_chi_effect_compact <- function(x, i, digits) {
  spec <- .chi_effect_spec(x$measure)
  r <- x$results
  print_line(sprintf("%s: %s%s\n", spec$title, paste(x$variables, collapse = " x "),
              .weights_tag(x)))
  if (is.na(r$value[i])) {
    print_line(sprintf("  not computed (%s)\n", .np_reason(r, i)))
    return(invisible(NULL))
  }
  label <- .chi_effect_label(x$measure, r, i)
  print_line(sprintf("  %s = %s%s, %s, N = %s\n", spec$symbol,
              fmt_num(r$value[i], digits),
              if (nzchar(label)) sprintf(" (%s)", tolower(label)) else "",
              format_p_stars(r$p_value[i], digits), fmt_int(r$n[i])))
}

#' @rdname phi
#' @param x,object An effect size returned by \code{phi()},
#'   \code{cramers_v()} or \code{goodman_gamma()}
#' @param digits Number of decimal places to display (Default: 3)
#' @export
#' @method print chi_effect_size
print.chi_effect_size <- function(x, digits = 3, ...) {
  res <- attr(x, "result")
  # A column of a data frame, recycled to its rows: plain numbers
  if (is.null(res) || length(x) != nrow(res$results)) {
    print(.plain_effect_size(x))
    return(invisible(x))
  }
  for (i in seq_along(x)) {
    if (isTRUE(res$is_grouped)) {
      print_line(sprintf("[%s]\n", .format_group_label(
        res$results[i, res$groups, drop = FALSE])))
    }
    .print_chi_effect_compact(res, i, digits)
  }
  print_summary_hint()
  invisible(x)
}

#' @rdname phi
#' @export
#' @method summary chi_effect_size
summary.chi_effect_size <- function(object, digits = 3, ...) {
  build_summary_object(attr(object, "result"), show = list(), digits = digits,
                       class_name = "summary.chi_effect_size")
}

#' @export
#' @method print summary.chi_effect_size
print.summary.chi_effect_size <- function(x, ...) {
  spec <- .chi_effect_spec(x$measure)
  r <- x$results
  print_header(get_standard_title(spec$title, x$weights, ""))
  cat("\n")
  print_info_section(list(
    "Variables" = paste(x$variables, collapse = " x "),
    "Grouped by" = if (isTRUE(x$is_grouped)) paste(x$groups, collapse = ", "),
    "Weights variable" = x$weights,
    "Significance" = spec$test
  ))

  labels <- vapply(seq_len(nrow(r)), function(i) {
    .chi_effect_label(x$measure, r, i)
  }, character(1))
  for (i in seq_len(nrow(r))) {
    if (isTRUE(x$is_grouped)) {
      print_group_header(r[i, x$groups, drop = FALSE])
    }
    cat("\n")
    if (is.na(r$value[i])) {
      print_line(sprintf("Not computed (%s).\n", .np_reason(r, i)))
      next
    }
    tab <- data.frame(
      Measure = spec$label,
      Value = r$value[i],
      p = r$p_value[i],
      stars = add_significance_stars(r$p_value[i]),
      N = fmt_int(r$n[i]),
      stringsAsFactors = FALSE
    )
    if (nzchar(labels[i])) tab$Interpretation <- labels[i]
    print_stat_table(tab, digits = x$digits, indent = 0,
                     col_types = c(Value = "num", N = "char"),
                     col_labels = c(p = "p value", stars = ""))
    print_line(sprintf("Table size: %d x %d\n", as.integer(r$table_rows[i]),
                as.integer(r$table_cols[i])))
  }

  if (any(nzchar(labels))) {
    print_line("\nInterpretation (absolute value): below 0.1 negligible, below 0.3 small,\n")
    cat("below 0.5 medium, from 0.5 large.\n")
  }
  if (x$measure == "gamma" && isFALSE(x$ordinal)) {
    print_line("\nNote: Gamma is meant for two ordinal variables; for nominal variables its\n")
    print_line("      sign and size depend on the order of the categories.\n")
  }
  print_significance_legend()
  invisible(x)
}
