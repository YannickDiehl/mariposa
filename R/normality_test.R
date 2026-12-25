#' Test Variables for Normality
#'
#' @description
#' \code{normality_test()} checks whether numeric variables follow a normal
#' distribution, producing the two tests SPSS prints in its EXAMINE
#' "Tests of Normality" table:
#' \itemize{
#'   \item \strong{Kolmogorov-Smirnov} with Lilliefors significance
#'     correction (the "Kolmogorov-Smirnov(a)" column in SPSS)
#'   \item \strong{Shapiro-Wilk} (computed for n between 3 and 5000,
#'     matching the SPSS convention)
#' }
#'
#' Use it before a t-test, ANOVA, or Pearson correlation to check the
#' normality assumption, together with \code{\link{levene_test}} for the
#' equal-variances assumption.
#'
#' @param data Your survey data (a data frame or tibble). If grouped
#'   (via \code{dplyr::group_by()}), the tests are run separately per
#'   group — matching SPSS \code{EXAMINE ... BY factor}.
#' @param ... Variables to test (unquoted, supports tidyselect). All
#'   selected variables must be numeric.
#' @param missing How to handle missing values. \code{"listwise"} (the
#'   default, as SPSS \code{EXAMINE}) tests every variable on the cases
#'   that have valid values on all selected variables. \code{"pairwise"}
#'   tests each variable on all of its own valid values (SPSS
#'   \code{/MISSING=PAIRWISE}).
#'
#' @return An object of class \code{"normality_test"} whose \code{$results}
#'   tibble holds one row per variable (and group combination) with:
#' \describe{
#'   \item{n}{Number of valid cases (with \code{missing = "listwise"}
#'     the cases valid on all selected variables)}
#'   \item{n_missing}{Number of excluded cases (SPSS Case Processing
#'     Summary)}
#'   \item{ks_statistic, ks_df, ks_p}{Kolmogorov-Smirnov statistic with
#'     Lilliefors-corrected p-value (Dallal-Wilkinson approximation);
#'     df equals n as in SPSS. Above .200 SPSS prints .200 as a lower
#'     bound of the true significance; \code{print()} and \code{summary()}
#'     do the same, the result keeps the computed value}
#'   \item{shapiro_w, shapiro_p}{Shapiro-Wilk W and p-value
#'     (\code{NA} when n < 3 or n > 5000)}
#' }
#'
#' @details
#' ## Understanding the Output
#'
#' For both tests the null hypothesis is "the variable is normally
#' distributed":
#' \itemize{
#'   \item \strong{p >= 0.05}: No significant deviation from normality
#'     detected.
#'   \item \strong{p < 0.05}: The variable deviates significantly from a
#'     normal distribution.
#' }
#'
#' With large survey samples these tests flag even tiny, practically
#' irrelevant deviations. Combine them with the skewness and kurtosis
#' from \code{\link{describe}} before deciding against a parametric test.
#'
#' ## When to Use This
#'
#' \itemize{
#'   \item Before \code{\link{t_test}}, \code{\link{oneway_anova}}, or
#'     \code{\link{pearson_cor}} to check the normality assumption
#'   \item Grouped (via \code{group_by()}) to check normality \emph{within}
#'     each comparison group — the form of the assumption that actually
#'     matters for group comparisons
#' }
#'
#' If normality is clearly violated, consider the rank-based
#' alternatives: \code{\link{mann_whitney}}, \code{\link{kruskal_wallis}},
#' or \code{\link{spearman_rho}}.
#'
#' ## Technical Details
#'
#' The Lilliefors-corrected p-value uses the Dallal-Wilkinson (1986)
#' approximation, the same correction SPSS applies in EXAMINE
#' ("Lilliefors Significance Correction"). Shapiro-Wilk uses
#' \code{stats::shapiro.test()} and is reported for 3 <= n <= 5000,
#' as in SPSS.
#'
#' As SPSS EXAMINE does by default, cases with a missing value on any of
#' the selected variables are excluded from all tests (listwise), so every
#' variable is tested on the same cases. Use \code{missing = "pairwise"}
#' to test each variable on all of its own valid values. In grouped data
#' the exclusion applies within each group.
#'
#' \strong{Weights}: \code{normality_test()} deliberately takes no
#' \code{weights} argument. Normality checks are a diagnostic of the
#' \emph{sample} distribution, and neither Shapiro-Wilk nor the
#' Lilliefors correction has a well-defined fractional-frequency-weight
#' form. Run the test on the unweighted sample.
#'
#' The results reproduce the SPSS EXAMINE "Tests of Normality" table (see
#' the SPSS compatibility vignette).
#'
#' @examples
#' library(dplyr)
#' data(survey_data)
#'
#' # Test a single variable
#' normality_test(survey_data, age)
#'
#' # Several variables at once (cases valid on all three, as in SPSS)
#' normality_test(survey_data, age, income, life_satisfaction)
#'
#' # Each variable on all of its own valid values
#' normality_test(survey_data, age, income, life_satisfaction,
#'                missing = "pairwise")
#'
#' # Within comparison groups (SPSS: EXAMINE ... BY gender)
#' survey_data %>%
#'   group_by(gender) %>%
#'   normality_test(age, income)
#'
#' # --- Three-layer output ---
#' result <- normality_test(survey_data, age, income)
#' result              # compact overview
#' summary(result)     # full SPSS-style table
#'
#' @references
#' Dallal, G. E., & Wilkinson, L. (1986). An analytic approximation to the
#' distribution of Lilliefors's test statistic for normality.
#' \emph{The American Statistician}, 40(4), 294-296.
#'
#' @seealso
#' \code{\link{levene_test}} for the equal-variances assumption.
#'
#' \code{\link{describe}} for skewness and kurtosis.
#'
#' \code{\link{summary.normality_test}} for detailed output.
#'
#' @family descriptive
#' @export
normality_test <- function(data, ..., missing = c("listwise", "pairwise")) {
  .check_required("data")
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame or tibble.")
  }
  if (identical(missing, c("listwise", "pairwise"))) missing <- "listwise"
  missing <- .efa_match_choice(missing, c("listwise", "pairwise"), "missing")

  # weights = / group = would be taken as tidyselect renames and fail with
  # "Variable weights is not numeric"
  dot_names <- names(rlang::enquos(...))
  if (any(c("weights", "weight") %in% dot_names)) {
    cli_abort(c(
      "{.fn normality_test} does not take weights.",
      "i" = "Like SPSS EXAMINE (Tests of Normality) the tests are unweighted by design."
    ))
  }
  if ("group" %in% dot_names) {
    cli_abort(c(
      "{.fn normality_test} has no {.arg group} argument.",
      "i" = "To test within groups use {.code data |> group_by(group) |> normality_test(variable)}."
    ))
  }

  vars <- .process_variables(data, ...)
  data <- .ensure_tagged_na_format(data)
  var_names <- names(vars)

  for (v in var_names) {
    if (!is.numeric(data[[v]])) {
      cli_abort("Variable {.var {v}} is not numeric. {.fn normality_test} requires numeric variables.")
    }
  }

  is_grouped <- inherits(data, "grouped_df")

  if (is_grouped) {
    group_vars <- dplyr::group_vars(data)
    group_split <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)

    results <- do.call(rbind, lapply(seq_along(group_split), function(i) {
      rows <- .normality_rows(group_split[[i]], var_names,
                              group_keys[i, , drop = FALSE], missing)
      cbind(group_keys[i, , drop = FALSE], rows)
    }))
    results <- tibble::as_tibble(results)
  } else {
    group_vars <- character(0)
    results <- .normality_rows(data, var_names, missing = missing)
  }

  structure(
    list(
      results = results,
      variables = var_names,
      group_vars = group_vars,
      is_grouped = is_grouped,
      missing = missing
    ),
    class = "normality_test"
  )
}


#' Compute the per-variable normality-test rows for one data block
#' @noRd
.normality_rows <- function(data, var_names, group_info = NULL,
                            missing = "listwise") {
  # SPSS EXAMINE default /MISSING=LISTWISE: the cases valid on every
  # selected variable (SPSS 32: N = 2115 for age, income and
  # life_satisfaction, not 2500 / 2186 / 2421)
  keep <- if (identical(missing, "listwise")) {
    stats::complete.cases(lapply(var_names, function(v) .plain_numeric(data[[v]])))
  } else {
    rep(TRUE, nrow(data))
  }
  rows <- lapply(var_names, function(v) {
    x <- .plain_numeric(data[[v]])[keep]
    x <- x[!is.na(x)]
    n <- length(x)

    ks_stat <- ks_p <- sw_w <- sw_p <- NA_real_

    # Neither test is defined for fewer than 3 values or a constant
    # variable: say so (naming variable and group) instead of silent NAs
    reason <- .dv_degenerate_reason(x)
    if (is.null(reason) && n < 3) {
      reason <- sprintf("too few valid values (n = %d)", n)
    }
    if (!is.null(reason)) {
      .warn_not_computed("normality_test", v, reason, group_info)
    }

    if (is.null(reason) && n >= 4 && stats::sd(x) > 0) {
      ks <- .lilliefors_test(x)
      ks_stat <- ks$statistic
      ks_p <- ks$p
    }
    if (is.null(reason) && n >= 3 && n <= 5000 && stats::sd(x) > 0) {
      sw <- tryCatch(stats::shapiro.test(x), error = function(e) NULL)
      if (!is.null(sw)) {
        sw_w <- unname(sw$statistic)
        sw_p <- sw$p.value
      }
    }

    tibble::tibble(
      Variable = v,
      n = n,
      n_missing = nrow(data) - n,
      ks_statistic = ks_stat,
      ks_df = n,
      ks_p = ks_p,
      shapiro_w = sw_w,
      shapiro_p = sw_p,
      note = reason %||% NA_character_
    )
  })
  do.call(rbind, rows)
}


#' Kolmogorov-Smirnov test with Lilliefors significance correction
#'
#' Statistic: KS distance of the standardized sample against N(0, 1) with
#' estimated parameters. p-value: Dallal-Wilkinson (1986) analytic
#' approximation, the same correction SPSS EXAMINE reports as
#' "Lilliefors Significance Correction".
#' @noRd
.lilliefors_test <- function(x) {
  x <- sort(x)
  n <- length(x)
  p <- stats::pnorm((x - mean(x)) / stats::sd(x))
  D_plus <- max(seq_len(n) / n - p)
  D_minus <- max(p - (seq_len(n) - 1) / n)
  K <- max(D_plus, D_minus)

  # Dallal-Wilkinson (1986) approximation; for n > 100 the statistic is
  # rescaled to the n = 100 reference as published.
  if (n <= 100) {
    Kd <- K
    nd <- n
  } else {
    Kd <- K * (n / 100)^0.49
    nd <- 100
  }
  pvalue <- exp(-7.01256 * Kd^2 * (nd + 2.78019) +
                  2.99587 * Kd * sqrt(nd + 2.78019) -
                  0.122119 + 0.974598 / sqrt(nd) + 1.67997 / nd)

  # The approximation is accurate for p <= 0.1; above that, use the
  # Stephens (1974) modified-statistic polynomial (as in nortest).
  if (pvalue > 0.1) {
    KK <- (sqrt(n) - 0.01 + 0.85 / sqrt(n)) * K
    pvalue <- if (KK <= 0.302) {
      1
    } else if (KK <= 0.5) {
      2.76773 - 19.828315 * KK + 80.709644 * KK^2 -
        138.55152 * KK^3 + 81.218052 * KK^4
    } else if (KK <= 0.9) {
      -4.901232 + 40.662806 * KK - 97.490286 * KK^2 +
        94.029866 * KK^3 - 32.355711 * KK^4
    } else if (KK <= 1.31) {
      6.198765 - 19.558097 * KK + 23.186922 * KK^2 -
        12.234627 * KK^3 + 2.423045 * KK^4
    } else {
      0
    }
  }

  list(statistic = K, p = min(max(pvalue, 0), 1))
}


# ============================================================================
# COMPACT PRINT METHOD
# ============================================================================

#' Print normality test results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"normality_test"}.
#' Shows one line per variable with both test results; grouped analyses
#' show these lines under a \code{[group]} line for every group.
#'
#' @param x An object of class \code{"normality_test"} returned by
#'   \code{\link{normality_test}}.
#' @param digits Number of decimal places. (Default: 3)
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- normality_test(survey_data, age, income)
#' result              # compact overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print normality_test
print.normality_test <- function(x, digits = 3, ...) {
  grouped <- isTRUE(x$is_grouped)
  print_line(sprintf("Normality Tests: %s%s\n", paste(x$variables, collapse = ", "),
              if (grouped) sprintf(" [Grouped: %s]",
                                   paste(x$group_vars, collapse = ", ")) else ""))

  # One line per variable; grouped results under a "[group]" line, as in
  # the other compact prints (it showed only the number of groups)
  for_each_group(x$results, if (grouped) x$group_vars, function(rows, key) {
    if (!is.null(key)) print_line(sprintf("[%s]\n", .format_group_label(key)))
    .print_normality_lines(rows, digits)
  }, header = FALSE)

  cat("Use summary() for detailed output.\n")
  invisible(x)
}

#' Lilliefors p for display: SPSS prints .200 as a lower bound above .200
#' @noRd
.lilliefors_p_compact <- function(p, digits = 3) {
  if (!is.na(p) && p > 0.2) {
    return(sprintf("p >= %s", formatC(0.2, format = "f", digits = digits)))
  }
  format_p_compact(p, digits)
}

#' Compact normality lines, one per variable
#' @noRd
.print_normality_lines <- function(rows, digits = 3) {
  for (i in seq_len(nrow(rows))) {
    r <- rows[i, ]
    if ("note" %in% names(r) && !is.na(r$note)) {
      print_line(sprintf("  %s: not computed (%s)\n", r$Variable, r$note))
      next
    }
    sw_str <- if (is.na(r$shapiro_w)) {
      "Shapiro-Wilk n/a"
    } else {
      sprintf("Shapiro-Wilk W = %s, %s", fmt_num(r$shapiro_w, digits),
              format_p_compact(r$shapiro_p, digits))
    }
    ks_str <- if (is.na(r$ks_statistic)) {
      "KS n/a"
    } else {
      sprintf("KS = %s, %s", fmt_num(r$ks_statistic, digits),
              .lilliefors_p_compact(r$ks_p, digits))
    }
    print_line(sprintf("  %s: %s; %s (n = %s)\n", r$Variable, ks_str, sw_str,
                fmt_int(r$n)))
  }
  invisible(NULL)
}


# ============================================================================
# SUMMARY METHOD
# ============================================================================

#' Summary method for normality test results
#'
#' @description
#' Creates a summary object that produces the detailed SPSS-style
#' "Tests of Normality" table when printed.
#'
#' @param object A \code{normality_test} result object.
#' @param tests Logical. Show the tests-of-normality table? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.normality_test} object.
#'
#' @examples
#' result <- normality_test(survey_data, age, income)
#' summary(result)
#'
#' @seealso \code{\link{normality_test}} for the main analysis function.
#' @export
#' @method summary normality_test
summary.normality_test <- function(object, tests = TRUE, digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(tests = tests),
    digits     = digits,
    class_name = "summary.normality_test"
  )
}


#' Print summary of normality test results (detailed output)
#'
#' @description
#' Displays the SPSS-style "Tests of Normality" table (Kolmogorov-Smirnov
#' with Lilliefors correction, Shapiro-Wilk) for a
#' \code{\link{normality_test}} result, per group for grouped data.
#'
#' @param x A \code{summary.normality_test} object created by
#'   \code{\link{summary.normality_test}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- normality_test(survey_data, age, income)
#' summary(result)
#'
#' @seealso \code{\link{normality_test}} for the main analysis,
#'   \code{\link{summary.normality_test}} for summary options.
#' @export
#' @method print summary.normality_test
print.summary.normality_test <- function(x, ...) {
  digits <- x$digits %||% 3

  print_header(get_standard_title("Normality Tests", NULL, "Results"))

  info <- list(
    "Variables" = paste(x$variables, collapse = ", "),
    "Missing values" = if (identical(x$missing, "pairwise")) {
      "excluded per variable (pairwise)"
    } else {
      "excluded listwise (cases valid on all variables)"
    }
  )
  if (x$is_grouped) {
    info[["Grouped by"]] <- paste(x$group_vars, collapse = ", ")
  }
  print_info_section(info)

  if (isTRUE(x$show$tests)) {
    # Display-width padding keeps variable names with umlauts aligned
    # SPSS prints a Lilliefors p above .200 as .200 with the footnote
    # "This is a lower bound of the true significance."
    lower_bound <- !is.na(x$results$ks_p) & x$results$ks_p > 0.2
    ks_p_txt <- function(p) {
      ifelse(!is.na(p) & p > 0.2,
             paste0(fmt_p(0.2, digits), "*"), fmt_p(p, digits))
    }
    table_for <- function(rows) {
      .print_table_utf8(data.frame(
        Variable = rows$Variable,
        KS = fmt_num(rows$ks_statistic, digits),
        df = formatC(rows$ks_df, format = "d"),
        KS_p = ks_p_txt(rows$ks_p),
        W = fmt_num(rows$shapiro_w, digits),
        W_p = fmt_p(rows$shapiro_p, digits),
        stringsAsFactors = FALSE
      ), col_labels = c(KS_p = "KS p", W_p = "W p"))
    }

    cat("\nTests of Normality\n")
    if (x$is_grouped) {
      for_each_group(x$results, x$group_vars, function(rows, group_values) {
        cat("\n")
        table_for(rows)
      })
    } else {
      table_for(x$results)
    }

    print_line("\nKS = Kolmogorov-Smirnov statistic with Lilliefors significance correction.\n")
    if (any(lower_bound)) {
      print_line("* This is a lower bound of the true significance.\n")
    }
    print_line("W = Shapiro-Wilk statistic (computed for 3 <= n <= 5000, as in SPSS).\n")
    print_line("p < 0.05 indicates a significant deviation from normality.\n")
  }

  invisible(x)
}
