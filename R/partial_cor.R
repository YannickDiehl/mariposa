#' Partial Correlation
#'
#' @description
#' \code{partial_cor()} computes partial correlations between variables
#' while controlling for one or more other variables — the SPSS
#' \code{PARTIAL CORR} procedure (Stata: \code{pcorr}). It answers the
#' question "how strongly are x and y related once the influence of the
#' control variables is removed?"
#'
#' @param data Your survey data (a data frame or tibble). If grouped
#'   (via \code{dplyr::group_by()}), separate partial correlations are
#'   computed per group (SPSS SPLIT FILE).
#' @param ... Variables to correlate (unquoted, supports tidyselect).
#'   At least two.
#' @param controls Control variable(s) to partial out (unquoted, supports
#'   tidyselect; SPSS \code{BY} list). At least one, must not overlap
#'   with the analysis variables.
#' @param weights Optional survey weights, treated as frequency weights
#'   matching SPSS \code{WEIGHT BY}. Give a column name (unquoted or as a
#'   string), an expression such as \code{sampling_weight * 2}, or a numeric
#'   vector with one weight per row.
#'
#' @return An object of class \code{"partial_cor"} whose
#'   \code{$correlations} tibble holds one row per variable pair (and
#'   group combination) with:
#' \describe{
#'   \item{partial_r}{Partial correlation controlling for the
#'     \code{controls}}
#'   \item{zero_order_r}{The ordinary (zero-order) Pearson correlation of
#'     the pair, for comparison — SPSS \code{/STATISTICS=CORR}}
#'   \item{df}{Degrees of freedom, n - 2 - k with k control variables
#'     (non-integer for weighted data)}
#'   \item{t_stat, p_value}{t-test of the partial correlation
#'     (two-tailed, the SPSS default)}
#'   \item{n}{Listwise-complete sample size (rounded weighted N when
#'     weighted)}
#' }
#'   For three or more analysis variables, \code{$matrices} additionally
#'   holds the full partial-correlation matrix per group.
#'
#' @details
#' ## Understanding the Output
#'
#' Comparing \code{partial_r} against \code{zero_order_r} tells you what
#' the controls contribute:
#' \itemize{
#'   \item \strong{Partial clearly smaller than zero-order}: much of the
#'     original association runs through the control variables
#'     (confounding or mediation).
#'   \item \strong{Partial similar to zero-order}: the association is
#'     largely independent of the controls.
#'   \item \strong{Partial larger than zero-order}: a suppressor
#'     situation — the controls masked part of the association.
#' }
#'
#' ## When to Use This
#'
#' \itemize{
#'   \item Check whether a bivariate correlation survives controlling for
#'     demographics (age, education, ...)
#'   \item Separate the direct association of two attitudes from what a
#'     shared cause explains
#' }
#'
#' For full multivariate control with several predictors, use
#' \code{\link{linear_regression}} instead.
#'
#' ## Technical Details
#'
#' Cases are deleted \strong{listwise} across the analysis and control
#' variables (SPSS \code{/MISSING=LISTWISE}, the PARTIAL CORR default).
#' The partial correlation is computed from the Pearson correlation
#' matrix of all variables via the inverse of the control-variable block;
#' the same Pearson formula as \code{\link{pearson_cor}} is used
#' throughout, so weighted results follow the SPSS frequency-weight
#' convention with unrounded \code{sum(w)} in df and test statistics.
#' Significance is two-tailed (the SPSS default).
#'
#' The statistics are checked against the equivalent computation from
#' regression residuals and are not compared with SPSS output (see the
#' SPSS compatibility vignette).
#'
#' @examples
#' library(dplyr)
#' data(survey_data)
#'
#' # Does the satisfaction-income correlation survive controlling for age?
#' partial_cor(survey_data, life_satisfaction, income, controls = age)
#'
#' # Several variables, several controls
#' partial_cor(survey_data, trust_government, trust_media, trust_science,
#'             controls = c(age, political_orientation))
#'
#' # Weighted (SPSS WEIGHT BY)
#' partial_cor(survey_data, life_satisfaction, income,
#'             controls = age, weights = sampling_weight)
#'
#' # Grouped (SPSS SPLIT FILE)
#' survey_data %>%
#'   group_by(gender) %>%
#'   partial_cor(life_satisfaction, income, controls = age)
#'
#' # --- Three-layer output ---
#' result <- partial_cor(survey_data, life_satisfaction, income, controls = age)
#' result              # compact overview
#' summary(result)     # full detailed output
#'
#' @seealso
#' \code{\link{pearson_cor}} for zero-order correlations.
#'
#' \code{\link{linear_regression}} for multivariate control.
#'
#' \code{\link{summary.partial_cor}} for detailed output.
#'
#' @family correlation
#' @export
partial_cor <- function(data, ..., controls, weights = NULL) {
  .check_required("data")
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame or tibble.")
  }

  vars <- .process_variables(data, ...)
  var_names <- names(vars)
  if (length(var_names) < 2) {
    cli_abort("At least two analysis variables must be specified.")
  }

  controls_quo <- rlang::enquo(controls)
  if (rlang::quo_is_missing(controls_quo) || rlang::quo_is_null(controls_quo)) {
    cli_abort(c(
      "{.arg controls} must specify at least one control variable.",
      i = "For correlations without controls, use {.fn pearson_cor}."
    ))
  }
  control_names <- .select_vars(
    data, controls_quo, "controls", max = Inf, min = 0L,
    expr_hint = "Create the control variable first, e.g. {.code data |> mutate(v = {txt})}, then use {.code controls = v}."
  )
  if (length(control_names) == 0) {
    cli_abort("{.arg controls} must specify at least one control variable.")
  }

  overlap <- intersect(var_names, control_names)
  if (length(overlap) > 0) {
    cli_abort("Variable(s) {.var {overlap}} cannot be both analysis and control variables.")
  }

  all_vars <- c(var_names, control_names)
  for (v in all_vars) {
    if (!is.numeric(data[[v]])) {
      cli_abort("Variable {.var {v}} is not numeric. {.fn partial_cor} requires numeric variables.")
    }
  }

  weights_info <- .process_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w_name <- weights_info$name

  is_grouped <- inherits(data, "grouped_df")

  if (is_grouped) {
    group_vars <- dplyr::group_vars(data)
    group_split <- dplyr::group_split(data)
    group_keys <- dplyr::group_keys(data)

    per_group <- lapply(seq_along(group_split), function(i) {
      .partial_cor_group(group_split[[i]], var_names, control_names, w_name,
                         .format_group_label(group_keys[i, , drop = FALSE]))
    })
    correlations <- do.call(rbind, lapply(seq_along(per_group), function(i) {
      cbind(group_keys[i, , drop = FALSE], per_group[[i]]$rows)
    }))
    correlations <- tibble::as_tibble(correlations)
    matrices <- lapply(per_group, function(g) g$matrix)
  } else {
    group_vars <- character(0)
    single <- .partial_cor_group(data, var_names, control_names, w_name)
    correlations <- single$rows
    matrices <- list(single$matrix)
  }

  structure(
    list(
      correlations = correlations,
      matrices = matrices,
      variables = var_names,
      controls = control_names,
      weights = w_name,
      is_grouped = is_grouped,
      group_vars = group_vars,
      group_keys = if (is_grouped) group_keys else NULL
    ),
    class = "partial_cor"
  )
}


#' Partial correlations for one data block
#' @noRd
.partial_cor_group <- function(data, var_names, control_names, w_name,
                               group_label = NULL) {
  all_vars <- c(var_names, control_names)
  k <- length(control_names)
  where <- if (!is.null(group_label)) paste0(" (", group_label, ")") else ""

  # Listwise deletion across analysis + control variables (SPSS
  # /MISSING=LISTWISE); zero-weight cases are excluded like in the
  # Pearson kernel.
  complete <- stats::complete.cases(data[, all_vars, drop = FALSE])
  w <- if (!is.null(w_name)) data[[w_name]] else NULL
  if (!is.null(w)) {
    complete <- complete & !is.na(w) & w > 0
    w <- w[complete]
  }
  data <- data[complete, , drop = FALSE]

  # Unrounded weighted N for df (Charter §5.1); rounded for display.
  n_eff <- if (!is.null(w)) sum(w) else nrow(data)
  n_display <- if (!is.null(w)) .round_count(n_eff) else nrow(data)

  # Pearson correlation matrix over all variables, using the same pair
  # kernel as pearson_cor() (single home of the weighted formula).
  p_all <- length(all_vars)
  R <- diag(1, p_all)
  dimnames(R) <- list(all_vars, all_vars)
  for (i in seq_len(p_all - 1)) {
    for (j in (i + 1):p_all) {
      pr <- .pearson_pair(data[[all_vars[i]]], data[[all_vars[j]]], w)
      R[i, j] <- R[j, i] <- pr$correlation
    }
  }

  # A constant variable (after listwise deletion) has no correlations: its
  # NA entries made the partial-correlation algebra crash with "missing
  # value where TRUE/FALSE needed"
  constant <- all_vars[vapply(all_vars, function(v) {
    length(unique(data[[v]][!is.na(data[[v]])])) < 2L
  }, logical(1))]
  if (length(constant) > 0) {
    cli_warn(c(
      "Partial correlations not computed{where}: no variance in {.var {constant}}.",
      i = "Constant variables (after listwise deletion) cannot be correlated or controlled for."
    ))
  }

  c_idx <- match(control_names, all_vars)
  Rcc <- R[c_idx, c_idx, drop = FALSE]
  Rcc_inv <- if (anyNA(Rcc)) NULL else tryCatch(solve(Rcc), error = function(e) NULL)
  if (is.null(Rcc_inv) && !anyNA(Rcc)) {
    cli_warn("Control-variable correlation matrix is singular{where}; partial correlations are NA.")
  }

  n_vars <- length(var_names)
  partial_mat <- diag(1, n_vars)
  dimnames(partial_mat) <- list(var_names, var_names)

  rows <- list()
  for (i in seq_len(n_vars - 1)) {
    for (j in (i + 1):n_vars) {
      r_xy <- R[var_names[i], var_names[j]]
      if (is.null(Rcc_inv) || is.na(r_xy)) {
        r_p <- NA_real_
      } else {
        b_i <- R[c_idx, var_names[i]]
        b_j <- R[c_idx, var_names[j]]
        num <- r_xy - as.numeric(t(b_i) %*% Rcc_inv %*% b_j)
        den_i <- 1 - as.numeric(t(b_i) %*% Rcc_inv %*% b_i)
        den_j <- 1 - as.numeric(t(b_j) %*% Rcc_inv %*% b_j)
        r_p <- if (is.finite(num) && is.finite(den_i) && is.finite(den_j) &&
                   den_i > 0 && den_j > 0) {
          num / sqrt(den_i * den_j)
        } else {
          NA_real_
        }
      }
      partial_mat[i, j] <- partial_mat[j, i] <- r_p

      df <- n_eff - 2 - k
      if (!is.na(r_p) && df > 0 && abs(r_p) < 1) {
        t_stat <- r_p * sqrt(df / (1 - r_p^2))
        p_value <- 2 * stats::pt(abs(t_stat), df = df, lower.tail = FALSE)
      } else {
        t_stat <- NA_real_
        p_value <- NA_real_
      }

      rows[[length(rows) + 1]] <- tibble::tibble(
        var1 = var_names[i],
        var2 = var_names[j],
        partial_r = r_p,
        zero_order_r = r_xy,
        df = df,
        t_stat = t_stat,
        p_value = p_value,
        n = n_display
      )
    }
  }

  list(rows = do.call(rbind, rows), matrix = partial_mat)
}


# ============================================================================
# COMPACT PRINT METHOD
# ============================================================================

#' Print partial correlation results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"partial_cor"}:
#' one line per variable pair with the partial correlation, p-value, and
#' the zero-order correlation for comparison.
#'
#' @param x An object of class \code{"partial_cor"} returned by
#'   \code{\link{partial_cor}}.
#' @param digits Number of decimal places (default: 3).
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- partial_cor(survey_data, life_satisfaction, income, controls = age)
#' result              # compact overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print partial_cor
print.partial_cor <- function(x, digits = 3, ...) {
  weighted_tag <- if (!is.null(x$weights)) " [Weighted]" else ""
  print_line(sprintf("Partial Correlation: %s | controlling for %s%s\n",
              paste(x$variables, collapse = ", "),
              paste(x$controls, collapse = ", "),
              weighted_tag))

  print_rows <- function(corrs) {
    texts <- vapply(seq_len(nrow(corrs)), function(i) {
      r <- corrs[i, ]
      stat <- if (is.na(r$partial_r)) {
        "partial r not computed (no variance or too few cases)"
      } else {
        sprintf("partial r = %.*f, %s (zero-order r = %.*f)",
                digits, r$partial_r, format_p_stars(r$p_value, digits),
                digits, r$zero_order_r)
      }
      paste0(stat, ", N = ", .fmt_n(r$n))
    }, character(1))
    print_labelled_lines(paste0(corrs$var1, " x ", corrs$var2, ":"), texts)
  }

  if (x$is_grouped) {
    groups <- unique(x$correlations[x$group_vars])
    for (gi in seq_len(nrow(groups))) {
      gv <- groups[gi, , drop = FALSE]
      print_line(sprintf("[%s]\n", .format_group_label(gv)))
      corrs <- x$correlations
      for (g in names(gv)) corrs <- corrs[.group_match(corrs[[g]], gv[[g]]), ]
      print_rows(corrs)
    }
  } else {
    print_rows(x$correlations)
  }

  cat("Use summary() for detailed output.\n")
  invisible(x)
}


# ============================================================================
# SUMMARY METHOD
# ============================================================================

#' Summary method for partial correlation results
#'
#' @description
#' Creates a summary object that produces detailed output when printed:
#' the pairwise partial-correlation table (with zero-order comparison,
#' df, t, and p) and — for three or more variables — the
#' partial-correlation matrix.
#'
#' @param object A \code{partial_cor} result object.
#' @param pairwise Logical. Show the pairwise results table? (Default: TRUE)
#' @param matrix Logical. Show the partial-correlation matrix (three or
#'   more analysis variables)? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.partial_cor} object.
#'
#' @examples
#' result <- partial_cor(survey_data, trust_government, trust_media,
#'                       trust_science, controls = age)
#' summary(result)
#' summary(result, matrix = FALSE)
#'
#' @seealso \code{\link{partial_cor}} for the main analysis function.
#' @export
#' @method summary partial_cor
summary.partial_cor <- function(object, pairwise = TRUE, matrix = TRUE,
                                digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(pairwise = pairwise, matrix = matrix),
    digits     = digits,
    class_name = "summary.partial_cor"
  )
}


#' Print summary of partial correlation results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a
#' \code{\link{partial_cor}} result, with sections controlled by the
#' boolean parameters passed to \code{\link{summary.partial_cor}}.
#'
#' @param x A \code{summary.partial_cor} object created by
#'   \code{\link{summary.partial_cor}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- partial_cor(survey_data, life_satisfaction, income, controls = age)
#' summary(result)
#'
#' @seealso \code{\link{partial_cor}} for the main analysis,
#'   \code{\link{summary.partial_cor}} for summary options.
#' @export
#' @method print summary.partial_cor
print.summary.partial_cor <- function(x, ...) {
  digits <- x$digits %||% 3
  show_pairwise <- isTRUE(x$show$pairwise)
  show_matrix <- isTRUE(x$show$matrix) && length(x$variables) > 2

  print_header(get_standard_title("Partial Correlation", x$weights, "Results"))

  info <- list(
    "Variables" = .info_list("Variables", x$variables),
    "Controlling for" = paste(x$controls, collapse = ", "),
    "Weights variable" = x$weights,
    "Missing" = "Listwise deletion"
  )
  if (x$is_grouped) {
    info[["Grouped by"]] <- paste(x$group_vars, collapse = ", ")
  }
  print_info_section(info)

  stat_cols <- c("var1", "var2", "partial_r", "zero_order_r", "df",
                 "t_stat", "p_value", "n")
  labels <- c(var1 = "Variable 1", var2 = "Variable 2",
              partial_r = "Partial r", zero_order_r = "Zero-order r",
              t_stat = "t", p_value = "p", n = "N", sig = "")

  print_block <- function(corrs, matrix_idx) {
    if (show_matrix) {
      pmat <- x$matrices[[matrix_idx]]
      # p-values of the pairs, for the significance flags in the matrix
      p_mat <- matrix(NA_real_, nrow(pmat), ncol(pmat),
                      dimnames = dimnames(pmat))
      p_mat[cbind(corrs$var1, corrs$var2)] <- corrs$p_value
      p_mat[cbind(corrs$var2, corrs$var1)] <- corrs$p_value
      .print_cor_matrix_fit(pmat, "Partial Correlation Matrix:",
                            type = "correlation", digits = digits,
                            p_mat = p_mat)
    }
    if (show_pairwise) {
      cat("\nPairwise Results:\n")
      df <- as.data.frame(corrs[stat_cols])
      # counts as text: a weighted N can exceed the integer range
      df$n <- .fmt_n(df$n)
      df$sig <- add_significance_stars(df$p_value)
      print_stat_table(df, digits = digits, col_labels = labels)
    }
  }

  if (x$is_grouped) {
    groups <- unique(x$correlations[x$group_vars])
    for (gi in seq_len(nrow(groups))) {
      print_group_header(groups[gi, , drop = FALSE])
      corrs <- x$correlations
      for (g in names(groups)) corrs <- corrs[.group_match(corrs[[g]], groups[[g]][gi]), ]
      print_block(corrs, gi)
    }
  } else {
    print_block(x$correlations, 1)
  }

  if (show_pairwise) {
    print_significance_legend(TRUE)
  }
  invisible(x)
}
