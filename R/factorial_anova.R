
#' Compare Groups Across Multiple Factors: Factorial ANOVA
#'
#' @description
#' \code{factorial_anova()} tests whether group means differ across two or more
#' factors simultaneously, including their interactions. It performs a factorial
#' (two-way, three-way) ANOVA using Type III Sum of Squares, matching SPSS
#' UNIANOVA output.
#'
#' Think of it as:
#' - Testing multiple grouping variables at once
#' - Detecting interaction effects (do factor combinations matter?)
#' - An extension of one-way ANOVA to multiple factors
#'
#' The test tells you:
#' - Whether each factor has a main effect on the outcome
#' - Whether factors interact (the effect of one depends on the other)
#' - How much variance each factor explains (partial eta squared)
#'
#' @param data Your survey data (a data frame or tibble)
#' @param dv The numeric dependent variable to analyze (unquoted)
#' @param between Character vector or unquoted variable names specifying the
#'   between-subjects factors (2-3 factors). These must be categorical variables
#'   (factor, character, or labelled numeric).
#' @param weights Optional survey weights for population-representative
#'   results. Give a column name (unquoted or as a string), an expression such
#'   as \code{sampling_weight * 2}, or a numeric vector with one weight per row.
#'   As in SPSS UNIANOVA under \code{WEIGHT BY}, each case weight is rounded
#'   to a whole number and counted as a frequency (see Details).
#' @param ss_type Deprecated; only 3 (Type III, the SPSS default) is
#'   implemented. Passing 2 issues a warning and computes Type III.
#'
#' @return An object of class \code{"factorial_anova"} containing:
#' \describe{
#'   \item{anova_table}{Tibble with Source, SS, df, MS, F, p, Partial Eta Squared}
#'   \item{descriptives}{Tibble with cell means, SDs, and Ns for each factor
#'     combination (with weights: weighted means and SDs, N = sum of the
#'     rounded weights)}
#'   \item{levene_test}{Tibble with Levene's test results (F, df1, df2, p)}
#'   \item{r_squared}{R-squared and Adjusted R-squared}
#'   \item{model}{The underlying \code{lm} model (with weights: fitted
#'     with the rounded case weights)}
#'   \item{call_info}{List with metadata (dv, factors, weighted, n_total, n_missing)}
#' }
#'   Use \code{summary()} for the full SPSS-style output with toggleable sections.
#'   For data grouped with \code{group_by()}, one ANOVA is computed per group:
#'   the tables carry the group keys as leading columns, \code{group_results}
#'   holds the complete result of each group (\code{NULL}, with a warning, for
#'   a group that cannot be analysed), and \code{print()}, \code{summary()},
#'   \code{tukey_test()}, \code{scheffe_test()} and \code{levene_test()} report
#'   per group.
#'
#' @details
#' ## Understanding the Results
#'
#' **Main Effects**: Does each factor independently affect the outcome?
#' - Significant main effect = group means differ for that factor
#' - Example: Education affects income regardless of gender
#'
#' **Interaction Effects**: Does the effect of one factor depend on another?
#' - Significant interaction = the pattern differs across factor combinations
#' - Example: The gender gap in income varies by education level
#'
#' **Partial Eta Squared** (Effect Size):
#' \itemize{
#'   \item Less than 0.01: Negligible
#'   \item 0.01 to 0.06: Small
#'   \item 0.06 to 0.14: Medium
#'   \item 0.14 or greater: Large
#' }
#'
#' ## Weights
#'
#' SPSS UNIANOVA rounds each case weight to a whole number and counts the
#' case that many times; \code{factorial_anova()} does the same. The sample size N is
#' the sum of the rounded weights, the error degrees of freedom are N minus
#' the number of model parameters, and cases whose weight rounds to 0 are
#' left out. Design weights close to 1 all round to 1 and then have no
#' effect: the result is the unweighted one, and a warning says so.
#'
#' ## Type III Sum of Squares
#'
#' Type III SS tests each effect after adjusting for all other effects. This is
#' the standard in SPSS and recommended for unbalanced designs (unequal cell
#' sizes). It uses orthogonal contrasts (contr.sum) internally.
#'
#' ## When to Use This
#'
#' Use factorial ANOVA when:
#' - You have one numeric outcome variable
#' - You have 2-3 categorical grouping factors
#' - You want to test main effects AND interactions
#' - Your data is approximately normally distributed within cells
#'
#' ## What Comes Next?
#'
#' If the ANOVA is significant:
#' 1. Check which effects are significant (main effects vs. interactions)
#' 2. Use \code{tukey_test()} for post-hoc comparisons on main effects
#' 3. Examine cell means to interpret interaction patterns
#' 4. Consider effect sizes for practical significance
#'
#' @seealso
#' \code{\link{oneway_anova}} for single-factor ANOVA.
#'
#' \code{\link{tukey_test}} for post-hoc pairwise comparisons.
#'
#' \code{\link{levene_test}} for testing homogeneity of variances.
#'
#' \code{\link{ancova}} for ANOVA with covariates.
#'
#' \code{\link{summary.factorial_anova}} for detailed output with toggleable sections.
#'
#' @references
#' Cohen, J. (1988). Statistical Power Analysis for the Behavioral Sciences
#' (2nd ed.). Lawrence Erlbaum Associates.
#'
#' IBM Corp. (2023). IBM SPSS Statistics 29 Algorithms. IBM Corporation.
#'
#' Maxwell, S. E., & Delaney, H. D. (2004). Designing Experiments and
#' Analyzing Data (2nd ed.). Lawrence Erlbaum Associates.
#'
#' @examples
#' # Load required packages and data
#' library(dplyr)
#' data(survey_data)
#'
#' # Two-way ANOVA: income by gender and education
#' survey_data %>%
#'   factorial_anova(dv = income, between = c(gender, education))
#'
#' # Two-way ANOVA with weights (rounded to whole numbers as in SPSS;
#' # sampling_weight rounds to 1, so a warning says they have no effect)
#' survey_data %>%
#'   factorial_anova(dv = life_satisfaction, between = c(gender, region),
#'                   weights = sampling_weight)
#'
#' # Separate ANOVA for each region
#' survey_data %>%
#'   group_by(region) %>%
#'   factorial_anova(dv = life_satisfaction, between = c(gender, education))
#'
#' # Three-way ANOVA
#' survey_data %>%
#'   factorial_anova(dv = income, between = c(gender, region, education))
#'
#' # Follow up with post-hoc tests
#' result <- survey_data %>%
#'   factorial_anova(dv = income, between = c(gender, education))
#' result %>% tukey_test()
#' result %>% levene_test()
#'
#' # --- Three-layer output ---
#' result              # compact overview
#' summary(result)     # full detailed output with all sections
#' summary(result, descriptives = FALSE)  # hide the cell descriptives
#'
#' @family hypothesis_tests
#' @export
factorial_anova <- function(data, dv, between, weights = NULL, ss_type = 3) {
  .check_required(c("data", "dv", "between"))

  # ============================================================================
  # INPUT VALIDATION
  # ============================================================================

  .reject_partial_args()
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.")
  }

  if (ss_type %in% c(2, 2L)) {
    cli_warn(c(
      "!" = "Type II sums of squares are not implemented; computing Type III (the SPSS default).",
      "i" = "The {.arg ss_type} argument is deprecated and will be removed in a future release."
    ))
    ss_type <- 3
  } else if (!ss_type %in% c(3, 3L)) {
    cli_abort("{.arg ss_type} must be 3 (Type III, the SPSS default).")
  }

  # Process DV
  dv_name <- .select_vars(data, rlang::enquo(dv), "dv")
  if (!is.numeric(data[[dv_name]])) {
    cli_abort("Dependent variable {.var {dv_name}} must be numeric.")
  }

  # Process between-subjects factors
  between_quo <- rlang::enquo(between)
  between_names <- .select_vars(data, between_quo, "between", max = Inf,
                                min = 0L)

  if (length(between_names) < 2) {
    cli_abort(c(
      "{.fn factorial_anova} requires at least 2 between-subjects factors.",
      "i" = "For a single factor, use {.fn oneway_anova} instead."
    ))
  }
  if (length(between_names) > 3) {
    cli_abort("{.fn factorial_anova} supports at most 3 between-subjects factors.")
  }

  if (dv_name %in% between_names) {
    cli_abort("{.var {dv_name}} cannot be both the dependent variable and a factor.")
  }
  .check_syntactic_names(c(dv_name, between_names))

  # Validate factors exist and are categorical
  for (bn in between_names) {
    if (!bn %in% names(data)) {
      cli_abort("Factor {.var {bn}} not found in data.")
    }
    x <- data[[bn]]
    if (!(is.factor(x) || is.character(x) || is.numeric(x))) {
      cli_abort("Factor {.var {bn}} must be factor, character, or numeric.")
    }
  }

  # Process weights: as SPSS UNIANOVA under WEIGHT BY, each case weight is
  # rounded to a whole number and used as a frequency (w_col holds the
  # rounded weights, w_name stays the name of the weights variable)
  weights_info <- .process_rounded_weights(data, rlang::enquo(weights))
  data <- weights_info$data
  w <- list(name = weights_info$name, column = weights_info$column,
            no_effect = weights_info$no_effect)

  # Grouped data (group_by()): one complete analysis per group, the
  # weighting semantics of each group's fit are those of an ungrouped call
  if (inherits(data, "grouped_df")) {
    return(.factorial_anova_grouped(data, dv_name, between_names, w, ss_type))
  }

  .factorial_anova_fit(data, dv_name, between_names, w, ss_type, call = rlang::current_env())
}

#' One factorial_anova (the whole data or one group of a grouped analysis)
#'
#' Problems that make the analysis impossible (too few cases, a factor with
#' one level, a DV without variance) abort for ungrouped data and skip the
#' group with a warning naming it for grouped data (.fit_problem()).
#'
#' Weights follow SPSS UNIANOVA under WEIGHT BY: the rounded case weights
#' (column `w$column`) are frequencies, so N = sum of the rounded weights and
#' the error df = N - p; cases whose weight rounds to 0 are left out.
#' @param w list(name, column, no_effect) from factorial_anova()
#' @noRd
.factorial_anova_fit <- function(data, dv_name, between_names, w, ss_type, group_info = NULL,
                    call = rlang::caller_env()) {
  # ============================================================================
  # DATA PREPARATION
  # ============================================================================

  w_col <- w$column
  data_complete <- .anova_complete_cases(data, c(dv_name, between_names), w_col)
  n_cases <- nrow(data_complete)
  n_missing <- nrow(data) - n_cases
  wts <- if (!is.null(w_col)) data_complete[[w_col]]
  n_total <- if (is.null(wts)) n_cases else sum(wts)

  if (n_cases < length(between_names) + 2) {
    .fit_problem(sprintf("insufficient observations (%d) after removing missing values",
                         n_cases), dv_name, group_info, call)
  }

  # Convert factors: ensure all between variables are factors
  for (bn in between_names) {
    # SPSS order (by code) and value labels instead of codes
    data_complete[[bn]] <- .group_factor(data_complete[[bn]])
    # Drop unused levels
    data_complete[[bn]] <- droplevels(data_complete[[bn]])
    if (nlevels(data_complete[[bn]]) < 2) {
      .fit_problem(sprintf("factor `%s` has only one level with valid data (%s)",
                           bn, paste(levels(data_complete[[bn]]), collapse = "")),
                   dv_name, group_info, call)
    }
  }

  # A constant DV (or one constant within every cell) has SS = 0/0 up to
  # floating-point noise: every F would be pure rounding error
  reason <- .dv_degenerate_reason(
    data_complete[[dv_name]],
    interaction(data_complete[between_names], drop = TRUE)
  )
  if (!is.null(reason)) .fit_problem(reason, dv_name, group_info, call)
  .warn_empty_cells("factorial_anova", data_complete, between_names, group_info)

  # ============================================================================
  # MODEL FITTING WITH TYPE III SS
  # ============================================================================

  # Set contrasts to contr.sum for Type III SS (orthogonal contrasts)
  # Save + register restoration BEFORE changing the option, so an
  # interrupt between the two lines cannot leak the changed setting
  # (CRAN review 2026-09: on.exit() must immediately follow the save).
  old_contrasts <- options("contrasts")$contrasts
  on.exit(options(contrasts = old_contrasts), add = TRUE)
  options(contrasts = c("contr.sum", "contr.poly"))

  # Build formula: dv ~ factor1 * factor2 (* includes all interactions)
  formula_str <- paste(dv_name, "~", paste(between_names, collapse = " * "))
  model_formula <- stats::as.formula(formula_str)

  model <- .anova_lm(model_formula, data_complete, w_col)

  # Extract Type III SS using drop1
  # drop1 with test="F" gives Type III (marginal) tests
  type3 <- stats::drop1(model, scope = . ~ ., test = "F")

  # ============================================================================
  # BUILD ANOVA TABLE
  # ============================================================================

  anova_table <- .build_factorial_anova_table(model, type3, between_names,
                                               dv_name, n_total, w_col)

  # ============================================================================
  # DESCRIPTIVE STATISTICS
  # ============================================================================

  descriptives <- .compute_factorial_descriptives(data_complete, dv_name,
                                                   between_names, w_col)

  # ============================================================================
  # LEVENE'S TEST
  # ============================================================================

  levene_result <- .compute_factorial_levene(data_complete, dv_name,
                                              between_names, w_col)

  # ============================================================================
  # R-SQUARED
  # ============================================================================

  ss_error <- anova_table$ss[anova_table$source == "Error"]
  ss_corrected_total <- anova_table$ss[anova_table$source == "Corrected Total"]
  r_squared <- 1 - ss_error / ss_corrected_total
  df_error <- anova_table$df[anova_table$source == "Error"]
  adj_r_squared <- 1 - (1 - r_squared) * (n_total - 1) / df_error

  # ============================================================================
  # RESULT OBJECT
  # ============================================================================

  result <- structure(
    list(
      anova_table = anova_table,
      descriptives = descriptives,
      levene_test = levene_result,
      r_squared = c(r_squared = r_squared, adj_r_squared = adj_r_squared),
      model = model,
      lm_model = model,
      call_info = list(
        dv = dv_name,
        factors = between_names,
        weighted = !is.null(w$name),
        weight_name = w$name,
        weight_column = w_col,
        n_total = n_total,
        n_cases = n_cases,
        n_missing = n_missing,
        ss_type = ss_type
      ),
      # Store data for S3 dispatch (tukey_test, levene_test)
      data = data_complete,
      variables = dv_name,
      group = between_names,
      weights = w$name,
      weights_no_effect = isTRUE(w$no_effect),
      is_grouped = FALSE,
      groups = NULL
    ),
    class = "factorial_anova"
  )

  return(result)
}


#' Complete cases of a UNIANOVA model (factorial_anova(), ancova())
#'
#' Listwise deletion over the model variables; with weights, cases whose
#' rounded weight is 0 (or missing) are left out as SPSS does.
#' @param w_col Column of the rounded case weights or NULL
#' @noRd
.anova_complete_cases <- function(data, vars, w_col) {
  if (!is.null(w_col)) vars <- c(vars, w_col)
  keep <- stats::complete.cases(data[, vars, drop = FALSE])
  if (!is.null(w_col)) keep <- keep & data[[w_col]] > 0
  data[keep, , drop = FALSE]
}

#' The lm of a UNIANOVA model, the case weights used as frequencies
#'
#' An ordinary weighted lm(): its coefficients and sums of squares are those
#' of the replicated cases; take the error df and the covariance matrix from
#' .w_frequency_df() and .w_frequency_vcov().
#' @param w_col Column of the rounded case weights or NULL
#' @param ... Passed to lm() (contrasts)
#' @noRd
.anova_lm <- function(formula, data, w_col, ...) {
  if (is.null(w_col)) return(stats::lm(formula, data = data, ...))
  wt <- .free_name(data, ".wt")
  data[[wt]] <- data[[w_col]]
  eval(rlang::expr(
    stats::lm(formula, data = data, weights = !!as.name(wt), ...)
  ))
}


# ==============================================================================
# INTERNAL HELPERS
# ==============================================================================

#' Grouped factorial ANOVA: one fit per group_by() group
#'
#' The per-group tables are bound into the top-level tables with the group
#' keys as leading columns; the complete per-group results (for print,
#' summary and post-hoc tests) are kept in $group_results (NULL for a group
#' that could not be analysed, reason in $group_notes).
#' @noRd
.factorial_anova_grouped <- function(data, dv_name, between_names, w,
                                     ss_type) {
  g <- .grouped_model_fits("factorial_anova", data, dv_name, function(d, gi) {
    .factorial_anova_fit(d, dv_name, between_names, w, ss_type,
                         group_info = gi)
  })
  fits <- g$fits
  ok <- !vapply(fits, is.null, logical(1))
  structure(
    list(
      anova_table = .bind_group_tables(fits, g$keys, "anova_table"),
      descriptives = .bind_group_tables(fits, g$keys, "descriptives"),
      levene_test = .bind_group_tables(fits, g$keys, "levene_test"),
      r_squared = NULL,
      model = NULL,
      lm_model = NULL,
      call_info = list(
        dv = dv_name,
        factors = between_names,
        weighted = !is.null(w$name),
        weight_name = w$name,
        weight_column = w$column,
        n_total = sum(vapply(fits[ok], function(f) f$call_info$n_total, numeric(1))),
        n_cases = sum(vapply(fits[ok], function(f) f$call_info$n_cases, numeric(1))),
        n_missing = sum(vapply(fits[ok], function(f) f$call_info$n_missing, numeric(1))),
        ss_type = ss_type
      ),
      data = NULL,
      variables = dv_name,
      group = between_names,
      weights = w$name,
      weights_no_effect = isTRUE(w$no_effect),
      is_grouped = TRUE,
      groups = g$group_vars,
      group_keys = g$keys,
      group_results = fits,
      group_notes = g$notes
    ),
    class = "factorial_anova"
  )
}

#' Variable names the ANOVA functions can use
#'
#' Their tables and post-hoc tests work on the model's term names, so names
#' such as `my var` or `1st` failed with the localized parse error of
#' str2lang() ("unerwartetes Symbol").
#' @noRd
.check_syntactic_names <- function(names, call = rlang::caller_env()) {
  bad <- unique(names[make.names(names) != names])
  if (length(bad) == 0) return(invisible(TRUE))
  fn <- .frame_fn_name(call)
  example <- paste0("rename(data, ", make.names(bad[1]), " = `", bad[1], "`)")
  cli_abort(c(
    "{.fn {fn}} needs variable names without spaces or special characters.",
    "x" = "Not usable: {.var {bad}}.",
    "i" = "Rename {?it/them} first, e.g. {.code {example}}."
  ), call = call)
}

#' Build ANOVA table from lm model and drop1 results
#' @noRd
.build_factorial_anova_table <- function(model, type3, between_names, dv_name,
                                          n_total, w_name) {

  # Get all term names from the model (excluding intercept)
  term_names <- attr(stats::terms(model), "term.labels")

  # SS Error from the model
  if (!is.null(w_name)) {
    # Weighted: residual SS = sum(w * e^2)
    resid_raw <- stats::residuals(model)
    w_vec <- model$model$`(weights)`
    ss_error <- sum(w_vec * resid_raw^2)
  } else {
    ss_error <- sum(stats::residuals(model)^2)
  }

  df_error <- .w_frequency_df(model)

  # Extract SS for each term from drop1
  # drop1 rows: <none> (full model), then each term
  # The "Sum of Sq" column gives the Type III SS for each term
  term_ss <- numeric(length(term_names))
  term_df <- integer(length(term_names))
  names(term_ss) <- term_names
  names(term_df) <- term_names

  for (tn in term_names) {
    if (tn %in% rownames(type3)) {
      term_ss[tn] <- type3[tn, "Sum of Sq"]
      term_df[tn] <- type3[tn, "Df"]
    }
  }

  ms_error <- ss_error / df_error
  tested <- .type3_testable_terms(term_ss, term_df, ms_error, ss_error, df_error)
  term_ss <- tested$ss
  term_ms <- tested$ms
  term_f <- tested$f
  term_p <- tested$p
  term_eta <- tested$eta

  # Corrected Total and Corrected Model
  # Corrected Total = total SS corrected for the mean (data property, model-independent)
  # Corrected Model = Corrected Total - Error (NOT sum of Type III SS, which differs
  # in unbalanced designs because Type III tests are marginal/partial)
  if (!is.null(w_name)) {
    y <- model$model[[1]]
    w_vec <- model$model$`(weights)`
    grand_mean <- sum(y * w_vec) / sum(w_vec)
    ss_corrected_total <- sum(w_vec * (y - grand_mean)^2)
    ss_total <- sum(w_vec * y^2)
  } else {
    y <- model$model[[1]]
    grand_mean <- mean(y)
    ss_corrected_total <- sum((y - grand_mean)^2)
    ss_total <- sum(y^2)
  }

  ss_corrected_model <- ss_corrected_total - ss_error
  # Model degrees of freedom = rank - 1 (equals the sum of the Type III df
  # in a full-rank design; with empty cells some terms have df 0)
  df_corrected_model <- model$rank - 1L
  ms_corrected_model <- ss_corrected_model / df_corrected_model
  f_corrected_model <- ms_corrected_model / ms_error
  p_corrected_model <- stats::pf(f_corrected_model, df_corrected_model,
                                  df_error, lower.tail = FALSE)
  eta_corrected_model <- ss_corrected_model / (ss_corrected_model + ss_error)

  # Type III Intercept SS
  # With contr.sum, the intercept represents the unweighted grand mean of cell means.
  # The Type III SS for the intercept is F * MSE, where F = (b0 / se(b0))^2.
  # This matches SPSS's Type III Intercept computation.
  df_intercept <- 1
  vcov_mat <- .w_frequency_vcov(model)
  b0 <- stats::coef(model)["(Intercept)"]
  se_b0 <- sqrt(vcov_mat["(Intercept)", "(Intercept)"])
  f_intercept <- (b0 / se_b0)^2
  ss_intercept <- unname(f_intercept * ms_error)
  ms_intercept <- ss_intercept
  f_intercept <- unname(f_intercept)
  p_intercept <- stats::pf(f_intercept, df_intercept, df_error, lower.tail = FALSE)
  eta_intercept <- ss_intercept / (ss_intercept + ss_error)

  # Total
  df_total <- n_total
  df_corrected_total <- n_total - 1

  # Build the table
  # Format term names to match SPSS output (replace ":" with " * ")
  display_names <- gsub(":", " * ", term_names)

  sources <- c("Corrected Model", "Intercept", display_names,
               "Error", "Total", "Corrected Total")
  ss_vals <- c(ss_corrected_model, ss_intercept, term_ss,
               ss_error, ss_total, ss_corrected_total)
  df_vals <- c(df_corrected_model, df_intercept, term_df,
               df_error, df_total, df_corrected_total)
  ms_vals <- c(ms_corrected_model, ms_intercept, term_ms,
               ms_error, NA_real_, NA_real_)
  f_vals <- c(f_corrected_model, f_intercept, term_f,
              NA_real_, NA_real_, NA_real_)
  p_vals <- c(p_corrected_model, p_intercept, term_p,
              NA_real_, NA_real_, NA_real_)
  eta_vals <- c(eta_corrected_model, eta_intercept, term_eta,
                NA_real_, NA_real_, NA_real_)

  tibble::tibble(
    source = sources,
    ss = ss_vals,
    df = as.integer(df_vals),
    ms = ms_vals,
    f = f_vals,
    p = p_vals,
    partial_eta_sq = eta_vals,
    note = c(NA_character_, NA_character_, tested$note,
             NA_character_, NA_character_, NA_character_)
  )
}


#' Compute descriptive statistics for factorial design
#'
#' Cell mean, SD and N; with weights (the rounded case weights, see
#' .factorial_anova_fit()) the frequency-weighted mean and SD and N = sum of
#' the weights, as in the Descriptive Statistics of SPSS UNIANOVA.
#' @param w_col Column of the rounded case weights or NULL
#' @noRd
.compute_factorial_descriptives <- function(data, dv_name, between_names, w_col) {

  y <- data[[dv_name]]

  # Create a combined grouping variable for cell-level stats
  # We compute stats for each unique combination of factor levels
  factor_cols <- data[, between_names, drop = FALSE]

  # Get unique combinations
  cells <- unique(factor_cols)
  cells <- cells[do.call(order, cells), , drop = FALSE]

  results <- list()

  for (i in seq_len(nrow(cells))) {
    cell <- cells[i, , drop = FALSE]

    # Find matching rows
    idx <- rep(TRUE, nrow(data))
    for (bn in between_names) {
      idx <- idx & data[[bn]] == cell[[bn]]
    }

    cell_y <- y[idx]

    row <- cell
    if (!is.null(w_col)) {
      cell_w <- data[[w_col]][idx]
      row$mean <- .w_mean(cell_y, cell_w)
      row$sd <- .w_sd(cell_y, cell_w)
      row$n <- sum(cell_w)
    } else {
      row$mean <- mean(cell_y)
      row$sd <- stats::sd(cell_y)
      row$n <- sum(idx)
    }
    results[[i]] <- row
  }

  dplyr::bind_rows(results)
}


#' Compute Levene's test for factorial design
#'
#' SPSS UNIANOVA: one-way ANOVA of the absolute deviations from the cell
#' mean (or median) across the cells of the design; with weights the rounded
#' case weights are frequencies (df2 = N - number of cells).
#' @param w_col Column of the rounded case weights or NULL
#' @param center "mean" or "median"
#' @noRd
.compute_factorial_levene <- function(data, dv_name, between_names, w_col,
                                      center = "mean") {
  y <- data[[dv_name]]
  w <- if (!is.null(w_col)) data[[w_col]]
  g <- interaction(data[between_names], drop = TRUE, sep = "_")

  z <- numeric(length(y))
  for (level in levels(g)) {
    idx <- g == level
    centre <- if (center == "median") {
      if (is.null(w)) stats::median(y[idx]) else .w_median(y[idx], w[idx])
    } else {
      if (is.null(w)) mean(y[idx]) else .w_mean(y[idx], w[idx])
    }
    z[idx] <- abs(y[idx] - centre)
  }

  .levene_tibble(.w_oneway_f(z, g, w))
}

#' Levene result (list from .w_oneway_f()) as the stored tibble
#' @noRd
.levene_tibble <- function(res) {
  tibble::tibble(
    f = res$f,
    df1 = as.integer(round(res$df1)),
    df2 = as.integer(round(res$df2)),
    p = res$p
  )
}

# ==============================================================================
# PRINT / SUMMARY METHODS
# ==============================================================================

#' Print factorial ANOVA results (compact)
#'
#' @description
#' Compact print method for objects of class \code{"factorial_anova"}.
#' Shows main effects and interactions with F statistics, p-values,
#' and effect sizes.
#'
#' For the full detailed output, use \code{summary()}.
#'
#' @param x An object of class \code{"factorial_anova"} returned by
#'   \code{\link{factorial_anova}}.
#' @param digits Number of decimal places to display. Default is \code{3}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- factorial_anova(survey_data,
#'                           dv = life_satisfaction,
#'                           between = c(gender, education))
#' result              # compact overview
#' summary(result)     # full detailed output
#'
#' @export
#' @method print factorial_anova
print.factorial_anova <- function(x, digits = 3, ...) {

  info <- x$call_info
  n_factors <- length(info$factors)
  weighted_tag <- .weights_tag(x)
  factor_str <- paste(info$factors, collapse = ", ")

  if (isTRUE(x$is_grouped)) {
    print_line(sprintf("Factorial ANOVA (%d-Way): %s by %s%s\n",
                n_factors, info$dv, factor_str, weighted_tag))
    .print_grouped_fits(x, function(fit, label) {
      print_line(sprintf("[%s] N = %s\n", label,
                  fmt_int(fit$call_info$n_total)))
      .print_effect_lines(fit$anova_table, digits)
    })
    print_summary_hint()
    return(invisible(x))
  }

  # N once in the title (it was appended to the last effect line only)
  print_line(sprintf("Factorial ANOVA (%d-Way): %s by %s%s, N = %s\n",
              n_factors, info$dv, factor_str, weighted_tag,
              fmt_int(info$n_total)))
  .print_effect_lines(x$anova_table, digits)

  print_summary_hint()
  invisible(x)
}

#' Compact effect lines of factorial_anova() / ancova() results
#'
#' One line per effect ("gender:education: F(3, 2178) = 0.395, p = 0.757,
#' eta2p = 0.001"), labels padded to their display width.
#'
#' @param at anova_table tibble (source, ss, df, ms, f, p, partial_eta_sq)
#' @param digits Decimal places
#' @param covariates Covariate names (marked "(covariate)")
#' @noRd
.print_effect_lines <- function(at, digits, covariates = character(0)) {
  skip_rows <- c("Corrected Model", "Intercept", "Error", "Total", "Corrected Total")
  effect_idx <- which(!at$source %in% skip_rows)
  if (length(effect_idx) == 0) {
    cat("  No effects found\n")
    return(invisible(NULL))
  }
  labels <- gsub(" \\* ", ":", at$source[effect_idx])
  labels <- ifelse(at$source[effect_idx] %in% covariates,
                   paste0(labels, " (covariate)"), labels)
  labels <- paste0(labels, ":")
  df_error <- at$df[at$source == "Error"]
  texts <- vapply(effect_idx, function(i) {
    if (is.na(at$f[i])) {
      note <- if ("note" %in% names(at)) at$note[i] else NA_character_
      return(sprintf("not computed (%s)", if (!is.na(note)) note else "see summary()"))
    }
    sprintf("F(%s, %s) = %.*f, %s, eta2p = %.*f",
            .fmt_df(at$df[i], digits), .fmt_df(df_error, digits),
            digits, at$f[i], format_p_stars(at$p[i], digits),
            digits, at$partial_eta_sq[i])
  }, character(1))
  print_labelled_lines(labels, texts)
  invisible(NULL)
}

#' "Tests of Between-Subjects Effects" table (factorial_anova / ancova)
#'
#' Fixed decimals (sums of squares printed as 1.754652e+09 before), one
#' line per row (print(data.frame) wrapped "Partial Eta Sq" into a second
#' block at 80 columns), R squared footnote.
#' @noRd
.print_between_subjects <- function(x, digits) {
  at <- x$anova_table
  cat("\nTests of Between-Subjects Effects\n")
  .print_table_utf8(data.frame(
    Source = at$source,
    SS = fmt_num(at$ss, digits),
    df = .fmt_df(at$df, digits),
    MS = fmt_num(at$ms, digits),
    F = fmt_num(at$f, digits),
    Sig = fmt_p(at$p, digits),
    Eta = fmt_num(at$partial_eta_sq, digits),
    sig = add_significance_stars(at$p),
    stringsAsFactors = FALSE
  ), col_labels = c(SS = "Type III Sum of Squares", MS = "Mean Square",
                    Eta = "Partial Eta Squared", sig = ""))
  print_line(sprintf("R Squared = %s (Adjusted R Squared = %s)\n",
              fmt_num(x$r_squared[["r_squared"]], digits),
              fmt_num(x$r_squared[["adj_r_squared"]], digits)))
  if ("note" %in% names(at) && any(!is.na(at$note))) {
    untested <- at$source[!is.na(at$note)]
    print_line(sprintf("Not computed: %s (%s)\n", paste(untested, collapse = ", "),
                at$note[!is.na(at$note)][1]))
  }
  invisible(NULL)
}

#' Cell descriptives table (factorial_anova / ancova)
#' @noRd
.print_cell_descriptives <- function(desc, factors, digits, weighted = FALSE) {
  cat("\nDescriptive Statistics\n")
  tbl <- as.data.frame(lapply(desc[factors], as.character),
                       stringsAsFactors = FALSE, check.names = FALSE)
  tbl$Mean <- fmt_num(desc$mean, digits)
  tbl$`Std. Deviation` <- fmt_num(desc$sd, digits)
  tbl$N <- fmt_int(desc$n)
  .print_table_utf8(tbl, left = length(factors))
  if (weighted) {
    cat("Note: Means and SDs are weighted; N is the sum of the rounded weights\n")
  }
  invisible(NULL)
}

#' Levene's Test of Equality of Error Variances line
#' @noRd
.print_levene_line <- function(lev, digits) {
  cat("\nLevene's Test of Equality of Error Variances\n")
  if (is.null(lev) || nrow(lev) == 0 || is.na(lev$f[1])) {
    cat("  not computed\n")
    return(invisible(NULL))
  }
  print_line(sprintf("  F(%s, %s) = %s, %s\n",
              .fmt_df(lev$df1[1], digits), .fmt_df(lev$df2[1], digits),
              fmt_num(lev$f[1], digits),
              format_p_stars(lev$p[1], digits)))
  invisible(NULL)
}


#' Summary method for factorial ANOVA results
#'
#' @description
#' Creates a summary object that produces detailed output when printed,
#' including the full ANOVA table, descriptive statistics, and Levene's test.
#'
#' @param object A \code{factorial_anova} result object.
#' @param between_subjects Logical. Show the ANOVA table? (Default: TRUE)
#' @param descriptives Logical. Show descriptive statistics? (Default: TRUE)
#' @param levene_test Logical. Show Levene's test? (Default: TRUE)
#' @param digits Number of decimal places for formatting (Default: 3).
#' @param ... Additional arguments (not used).
#' @return A \code{summary.factorial_anova} object.
#'
#' @examples
#' result <- factorial_anova(survey_data, dv = life_satisfaction, between = c(gender, education))
#' summary(result)
#' summary(result, levene_test = FALSE)
#'
#' @seealso \code{\link{factorial_anova}} for the main analysis function.
#' @export
#' @method summary factorial_anova
summary.factorial_anova <- function(object, between_subjects = TRUE,
                                     descriptives = TRUE, levene_test = TRUE,
                                     digits = 3, ...) {
  build_summary_object(
    object     = object,
    show       = list(between_subjects = between_subjects,
                      descriptives = descriptives,
                      levene_test = levene_test),
    digits     = digits,
    class_name = "summary.factorial_anova"
  )
}


#' Print summary of factorial ANOVA results (detailed output)
#'
#' @description
#' Displays the detailed SPSS-style output for a factorial ANOVA, with
#' sections controlled by the boolean parameters passed to
#' \code{\link{summary.factorial_anova}}.  Sections include the ANOVA table
#' with Type III sums of squares and effect sizes, the cell descriptives,
#' and Levene's test for homogeneity of variances.
#'
#' @param x A \code{summary.factorial_anova} object created by
#'   \code{\link{summary.factorial_anova}}.
#' @param ... Additional arguments (not used).
#'
#' @return Invisibly returns the input object \code{x}.
#'
#' @examples
#' result <- factorial_anova(survey_data,
#'                           dv = life_satisfaction,
#'                           between = c(gender, education))
#' summary(result)                          # all sections
#' summary(result, levene_test = FALSE)  # hide Levene's test
#'
#' @seealso \code{\link{factorial_anova}} for the main analysis,
#'   \code{\link{summary.factorial_anova}} for summary options.
#' @export
#' @method print summary.factorial_anova
print.summary.factorial_anova <- function(x, ...) {

  digits <- x$digits
  info <- x$call_info
  n_factors <- length(info$factors)
  design_label <- paste0(n_factors, "-Way ANOVA")

  # Header
  test_type <- get_standard_title(
    paste0("Factorial ANOVA (", design_label, ")"),
    .weights_title(x),
    "Results"
  )
  print_header(test_type, newline_before = FALSE)

  # Info section
  cat("\n")
  factor_str <- paste(info$factors, collapse = " x ")
  grouped <- isTRUE(x$is_grouped)
  test_info <- list(
    "Dependent variable" = info$dv,
    "Factors" = factor_str,
    "Sum of squares" = "Type III",
    "Weights variable" = .weights_info(x),
    "Grouped by" = if (grouped) paste(x$groups, collapse = ", "),
    "N (complete cases)" = if (!grouped && is.null(x$weights)) as.character(info$n_total),
    "N (weighted)" = if (!grouped && !is.null(x$weights)) {
      sprintf("%s (%s cases)", info$n_total, info$n_cases)
    },
    "Missing" = if (!grouped) as.character(info$n_missing)
  )
  print_info_section(test_info)

  # Resolve show toggles
  show_between <- if (!is.null(x$show)) isTRUE(x$show$between_subjects) else TRUE
  show_desc    <- if (!is.null(x$show)) isTRUE(x$show$descriptives) else TRUE
  show_levene  <- if (!is.null(x$show)) isTRUE(x$show$levene_test) else TRUE

  sections <- function(fit) {
    if (show_between) .print_between_subjects(fit, digits)
    if (show_desc) {
      .print_cell_descriptives(fit$descriptives, info$factors, digits,
                               weighted = !is.null(.weights_title(x)))
    }
    if (show_levene) .print_levene_line(fit$levene_test, digits)
  }
  if (grouped) {
    .print_grouped_fits(x, function(fit, label) {
      print_line(sprintf("%s, Missing: %s\n", .anova_n_text(fit$call_info),
                  fit$call_info$n_missing))
      sections(fit)
    }, style = "header")
  } else {
    sections(x)
  }

  # Significance legend (show if any section with p-values was printed)
  if (show_between || show_levene) {
    print_significance_legend()
  }
  print_rounded_weights_note(x)

  invisible(x)
}

#' "N (complete cases): 2421" / "N (weighted): 4116 (2421 cases)"
#' @noRd
.anova_n_text <- function(call_info) {
  if (isTRUE(call_info$weighted)) {
    sprintf("N (weighted): %s (%s cases)", call_info$n_total, call_info$n_cases)
  } else {
    sprintf("N (complete cases): %s", call_info$n_total)
  }
}


# ==============================================================================
# S3 METHODS FOR POST-HOC DISPATCH
# ==============================================================================

#' @export
tukey_test.factorial_anova <- function(x, conf.level = 0.95, ...) {
  if (isTRUE(x$is_grouped)) {
    return(.factorial_posthoc_grouped(x, "tukey", conf.level))
  }

  info <- x$call_info

  if (conf.level <= 0 || conf.level >= 1) {
    cli_abort("{.arg conf.level} must be between 0 and 1.")
  }

  # Perform Tukey HSD for each main effect factor
  results_list <- list()

  for (factor_name in info$factors) {
    tryCatch({
      # Build a one-way model for this factor
      dv_name <- info$dv
      data_complete <- x$data
      y <- data_complete[[dv_name]]
      g <- data_complete[[factor_name]]

      if (!is.null(info$weight_name)) {
        w <- data_complete[[info$weight_column]]
        # Weighted Tukey: use the existing weighted implementation
        # from tukey_test.oneway_anova
        group_levels <- levels(g)

        # Calculate weighted group stats
        group_stats <- lapply(group_levels, function(level) {
          idx <- g == level
          gw <- w[idx]
          gy <- y[idx]
          list(
            mean = .w_mean(gy, gw),
            n = length(gy),
            weighted_n = sum(gw),
            var = .w_var(gy, gw)
          )
        })
        names(group_stats) <- group_levels

        # MSE from the full factorial model
        mse <- sum(x$anova_table$ms[x$anova_table$source == "Error"])
        df_error <- x$anova_table$df[x$anova_table$source == "Error"]

        # Pairwise comparisons
        pairs <- utils::combn(group_levels, 2)
        for (j in seq_len(ncol(pairs))) {
          g1 <- pairs[1, j]
          g2 <- pairs[2, j]
          s1 <- group_stats[[g1]]
          s2 <- group_stats[[g2]]

          diff <- s1$mean - s2$mean
          se <- sqrt(mse * (1 / s1$weighted_n + 1 / s2$weighted_n) / 2)
          q_stat <- abs(diff) / se
          k <- length(group_levels)
          p_adj <- stats::ptukey(q_stat, k, df_error, lower.tail = FALSE)

          # Confidence interval
          q_crit <- .qtukey_precise(conf.level, k, df_error)
          ci_lower <- diff - q_crit * se
          ci_upper <- diff + q_crit * se

          results_list[[length(results_list) + 1]] <- data.frame(
            Factor = factor_name,
            Comparison = paste(g1, "-", g2),
            Estimate = diff,
            conf_low = ci_lower,
            conf_high = ci_upper,
            p_adjusted = p_adj,
            stringsAsFactors = FALSE
          )
        }
      } else {
        # Unweighted: use standard TukeyHSD, re-oriented to the SPSS
        # "(I) - (J)" convention of the weighted path
        one_way_formula <- stats::as.formula(paste(dv_name, "~", factor_name))
        one_way_aov <- stats::aov(one_way_formula, data = data_complete)
        tukey_result <- stats::TukeyHSD(one_way_aov, conf.level = conf.level)
        lv <- levels(droplevels(g))
        mse_1way <- sum(stats::residuals(one_way_aov)^2) / one_way_aov$df.residual
        tk <- .tukeyhsd_to_ij(tukey_result[[factor_name]], lv,
                              n = as.numeric(table(droplevels(g))[lv]),
                              mse = mse_1way, df = one_way_aov$df.residual,
                              conf.level = conf.level)
        results_list[[length(results_list) + 1]] <- data.frame(
          Factor = factor_name,
          tk[, c("Comparison", "Estimate", "conf_low", "conf_high", "p_adjusted")],
          stringsAsFactors = FALSE
        )
      }
    }, error = function(e) {
      cli_warn("Tukey test failed for factor {.var {factor_name}}: {e$message}")
    })
  }

  if (length(results_list) == 0) {
    cli_abort("Tukey test could not be computed for any factor.")
  }

  results_df <- do.call(rbind, results_list)

  result <- structure(
    list(
      results = results_df,
      conf.level = conf.level,
      call_info = info,
      is_factorial = TRUE,
      is_grouped = FALSE,
      weights = info$weight_name,
      group = paste(info$factors, collapse = " x ")
    ),
    class = "tukey_test"
  )

  return(result)
}


#' @export
scheffe_test.factorial_anova <- function(x, conf.level = 0.95, ...) {
  if (isTRUE(x$is_grouped)) {
    return(.factorial_posthoc_grouped(x, "scheffe", conf.level))
  }

  info <- x$call_info

  if (conf.level <= 0 || conf.level >= 1) {
    cli_abort("{.arg conf.level} must be between 0 and 1.")
  }

  results_list <- list()

  for (factor_name in info$factors) {
    tryCatch({
      dv_name <- info$dv
      data_complete <- x$data
      y <- data_complete[[dv_name]]
      g <- data_complete[[factor_name]]
      group_levels <- levels(g)
      k <- length(group_levels)

      mse <- x$anova_table$ms[x$anova_table$source == "Error"]
      df_error <- x$anova_table$df[x$anova_table$source == "Error"]
      df_between <- k - 1

      if (!is.null(info$weight_name)) {
        w <- data_complete[[info$weight_column]]
        group_stats <- lapply(group_levels, function(level) {
          idx <- g == level
          list(
            mean = sum(y[idx] * w[idx]) / sum(w[idx]),
            weighted_n = sum(w[idx])
          )
        })
        names(group_stats) <- group_levels
      } else {
        group_stats <- lapply(group_levels, function(level) {
          idx <- g == level
          list(mean = mean(y[idx]), weighted_n = sum(idx))
        })
        names(group_stats) <- group_levels
      }

      # Pairwise Scheffe comparisons
      pairs <- utils::combn(group_levels, 2)
      for (j in seq_len(ncol(pairs))) {
        g1 <- pairs[1, j]
        g2 <- pairs[2, j]
        s1 <- group_stats[[g1]]
        s2 <- group_stats[[g2]]

        diff <- s1$mean - s2$mean
        se <- sqrt(mse * (1 / s1$weighted_n + 1 / s2$weighted_n))

        f_stat <- diff^2 / (df_between * mse * (1 / s1$weighted_n + 1 / s2$weighted_n))
        p_val <- stats::pf(f_stat, df_between, df_error, lower.tail = FALSE)

        # Critical value for Scheffe
        f_crit <- stats::qf(conf.level, df_between, df_error)
        margin <- sqrt(df_between * f_crit) * se
        ci_lower <- diff - margin
        ci_upper <- diff + margin

        results_list[[length(results_list) + 1]] <- data.frame(
          Factor = factor_name,
          Comparison = paste(g1, "-", g2),
          Estimate = diff,
          conf_low = ci_lower,
          conf_high = ci_upper,
          p_adjusted = p_val,
          stringsAsFactors = FALSE
        )
      }
    }, error = function(e) {
      cli_warn("Scheffe test failed for factor {.var {factor_name}}: {e$message}")
    })
  }

  if (length(results_list) == 0) {
    cli_abort("Scheffe test could not be computed for any factor.")
  }

  results_df <- do.call(rbind, results_list)

  result <- structure(
    list(
      results = results_df,
      conf.level = conf.level,
      call_info = info,
      is_factorial = TRUE,
      is_grouped = FALSE,
      weights = info$weight_name,
      group = paste(info$factors, collapse = " x ")
    ),
    class = "scheffe_test"
  )

  return(result)
}


#' @export
levene_test.factorial_anova <- function(x, center = c("mean", "median"), ...) {
  center <- rlang::arg_match(center)

  if (isTRUE(x$is_grouped)) {
    rows <- lapply(seq_along(x$group_results), function(i) {
      fit <- x$group_results[[i]]
      if (is.null(fit)) return(NULL)
      res <- levene_test.factorial_anova(fit, center = center)$results
      dplyr::bind_cols(x$group_keys[rep(i, nrow(res)), , drop = FALSE], res)
    })
    return(structure(
      list(
        results = dplyr::bind_rows(rows),
        variables = x$call_info$dv,
        group = paste(x$call_info$factors, collapse = " * "),
        weights = x$weights,
        center = center,
        is_grouped = TRUE,
        groups = x$groups,
        original_test = x
      ),
      class = "levene_test"
    ))
  }

  # Recompute if median-based is requested, otherwise return stored result
  if (center == "mean") {
    return(
      structure(
        list(
          results = tibble::tibble(
            Variable = x$call_info$dv,
            F_statistic = x$levene_test$f,
            df1 = x$levene_test$df1,
            df2 = x$levene_test$df2,
            p_value = x$levene_test$p,
            conclusion = ifelse(x$levene_test$p > 0.05,
                                "Variances equal", "Variances unequal")
          ),
          variables = x$call_info$dv,
          group = paste(x$call_info$factors, collapse = " * "),
          weights = x$weights,
          center = center,
          original_test = x
        ),
        class = "levene_test"
      )
    )
  }

  # Median-based: recomputed from the stored cases (with weights: weighted
  # cell medians, rounded case weights as frequencies)
  lev <- .compute_factorial_levene(x$data, x$call_info$dv, x$call_info$factors,
                                   x$call_info$weight_column, center = "median")

  structure(
    list(
      results = tibble::tibble(
        Variable = x$call_info$dv,
        F_statistic = lev$f,
        df1 = lev$df1,
        df2 = lev$df2,
        p_value = lev$p,
        conclusion = ifelse(lev$p > 0.05,
                            "Variances equal", "Variances unequal")
      ),
      variables = x$call_info$dv,
      group = paste(x$call_info$factors, collapse = " * "),
      weights = x$weights,
      center = center,
      original_test = x
    ),
    class = "levene_test"
  )
}


#' Post-hoc tests on a grouped factorial ANOVA: one run per group
#' @noRd
.factorial_posthoc_grouped <- function(x, method, conf.level) {
  fn <- if (method == "tukey") tukey_test.factorial_anova else scheffe_test.factorial_anova
  rows <- lapply(seq_along(x$group_results), function(i) {
    fit <- x$group_results[[i]]
    if (is.null(fit)) return(NULL)
    gi <- x$group_keys[i, , drop = FALSE]
    res <- tryCatch(fn(fit, conf.level = conf.level)$results, error = function(e) {
      .warn_not_computed(paste0(method, "_test"), x$call_info$dv,
                         conditionMessage(e), gi)
      NULL
    })
    if (is.null(res) || nrow(res) == 0) return(NULL)
    dplyr::bind_cols(gi[rep(1, nrow(res)), , drop = FALSE], res)
  })
  structure(
    list(
      results = dplyr::bind_rows(rows),
      conf.level = conf.level,
      call_info = x$call_info,
      is_factorial = TRUE,
      is_grouped = TRUE,
      groups = x$groups,
      weights = x$call_info$weight_name,
      group = paste(x$call_info$factors, collapse = " x ")
    ),
    class = paste0(method, "_test")
  )
}
