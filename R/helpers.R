# Helper Functions for Weighted Statistical Functions
# ===================================================
# This file contains shared utility functions used across all w_* functions
# to ensure consistency and reduce code duplication.

#' @importFrom dplyr %>%
NULL

#' Strip label classes from a numeric vector for computation
#'
#' haven_labelled(_spss) vectors route every `[`, arithmetic and comparison
#' through vctrs S3 dispatch: element-wise loops over them are ~200x
#' slower, and comparisons on labelled_spss vectors with NA and an
#' `na_range` hit haven's lossy-cast check (`if (!any(lossy))` on NA).
#' Computation code therefore works on the bare numbers. Tagged NAs stay
#' NA (their payload bits survive), all attributes are dropped.
#'
#' @param x Numeric vector, possibly haven_labelled
#' @return Bare double/integer vector without attributes
#' @noRd
.plain_numeric <- function(x) {
  as.vector(unclass(x))
}

#' Vectorized NA tags
#'
#' The single reader for tagged-NA letters. vapply(x, haven::na_tag, ...)
#' splits a labelled vector into one vctrs object per element (~75% of
#' codebook() runtime on ALLBUS); haven::na_tag() is itself vectorized.
#' Integers cannot carry tags (and na_tag() errors on them).
#'
#' @param x Numeric vector, possibly haven_labelled
#' @return Character vector: the tag letter, NA for untagged or non-NA (and
#'   for every value when haven is not installed)
#' @noRd
.na_tags <- function(x) {
  x <- .plain_numeric(x)
  if (!is.double(x) || !requireNamespace("haven", quietly = TRUE)) {
    return(rep(NA_character_, length(x)))
  }
  haven::na_tag(x)
}

#' Tags that occur in a vector (data values or value labels)
#'
#' Read from the values, never from the na_tag_map: the map only translates
#' tags into original codes and is lost when rows with different maps are
#' bound (vctrs) or when tags were created with haven alone.
#'
#' @param x Any vector, or NULL
#' @return Sorted unique tags; character(0) without tagged NAs or haven
#' @noRd
.tags_in <- function(x) {
  if (!is.double(x) || !anyNA(.plain_numeric(x))) return(character(0))
  sort(unique(.na_tags(x)))
}

#' Order tags by their original code, tags without a code last
#' @noRd
.sort_tags <- function(tags, tag_map) {
  tags <- sort(tags)
  tags[order(match(tags, names(sort(tag_map))))]
}

#' Display form of missing types: original code, else the native or haven tag
#'
#' @param tags Character vector of tags
#' @param x The vector they come from (na_tag_map and na_tag_format donor)
#' @return Character vector, e.g. "97", ".a" (Stata), ".A" (SAS) or "NA(a)"
#' @noRd
.tag_display <- function(tags, x) {
  tag_map <- attr(x, "na_tag_map", exact = TRUE)
  fallback <- switch(attr(x, "na_tag_format", exact = TRUE) %||% "none",
    stata = paste0(".", tags, recycle0 = TRUE),
    sas = paste0(".", toupper(tags), recycle0 = TRUE),
    paste0("NA(", tags, ")", recycle0 = TRUE)
  )
  hit <- match(tags, names(tag_map))
  ifelse(is.na(hit), fallback, as.character(tag_map)[hit])
}

#' Tag characters for user-missing codes
#'
#' The single pool from which numeric missing codes get their tagged-NA
#' characters (62 per variable). No two tags may differ only in case:
#' current haven lowercases tags (tidyverse/haven#787), so an "A" tag would
#' become the same tagged NA as "a". Hence a-z, 0-9 and 26 ASCII symbols
#' instead of A-Z.
#'
#' @return Character vector of 62 single-character tags, in assignment order
#' @noRd
.na_tag_pool <- function() {
  c(letters, as.character(0:9),
    strsplit("!#$%&()*+,-/:;<=>?@[]^{|}~", "", fixed = TRUE)[[1]])
}

# Weight Validation Functions
# ---------------------------

#' Check if weights are valid (similar to datawizard)
#' @param weights Numeric vector of weights
#' @return Logical indicating if weights are valid
#' @noRd
.are_weights <- function(weights) {
  !is.null(weights) && is.numeric(weights) && length(weights) > 0
}

#' Validate weights (similar to datawizard)
#' @param weights Numeric vector of weights
#' @param verbose Logical; if TRUE, show warnings
#' @return Logical indicating if weights are positive
#' @noRd
.validate_weights <- function(weights, verbose = TRUE) {
  if (!.are_weights(weights)) {
    return(FALSE)
  }

  pos <- all(weights > 0, na.rm = TRUE)

  if (isTRUE(!pos) && isTRUE(verbose)) {
    cli_warn("Some weights were negative or zero. Weighting not carried out.")
  }

  pos
}

#' Enforce the package-wide weights policy
#'
#' Single policy applied by every weighted entry point: weights must be
#' numeric, finite and non-negative, otherwise the call errors. Zero weights are
#' allowed (the case contributes nothing to weighted sums; SPSS likewise
#' excludes zero-weighted cases), NA weights are handled by each caller's
#' na.rm logic. This replaces the historical mix of silent
#' fall-back-to-unweighted, warn-and-continue, and no validation at all,
#' which produced different results for the same input depending on the
#' entry point.
#'
#' @param weights Numeric vector of weights (NULL is allowed and ignored)
#' @param name Optional display name of the weights variable for messages
#' @return invisible(TRUE); errors on violation
#' @noRd
.check_weights <- function(weights, name = NULL, call = rlang::caller_env()) {
  if (is.null(weights)) return(invisible(TRUE))
  label <- if (!is.null(name)) paste0("Weights variable {.var ", name, "}") else "Weights"
  if (!is.numeric(weights)) {
    cli_abort(paste0(label, " must be numeric, not {.cls {class(weights)[1]}}."),
              call = call)
  }
  n_inf <- sum(is.infinite(.plain_numeric(weights)))
  if (n_inf > 0) {
    cli_abort(c(
      paste0(label, " must be finite numbers."),
      "x" = "{n_inf} infinite weight{?s} found.",
      "i" = "An infinite weight usually comes from dividing by 0, e.g. {.code 1 / p} with p = 0."
    ), call = call)
  }
  n_neg <- sum(.plain_numeric(weights) < 0, na.rm = TRUE)
  if (n_neg > 0) {
    cli_abort(c(
      paste0(label, " must not contain negative values."),
      "x" = "{n_neg} negative weight{?s} found.",
      "i" = "Negative weights are not meaningful for survey analysis."
    ), call = call)
  }
  invisible(TRUE)
}

#' Warn about weights that sum to far less than the number of cases
#'
#' mariposa uses SPSS frequency-weight semantics: the sum of the weights is
#' the sample size N (standard errors, degrees of freedom, p-values). Weights
#' normalised to sum to 1, or probabilities used as weights, make N tiny
#' and the results meaningless, without any error. Design weights average
#' about 1 and filter weights are 0 or 1, so the check uses the mean of the
#' positive weights; a mean below 0.2 means the weights sum to less than a
#' fifth of the cases that carry weight. Results are not changed.
#'
#' @param weights Bare numeric weights (already checked by .check_weights())
#' @param name Display name of the weights variable
#' @return invisible(NULL)
#' @noRd
.warn_low_weight_sum <- function(weights, name, call = rlang::caller_env()) {
  pos <- weights[!is.na(weights) & weights > 0]
  if (length(pos) < 2 || mean(pos) >= 0.2) return(invisible(NULL))
  total <- format(signif(sum(pos), 3), big.mark = ",")
  n_cases <- format(length(pos), big.mark = ",")
  cli_warn(c(
    "The weights in {.var {name}} sum to {total} for {n_cases} cases.",
    "i" = "As in SPSS, weights count as frequency weights: their sum is the sample size used for standard errors, degrees of freedom and p-values.",
    "i" = "Rescale them to the number of cases, e.g. {.code {name} / mean({name})}."
  ), call = call)
  invisible(NULL)
}

# Data Processing Functions
# -------------------------

#' Process variable selection using tidyselect
#' @description
#' Central function for processing variable selection expressions using tidyselect.
#' Handles the ... expressions passed to statistical functions and returns a named
#' vector of column positions.
#'
#' Labelled columns load haven's namespace (.ensure_haven()): without it,
#' comparisons on haven_labelled vectors fail (data restored by readRDS()).
#'
#' A named argument in `...` is refused (.check_dot_names()): a misspelled
#' argument (`weight =`, `na_rm =`, `groups =`) used to become a tidyselect
#' rename and produced an unweighted result, a garbage row, or an unrelated
#' error.
#'
#' Grouping columns of grouped data are dropped from the selection
#' (.drop_grouping_vars(), as dplyr::across() does) unless
#' `drop_groups = FALSE` (transformations such as rec() may recode a
#' grouping variable).
#'
#' @param data A data frame
#' @param ... Variable selection expressions (tidyselect compatible)
#' @param drop_groups Drop the grouping columns of grouped data from the
#'   selection (with a message)?
#' @param call Environment of the user-facing function (its formals are used
#'   for the "Did you mean" suggestions of misspelled arguments)
#' @return Named integer vector of column positions
#' @noRd
.process_variables <- function(data, ..., drop_groups = TRUE,
                               call = rlang::caller_env()) {
  if (!is.data.frame(data)) {
    cli_abort("{.arg data} must be a data frame.", call = call)
  }
  .ensure_haven(data, call = call)
  .check_dot_names(names(rlang::enquos(...)), call = call)

  vars <- tidyselect::eval_select(rlang::expr(c(...)), data, error_call = call)

  if (length(vars) == 0) {
    cli_abort("No variables selected. Please specify at least one variable.", call = call)
  }

  # Analyses (drop_groups = TRUE) need cases; transformations may pass an
  # empty data frame through. Without this, 0-row data ended in base-R
  # errors deep inside (e.g. "Ersetzung hat 1 Zeile, Daten haben 0").
  if (drop_groups && nrow(data) == 0) {
    cli_abort(c("{.arg data} has no rows, so there is nothing to analyse.",
                "i" = "Check the filter or subset that produced it."),
              call = call)
  }

  if (drop_groups) vars <- .drop_grouping_vars(data, vars, call = call)
  vars
}

#' Process weights parameter
#' @description
#' Central function for processing the weights parameter in statistical
#' functions (the single weights entry point of the package). Accepted forms:
#' - a bare column name: `weights = sampling_weight`
#' - a column name as string: `weights = "sampling_weight"`,
#'   `weights = all_of(w)`, `weights = !!w`
#' - an expression evaluated with the data as mask:
#'   `weights = sampling_weight * 2`, `weights = survey_data$sampling_weight`,
#'   or a numeric vector from the environment (`weights = wts`); it must give
#'   one value per row (a single number is recycled). Its text is the
#'   display name, and the values are stored in `data` under that name so
#'   grouped code paths can re-read them.
#' A bare name that is not a column but holds a column name (`w <- "wt"`;
#' `weights = w`) is refused with a pointer to all_of().
#'
#' @param data A data frame
#' @param weights_quo Quoted expression for weights (from rlang::enquo)
#' @return List with vector (bare numeric vector or NULL), name (character
#'   or NULL) and data (the data with the stripped weights column)
#' @noRd
.process_weights <- function(data, weights_quo, call = rlang::caller_env()) {
  # Also the entry of the functions without .process_variables() (crosstab,
  # the regressions, codebook, ...): labelled data need haven's methods
  .ensure_haven(data, call = call)
  # SPSS user-missing values of haven::read_sav(user_na = TRUE) data become
  # missing types (tagged NAs), as with read_spss(). The analyses compute on
  # the raw codes: describe(), frequency(), mann_whitney(), reliability() and
  # others counted "Refused" (9) as a valid value. This is the data entry of
  # every analysis that takes weights.
  data <- .ensure_tagged_na_format(data)
  if (rlang::quo_is_null(weights_quo)) {
    return(list(vector = NULL, name = NULL, data = data))
  }

  expr <- rlang::quo_get_expr(weights_quo)
  if (rlang::is_string(expr) ||
      (rlang::is_symbol(expr) && rlang::as_string(expr) %in% names(data))) {
    weights_name <- rlang::as_string(expr)
    if (!weights_name %in% names(data)) {
      cli_abort("Weights variable {.var {weights_name}} not found in data.", call = call)
    }
    weights_vec <- data[[weights_name]]
  } else if (rlang::is_call(expr, c("all_of", "any_of"))) {
    pos <- tidyselect::eval_select(weights_quo, data, error_call = call)
    if (length(pos) != 1) {
      cli_abort(c(
        "{.arg weights} must select exactly one variable.",
        "x" = "It selects {length(pos)}."
      ), call = call)
    }
    weights_name <- names(pos)
    weights_vec <- data[[weights_name]]
  } else {
    weights_name <- paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
    weights_vec <- .eval_weights_expr(data, weights_quo, weights_name, call)
    # weights = w with w <- NULL (the default of a wrapper function, as in
    # lm()) means unweighted; it used to be "Weights variable `w` not found"
    if (is.null(weights_vec)) {
      return(list(vector = NULL, name = NULL, data = data))
    }
  }

  if (!is.numeric(weights_vec)) {
    cli_abort(
      "Weights variable {.var {weights_name}} must be numeric, not {.cls {class(weights_vec)[1]}}.",
      call = call
    )
  }

  # Downstream code works on bare numbers: an SPSS weight
  # (haven_labelled_spss with na_range) fails every comparison once it
  # contains NA (see .plain_numeric). Callers take `data` back so later
  # reads of the weights column see the stripped vector too.
  weights_vec <- .plain_numeric(weights_vec)
  data[[weights_name]] <- weights_vec

  .check_weights(weights_vec, weights_name, call = call)
  # Without any positive weight every case is excluded (SPSS: no valid
  # cases); the analyses used to fail deep inside with base-R errors
  if (length(weights_vec) > 0 && !any(weights_vec > 0, na.rm = TRUE)) {
    cli_abort(c(
      "Weights variable {.var {weights_name}} has no positive value.",
      "x" = "All weights are zero or missing, so every case would be excluded."
    ), call = call)
  }
  .warn_low_weight_sum(weights_vec, weights_name, call = call)

  list(vector = weights_vec, name = weights_name, data = data)
}

#' Process weights for the procedures that round case weights (SPSS)
#'
#' SPSS NPAR TESTS and NONPAR CORR replicate each case as many times as its
#' weight, rounded to the nearest integer, indicates. The rounded weights go
#' into an extra column: rounding the weights column in place would change
#' the values of that variable when it is analysed as well (everything()).
#'
#' Design weights near 1 all round to 1, so the result is the unweighted
#' one; that, and cases lost because their weight rounds to 0, is said in
#' a warning (`no_effect` lets the print methods repeat it).
#'
#' @inheritParams .process_weights
#' @return list: name (weights variable, NULL without weights), column (name
#'   of the column with the rounded weights, or NULL), data, no_effect
#' @noRd
.process_rounded_weights <- function(data, weights_quo,
                                     call = rlang::caller_env()) {
  info <- .process_weights(data, weights_quo, call = call)
  if (is.null(info$name)) {
    return(list(name = NULL, column = NULL, data = info$data,
                no_effect = FALSE))
  }
  w_name <- info$name
  rounded <- .w_round_case_weights(info$vector)
  positive <- !is.na(info$vector) & info$vector > 0
  n_lost <- sum(rounded[positive] == 0)

  if (any(positive) && n_lost == sum(positive)) {
    cli_abort(c(
      "All weights of {.var {w_name}} round to 0, so no case is left.",
      "i" = "As in SPSS, this procedure rounds each case weight to a whole number.",
      "i" = "Rescale the weights to a mean of 1, e.g. {.code w / mean(w)}."
    ), call = call)
  }

  no_effect <- any(positive) && all(rounded[positive] == 1) &&
    any(info$vector[positive] != 1)
  if (no_effect) {
    cli_warn(c(
      "The weights have no effect: all weights of {.var {w_name}} round to 1.",
      "i" = "As in SPSS, this procedure rounds each case weight to a whole number, so the result is the unweighted one."
    ))
  } else if (n_lost > 0) {
    cli_warn(c(
      "{n_lost} case{?s} {?is/are} left out: {?its/their} weight in {.var {w_name}} rounds to 0.",
      "i" = "As in SPSS, this procedure rounds each case weight to a whole number."
    ))
  }

  column <- ".rounded_case_weight"
  info$data[[column]] <- rounded
  list(name = w_name, column = column, data = info$data,
       no_effect = no_effect)
}

#' Calculate effective sample size for weighted data
#' @param weights Numeric vector of weights
#' @return Effective sample size
#' @noRd
.effective_n <- function(weights) {
  if (is.null(weights) || !.are_weights(weights)) {
    return(length(weights))
  }
  sum(weights, na.rm = TRUE)^2 / sum(weights^2, na.rm = TRUE)
}

# Value Label Functions
# --------------------

#' Get value labels for a variable
#' @param x The data vector (factor or haven-labelled)
#' @param freq_names Values to look up labels for
#' @return Character vector of labels (or empty strings if no labels)
#' @noRd
get_value_labels <- function(x, freq_names) {
  if (is.factor(x)) {
    factor_levels <- levels(x)
    ifelse(is.na(freq_names), NA, factor_levels[match(freq_names, factor_levels)] %||% as.character(freq_names))
  } else if (!is.null(attr(x, "labels"))) {
    value_labels <- attr(x, "labels")
    ifelse(is.na(freq_names), NA, names(value_labels)[match(freq_names, value_labels)] %||% as.character(freq_names))
  } else {
    # For variables without value labels, return empty strings instead of duplicating values
    rep("", length(freq_names))
  }
}

#' Build a named vector mapping raw values to display labels
#' @param x The original data vector (factor or haven-labelled)
#' @return Named character vector (names = raw values as strings, values = display labels).
#'   Returns NULL if no meaningful labels exist.
#' @noRd
.build_label_map <- function(x) {
  if (is.factor(x)) {
    lvls <- levels(x)
    # Check if levels are just sequential numbers (not meaningful)
    numeric_levels <- suppressWarnings(as.numeric(lvls))
    if (all(!is.na(numeric_levels) & numeric_levels == seq_along(lvls))) {
      return(NULL)
    }
    # Factor levels are the labels; map level string to itself
    result <- stats::setNames(lvls, lvls)
    return(result)
  }
  if (!is.null(attr(x, "labels"))) {
    value_labels <- attr(x, "labels")
    # Map: names are the raw numeric values (as strings), values are the label text
    result <- stats::setNames(names(value_labels), as.character(value_labels))
    return(result)
  }
  return(NULL)
}

#' Truncate labels that exceed a maximum width
#' @param labels Character vector of labels
#' @param max_width Maximum character width
#' @return Character vector with truncated labels
#' @noRd
.truncate_labels <- function(labels, max_width = 20) {
  ifelse(nchar(labels) > max_width,
         paste0(substr(labels, 1, max_width - 3), "..."),
         labels)
}

#' Apply label map to a set of level names and truncate
#' @param levels Character vector of raw level names
#' @param label_map Named character vector from .build_label_map(), or NULL
#' @param max_width Maximum character width for truncation
#' @return Character vector of display labels
#' @noRd
.apply_labels <- function(levels, label_map, max_width = 20) {
  if (is.null(label_map)) return(levels)
  mapped <- label_map[levels]
  display <- ifelse(is.na(mapped), levels, mapped)
  .truncate_labels(display, max_width)
}

#' Relabel a matrix's dimnames using label maps
#' @param mat A matrix with dimnames
#' @param label_maps Named list of label maps (one per dimension)
#' @param max_width Maximum character width for truncation
#' @return Matrix with relabelled dimnames
#' @noRd
.relabel_matrix <- function(mat, label_maps, max_width = 20) {
  if (is.null(mat) || is.null(label_maps)) return(mat)
  dn <- dimnames(mat)
  for (i in seq_along(dn)) {
    dim_name <- names(dn)[i]
    lm <- label_maps[[dim_name]]
    if (!is.null(lm)) {
      dn[[i]] <- .apply_labels(dn[[i]], lm, max_width)
    }
  }
  dimnames(mat) <- dn
  mat
}

#' Require the haven package for an import/export feature
#'
#' Central guard replacing 20+ hand-rolled requireNamespace blocks
#' (pattern borrowed from .check_openxlsx2 in write_xlsx.R).
#'
#' @param purpose Short text naming the feature, e.g. "SPSS import"
#' @noRd
.check_haven <- function(purpose) {
  if (!requireNamespace("haven", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg haven} is required for {purpose}.",
      "i" = "Install it with: {.code install.packages(\"haven\")}"
    ), call = rlang::caller_env())
  }
  invisible(TRUE)
}

#' Error because a removed dot-case argument was used
#'
#' Hard-error stub for dot-case argument names whose deprecation bridge was
#' removed (see VERSIONING_POLICY.md, section 4). Used only in functions
#' whose `...` is consumed by tidyselect: full removal of the formal would
#' let the old name land silently in `...` and be misinterpreted as a
#' variable selection. Keeping the formal as a `NULL` sentinel guarantees a
#' clear error instead.
#'
#' @param old_name The removed dot-case argument name (string)
#' @param new_name The replacement snake_case argument name (string)
#' @noRd
.stop_removed_arg <- function(old_name, new_name) {
  cli::cli_abort(
    "The {.arg {old_name}} argument was removed in mariposa 0.6.9; use {.arg {new_name}} instead.",
    call = rlang::caller_env()
  )
}

#' Grouping variable as a factor in SPSS order with value labels
#'
#' SPSS orders groups by code and shows value labels. Used by the tests that
#' split by a `group` variable so that (a) a numeric or labelled grouping
#' variable is ordered by value, not by first appearance in the data (the
#' sign of t no longer depends on row order), and (b) labelled codes are
#' displayed with their value labels ("East" instead of "1"). Factors are
#' returned unchanged; values without a label keep their code as level
#' name; missing values (including tagged NAs) stay NA. Duplicate label
#' texts (ALLBUS uses ".." for unlabelled scale points) get their code
#' appended so distinct groups are never merged.
#'
#' @param g Grouping vector
#' @return A factor
#' @noRd
.group_factor <- function(g) {
  if (is.factor(g)) return(g)
  if (inherits(g, "haven_labelled")) {
    v <- .plain_numeric(g)
    vals <- sort(unique(v[!is.na(v)]))
    lv <- as.character(vals)
    labs <- attr(g, "labels", exact = TRUE)
    if (!is.null(labs)) {
      labs <- labs[!is.na(labs)]
      hit <- match(vals, .plain_numeric(labs))
      lv[!is.na(hit)] <- names(labs)[hit[!is.na(hit)]]
    }
    dup <- lv %in% lv[duplicated(lv)]
    lv[dup] <- paste0(lv[dup], " (", vals[dup], ")")
    return(factor(match(v, vals), levels = seq_along(vals), labels = lv))
  }
  factor(g)
}

# Entry helpers (argument and input handling)
# -------------------------------------------

#' Evaluate a weights expression with the data as mask
#'
#' Used by .process_weights() for everything that is not a column name:
#' `sampling_weight * 2`, `survey_data$sampling_weight`, a numeric vector
#' from the environment. A single number is recycled to all rows; any other
#' length than nrow(data) is an error.
#'
#' @return The weights vector (not yet checked for type)
#' @noRd
.eval_weights_expr <- function(data, weights_quo, name, call) {
  expr <- rlang::quo_get_expr(weights_quo)
  env <- rlang::quo_get_env(weights_quo)
  not_found <- function() {
    cli_abort("Weights variable {.var {name}} not found in data.", call = call)
  }
  vec <- tryCatch(
    rlang::eval_tidy(weights_quo, data),
    error = function(e) {
      if (rlang::is_symbol(expr)) not_found()
      if (rlang::is_call(expr, c("starts_with", "ends_with", "contains", "matches",
                                 "num_range", "everything", "last_col", "where"))) {
        cli_abort(c(
          "{.arg weights} must be one column of {.arg data} or a numeric vector.",
          "i" = "Selection helpers choose the analysis variables; name the weights column, e.g. {.code weights = sampling_weight}."
        ), call = call)
      }
      unknown <- setdiff(all.vars(expr), names(data))
      unknown <- unknown[!vapply(unknown, exists, logical(1), envir = env)]
      cli_abort(c(
        "Could not evaluate {.arg weights} = {.code {name}}.",
        "x" = if (length(unknown) > 0) {
          "{.var {unknown}} {?is/are} neither a column of {.arg data} nor an object."
        } else {
          conditionMessage(e)
        }
      ), call = call)
    }
  )
  if (rlang::is_symbol(expr)) {
    # A bare name that is no column: fine if it holds the weights themselves;
    # a column name in a variable needs all_of() (tidyselect convention)
    if (is.character(vec) && length(vec) == 1 && vec %in% names(data)) {
      cli_abort(c(
        "Weights variable {.var {name}} not found in data.",
        "i" = "{.var {name}} holds the column name {.val {vec}}: use {.code weights = all_of({name})}."
      ), call = call)
    }
    if (is.null(vec)) return(NULL)
    if (!is.atomic(vec)) not_found()
  }
  if (is.null(vec)) return(NULL)
  if (is.character(vec) && length(vec) == 1L && vec %in% names(data)) {
    # weights = c("w") or another expression giving a column name
    return(data[[vec]])
  }
  if (!is.atomic(vec)) {
    cli_abort(c(
      "{.arg weights} must be one column of {.arg data} or a numeric vector.",
      "x" = "{.code {name}} gives {.obj_type_friendly {vec}}.",
      "i" = if (rlang::is_call(expr, c("where", "starts_with", "ends_with", "contains", "matches", "everything", "last_col")))
        "Selection helpers choose the analysis variables; name the weights column, e.g. {.code weights = sampling_weight}."
    ), call = call)
  }
  if (length(vec) == 1L && nrow(data) != 1L) vec <- rep(vec, nrow(data))
  if (length(vec) != nrow(data)) {
    cli_abort(c(
      "{.arg weights} = {.code {name}} must give one value per row.",
      "x" = "It gives {length(vec)} value{?s}; the data have {nrow(data)} row{?s}."
    ), call = call)
  }
  vec
}

#' Drop grouping variables from a variable selection
#'
#' Selecting a grouping column of grouped data (explicitly, or through a
#' helper such as where(is.numeric)) made the analyses crash or misbehave:
#' group_modify() hands each group's data without its grouping columns, and
#' within a group the grouping variable is a constant (correlations with
#' zero SD, reliability using it as an item, t-tests on constant data). As
#' dplyr::across() does, grouping columns are excluded from the analysed
#' variables; a message says so. Called by .process_variables().
#'
#' @param data Data frame (possibly grouped)
#' @param vars Named integer vector from .process_variables()
#' @param call Caller environment for the error
#' @return `vars` without grouping columns; errors when nothing is left
#' @noRd
.drop_grouping_vars <- function(data, vars, call = rlang::caller_env()) {
  if (!inherits(data, "grouped_df")) return(vars)
  grp <- intersect(names(vars), dplyr::group_vars(data))
  if (length(grp) == 0) return(vars)
  vars <- vars[!names(vars) %in% grp]
  if (length(vars) == 0) {
    cli_abort(c(
      "No variables left to analyze.",
      "x" = "{.var {grp}} {?is a/are} grouping variable{?s}; {?it defines/they define} the groups."
    ), call = call)
  }
  cli::cli_inform(
    "Grouping variable{?s} {.var {grp}} {?is/are} not analyzed ({?it defines/they define} the groups)."
  )
  vars
}

#' Check several TRUE/FALSE arguments of the calling function
#'
#' Each name in `args` must be TRUE or FALSE (length 1, not NA). With `data`,
#' the error also covers arguments that a column of the same name took:
#' set_na(data, tag = -9) for a column `tag` gave the value to the argument:
#' "No values specified", or a silent GET in val_labels(data, drop_na = ...).
#' @noRd
.check_flag_args <- function(args, data = NULL, env = rlang::caller_env()) {
  for (a in args) {
    val <- get(a, envir = env)
    if (isTRUE(val) || isFALSE(val)) next
    hint <- if (is.data.frame(data) && a %in% names(data)) {
      paste0("To use the column {.var ", a, "}, write {.code !!\"", a,
             "\" := ...}.")
    }
    cli_abort(c("{.arg {a}} must be TRUE or FALSE.",
                "x" = "You supplied {.code {(.given_text(val))}}.",
                "i" = hint), call = env)
  }
  invisible(TRUE)
}

#' A column name that `data` does not use yet
#'
#' For helper columns the model functions add to the user's data (weights,
#' start values). A fixed name (.wt) overwrote a user column of that name:
#' lm(y ~ .wt, weights = .wt) regressed on the weights.
#' @noRd
.free_name <- function(data, base) {
  name <- base
  i <- 0L
  while (name %in% names(data)) {
    i <- i + 1L
    name <- paste0(base, i)
  }
  name
}

#' Drop the `group =` variable of a test from its analysed variables
#'
#' A selection such as where(is.numeric) easily includes a numeric group code
#' (sex 1/2). Testing it against itself crashed oneway_anova() and gave
#' nonsense rows in mann_whitney() and kruskal_wallis() (U = 0, H = N - 1).
#' Like .drop_grouping_vars() for group_by() columns.
#' @noRd
.drop_test_group <- function(var_names, g_name, call = rlang::caller_env()) {
  if (is.null(g_name) || !g_name %in% var_names) return(var_names)
  var_names <- setdiff(var_names, g_name)
  if (length(var_names) == 0) {
    cli_abort(c(
      "No variables left to analyze.",
      "x" = "{.var {g_name}} is the {.arg group} variable; it defines the groups."
    ), call = call)
  }
  cli::cli_inform(
    "{.var {g_name}} is not analyzed: it is the {.arg group} variable."
  )
  var_names
}

#' Name of the function running in a frame (for messages)
#'
#' For an S3 method the generic the user called (dunn_test, not
#' dunn_test.kruskal_wallis).
#' @return The name, or NA when it cannot be determined
#' @noRd
.frame_fn_name <- function(env) {
  gen <- get0(".Generic", envir = env, inherits = FALSE)
  if (is.character(gen) && length(gen) == 1) return(gen)
  cl <- tryCatch(rlang::frame_call(env), error = function(e) NULL)
  nm <- if (is.call(cl)) tryCatch(rlang::call_name(cl), error = function(e) NULL)
  if (is.null(nm)) NA_character_ else nm
}

#' Closest formal argument name for a misspelled argument
#'
#' Same name up to case and `.`/`_` (na_rm -> na.rm), an abbreviation
#' (weight -> weights, conf -> conf.level) or a small typo (groups -> group,
#' weigths -> weights; utils::adist() <= 2 and shorter than the names).
#'
#' @param nm The name as typed
#' @param candidates Formal argument names
#' @return Character vector of suggestions (empty when nothing is close)
#' @noRd
.closest_arg <- function(nm, candidates) {
  candidates <- setdiff(candidates, "...")
  if (length(candidates) == 0 || !nzchar(nm)) return(character(0))
  norm <- function(s) gsub("[._]", "", tolower(s))
  hit <- candidates[norm(candidates) == norm(nm)]
  if (length(hit) > 0) return(hit[1])
  if (nchar(nm) >= 2) {
    hit <- candidates[startsWith(candidates, nm)]
    if (length(hit) > 0) return(hit)
  }
  d <- utils::adist(nm, candidates)[1, ]
  ok <- d <= 2 & d < nchar(nm) & d < nchar(candidates)
  if (any(ok)) return(candidates[ok][which.min(d[ok])])
  character(0)
}

#' Escape braces for cli/glue interpolation
#' @noRd
.cli_escape <- function(x) {
  gsub("}", "}}", gsub("{", "{{", x, fixed = TRUE), fixed = TRUE)
}

#' Refuse named arguments in a variable-selection `...`
#'
#' In functions whose `...` selects variables, a named argument is either a
#' misspelled argument (`weight = w` for `weights`, `na_rm = TRUE`,
#' `groups = g`) or a tidyselect rename that the analyses do not support.
#' Both used to be passed on to tidyselect: the analysis ran unweighted with
#' a bogus extra "variable" row, or failed with an unrelated error
#' ("Variable weight is not numeric", "Exactly two variables must be
#' specified"). The error names the closest formal argument of the
#' user-facing function (found from `call`).
#'
#' @param dot_names Names of the `...` arguments ("" for unnamed)
#' @param call Environment of the user-facing function
#' @param selection Is `...` a variable selection (explain renames)?
#' @noRd
.check_dot_names <- function(dot_names, call = rlang::caller_env(),
                             selection = TRUE) {
  dot_names <- dot_names[!is.na(dot_names) & nzchar(dot_names)]
  if (length(dot_names) == 0) return(invisible(TRUE))

  fn <- tryCatch(rlang::frame_fn(call), error = function(e) NULL)
  candidates <- if (is.function(fn)) names(formals(fn)) else character(0)
  # Removed dot-case arguments kept as error sentinels (show.na next to
  # show_na) are no suggestion
  dotted <- grepl(".", candidates, fixed = TRUE) &
    gsub(".", "_", candidates, fixed = TRUE) %in% candidates
  candidates <- candidates[!dotted]
  fn_name <- .frame_fn_name(call)
  where <- if (is.na(fn_name)) "" else paste0(" of {.fn ", .cli_escape(fn_name), "}")

  bullets <- character(0)
  for (nm in dot_names) {
    sug <- .closest_arg(nm, candidates)
    if (length(sug) > 0) {
      sug_txt <- paste0("{.arg ", .cli_escape(sug), "}", collapse = ", ")
      bullets <- c(bullets, i = paste0("Did you mean ", sug_txt, " instead of {.arg ",
                                       .cli_escape(nm), "}?"))
    }
  }
  if (length(bullets) == 0 && selection) {
    bullets <- c(
      i = "Variables in {.arg ...} are selected without names; a name would rename the variable, which is not supported here.",
      i = "Rename the variable beforehand if needed, e.g. with {.fn dplyr::rename}."
    )
  } else if (length(bullets) == 0 && !is.na(fn_name)) {
    bullets <- c(i = paste0("See {.code ?", .cli_escape(fn_name), "} for the arguments."))
  }
  cli_abort(c(
    paste0("Unknown argument{?s} {.arg {dot_names}}", where, "."),
    bullets
  ), call = call)
}

#' Refuse any argument in an unused `...`
#'
#' For functions whose `...` is not used (fisher_test(), mcnemar_test()) or
#' not used in a mode (the vector input of the w_* functions and std()):
#' arguments there were silently ignored, e.g. `w_mean(x, weight = w)` inside
#' summarise() computed an unweighted mean.
#'
#' @param ... The function's `...`
#' @param call Environment of the user-facing function
#' @noRd
.check_dots_unused <- function(..., call = rlang::caller_env()) {
  n <- ...length()
  if (n == 0) return(invisible(TRUE))
  .check_dot_names(names(rlang::enquos(...)), call = call, selection = FALSE)
  fn_name <- .frame_fn_name(call)
  cli_abort(c(
    "{n} unused argument{?s} in {.arg ...}.",
    "i" = if (!is.na(fn_name)) paste0("See {.code ?", .cli_escape(fn_name), "} for the arguments.")
  ), call = call)
}

#' Refuse partially matched argument names
#'
#' R matches abbreviated argument names (`weight =` for `weights`,
#' `percent =` for `percentages`) for formals before `...`, but not for
#' formals after it. mariposa's analysis functions accept full argument
#' names only, so that `weight =` behaves the same everywhere: an error with
#' the full name instead of silently working in some functions and being
#' taken as a variable in others. Call at the top of functions whose formals
#' can be partially matched.
#'
#' @param env The function's environment
#' @noRd
.reject_partial_args <- function(env = rlang::caller_env()) {
  cl <- tryCatch(rlang::frame_call(env), error = function(e) NULL)
  fn <- tryCatch(rlang::frame_fn(env), error = function(e) NULL)
  if (!is.call(cl) || !is.function(fn)) return(invisible(TRUE))
  given <- rlang::names2(as.list(cl)[-1])
  given <- given[nzchar(given)]
  if (length(given) == 0) return(invisible(TRUE))
  fmls <- names(formals(fn))
  dots_at <- match("...", fmls)
  matchable <- if (is.na(dots_at)) fmls else fmls[seq_len(dots_at - 1L)]
  partial <- given[!given %in% fmls &
                     vapply(given, function(g) any(startsWith(matchable, g)), logical(1))]
  if (length(partial) == 0) return(invisible(TRUE))
  nm <- partial[1]
  full <- matchable[startsWith(matchable, nm)][1]
  fn_name <- .frame_fn_name(env)
  where <- if (is.na(fn_name)) "" else paste0(" of {.fn ", .cli_escape(fn_name), "}")
  cli_abort(c(
    paste0("Unknown argument {.arg {nm}}", where, "."),
    "i" = "Did you mean {.arg {full}}? Argument names must be written in full."
  ), call = env)
}

#' Load haven when labelled data meet an unloaded haven namespace
#'
#' haven is only suggested. A data set restored with readRDS() keeps its
#' haven_labelled columns, but without haven's namespace their vctrs
#' methods are not registered: comparisons, `%in%`, as.character() and
#' arithmetic on them fail ("Can't convert <haven_labelled> to
#' <character>", "<haven_labelled_spss> * <double> is not permitted").
#' Loading the namespace registers the methods. Called by the entry helpers
#' (.process_variables(), .process_weights()) and the w_* vector mode.
#'
#' @param x A data frame or a vector
#' @noRd
.ensure_haven <- function(x, call = rlang::caller_env()) {
  if (isNamespaceLoaded("haven")) return(invisible(TRUE))
  labelled <- if (is.data.frame(x)) {
    any(vapply(x, inherits, logical(1), what = "haven_labelled"))
  } else {
    inherits(x, "haven_labelled")
  }
  if (labelled && !requireNamespace("haven", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg haven} is required for labelled (SPSS, Stata, SAS) variables.",
      "i" = "Install it with: {.code install.packages(\"haven\")}"
    ), call = call)
  }
  invisible(TRUE)
}

#' Clear error for missing required arguments
#'
#' Called first in exported functions: a missing required argument used to
#' surface as a base-R error from deep inside the function (localized
#' 'Argument "data" fehlt (ohne Standardwert)', an internal name such as
#' 'Argument "x" fehlt' or 'Argument "between_expr" fehlt', "Can't extract
#' column with `g_name`", "no applicable method for ... class NULL").
#'
#' @param args Names of the required arguments of the calling function
#' @param hint Optional extra hint (cli markup without interpolation)
#' @param env The calling function's environment
#' @noRd
.check_required <- function(args, hint = NULL, env = rlang::caller_env()) {
  miss <- args[vapply(args, function(a) eval(call("missing", as.name(a)), env),
                      logical(1))]
  if (length(miss) == 0) return(invisible(TRUE))
  # A misspelled name in `...` (grp = for group) is the better message
  fn <- tryCatch(rlang::frame_fn(env), error = function(e) NULL)
  if (is.function(fn) && "..." %in% names(formals(fn))) {
    .check_dot_names(eval(quote(...names()), env), call = env)
  }
  fn_name <- .frame_fn_name(env)
  needs <- if (length(args) > 1 && !is.na(fn_name)) {
    paste0("{.fn ", .cli_escape(fn_name), "} needs {.arg {args}}.")
  }
  cli_abort(c(
    "Argument{?s} {.arg {miss}} {?is/are} missing, with no default.",
    "i" = needs,
    "i" = hint
  ), call = env)
}

#' Select the variables of a named argument (`group =`, `row =`, `dv =`, ...)
#'
#' The single entry for every argument that names variables outside `...`:
#' a column name, a string, a tidyselect helper (`all_of(v)`, `c(a, b)`) or an
#' injected name (`!!v`), with the same rules as in `...`. Several functions
#' used rlang::as_name() instead, so `all_of(v)` failed with "Can't convert
#' a call to a string" there. An expression (`group = region == "East"`)
#' failed with the localized "object 'region' not found" inside a tidyselect
#' error.
#'
#' @param data Data frame
#' @param quo Quosure of the argument
#' @param arg Name of the argument, for messages
#' @param max Largest number of variables (1 for a single variable)
#' @param min Smallest number of variables
#' @param expr_hint Hint for an expression instead of a name (cli markup,
#'   `{txt}` is the expression); NULL for the default
#' @return Character vector of column names
#' @noRd
.select_vars <- function(data, quo, arg, max = 1L, min = 1L, expr_hint = NULL,
                         call = rlang::caller_env()) {
  expr <- rlang::quo_get_expr(quo)
  txt <- paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
  selectors <- c("all_of", "any_of", "starts_with", "ends_with", "contains",
                 "matches", "num_range", "where", "last_col", "everything",
                 "c", ":", "-", "!", "(")
  pos <- tryCatch(
    tidyselect::eval_select(rlang::expr(!!quo), data = data, error_call = call),
    error = function(e) {
      if (rlang::is_call(expr) && !rlang::is_call(expr, selectors)) {
        one <- if (max == 1L) "one variable" else "variables"
        cli_abort(c(
          "{.arg {arg}} must name {one} of {.arg data}.",
          "x" = "{.code {txt}} is an expression, not a variable name.",
          "i" = expr_hint %||% "Create the variable first, e.g. {.code data |> mutate(v = {txt})}, then use {.code {arg} = v}."
        ), call = call)
      }
      stop(e)
    }
  )
  if (length(pos) < min || length(pos) > max) {
    need <- if (max == 1L) "exactly one variable" else
      if (is.finite(max)) "{min} to {max} variables" else "at least {min} variable{?s}"
    cli_abort(c(
      paste0("{.arg {arg}} must select ", need, "."),
      "x" = if (length(pos) == 0) "{.code {txt}} selects none." else
        "{.code {txt}} selects {length(pos)}: {.var {names(pos)}}."
    ), call = call)
  }
  names(pos)
}

#' Select the grouping variable of a test (`group =`)
#' @noRd
.select_group <- function(data, group_quo, call = rlang::caller_env()) {
  .select_vars(data, group_quo, "group",
               expr_hint = "Create the grouping variable first, e.g. {.code data |> mutate(g = {txt})}, then use {.code group = g}.",
               call = call)
}

#' Clear error when a value argument cannot be evaluated
#'
#' For arguments that take a value, not a column name (a formula, a pattern,
#' a path, a data frame): a bare column name there failed with the localized
#' "Objekt 'age' nicht gefunden". Forces the argument and names it.
#'
#' @param arg Name of the argument (string)
#' @param what What the argument must be (cli markup), e.g. "a file path"
#' @param hint Optional extra hint (cli markup without interpolation)
#' @param env The calling function's environment
#' @return The value of the argument (invisibly)
#' @noRd
.check_value_arg <- function(arg, what, hint = NULL, env = rlang::caller_env()) {
  tryCatch(
    invisible(eval(as.name(arg), env)),
    error = function(e) {
      expr <- eval(call("substitute", as.name(arg)), env)
      txt <- paste(trimws(deparse(expr, width.cutoff = 500L)), collapse = " ")
      cli_abort(c(
        paste0("{.arg {arg}} must be ", what, "."),
        "x" = if (is.symbol(expr)) {
          "Object {.code {txt}} not found (a variable name is not accepted here)."
        } else {
          "{.code {txt}} could not be evaluated: {conditionMessage(e)}"
        },
        "i" = hint
      ), call = env)
    }
  )
}

# ============================================================================
# ARGUMENT CHECKS (options of exported functions)
# ============================================================================
# One message per kind of argument instead of base R's localized errors
# ("'arg' sollte eines von ... sein", "Fehlender Wert, wo TRUE/FALSE nötig
# ist", "'probs' nicht in [0, 1]") or a silently wrong result (B = 0 gave
# p = 1, conf.level = 2 an empty interval). Each check names the argument,
# what it accepts and what was given; the error is attributed to the
# user's function (`call`).

#' Short text for a value given to an argument (for "You supplied ...")
#' @noRd
.given_text <- function(x) {
  if (is.null(x)) return("NULL")
  if (is.function(x)) return("a function")
  if (is.atomic(x) && length(x) == 0) {
    return(paste0("an empty ", class(x)[1], " vector"))
  }
  if (is.atomic(x) && length(x) <= 6 && is.null(dim(x))) {
    x <- unclass(x)
    attributes(x) <- NULL
    return(paste(deparse(x, width.cutoff = 200L), collapse = ""))
  }
  if (is.data.frame(x)) return("a data frame")
  paste0("a ", class(x)[1], " of length ", length(x))
}

#' "a", "b" or "c" (quoted values, no comma before "or")
#' @noRd
.or_text <- function(x, quote = TRUE) {
  if (quote) x <- encodeString(as.character(x), quote = "\"")
  n <- length(x)
  if (n <= 1) return(paste(x, collapse = ""))
  paste0(paste(x[-n], collapse = ", "), " or ", x[n])
}

#' Match a character option against its choices
#'
#' The replacement of match.arg() in exported functions: same matching
#' (the full default vector or NULL select the first choice; unambiguous
#' abbreviations are accepted), but a cli error in English that names the
#' argument, the allowed values and the given value instead of base R's
#' localized "'arg' should be one of ...". With `choices` missing they are
#' read from the default of the formal argument, as match.arg(arg) does.
#'
#' @param x The value given
#' @param choices Allowed values
#' @param arg Name of the argument (for the message)
#' @param several_ok Allow more than one value (as match.arg(several.ok))
#' @param hint Optional extra hint (cli markup)
#' @param call Environment of the user-facing function
#' @return The matched choice(s)
#' @noRd
.match_choice <- function(x, choices, arg = rlang::caller_arg(x),
                          several_ok = FALSE, hint = NULL,
                          call = rlang::caller_env()) {
  if (missing(choices)) {
    fn <- tryCatch(rlang::frame_fn(call), error = function(e) NULL)
    choices <- eval(formals(fn)[[arg]], call)
  }
  # NULL or the untouched default vector select the first choice (also
  # with several_ok: the default means "the default", not "all of them")
  if (is.null(x) || identical(x, choices)) return(choices[1L])
  if (is.factor(x)) x <- as.character(x)
  ok_type <- is.character(x) && length(x) >= 1 && !anyNA(x) &&
    (several_ok || length(x) == 1)
  if (ok_type) {
    hit <- pmatch(x, choices, nomatch = 0L, duplicates.ok = TRUE)
    if (all(hit > 0L)) return(unique(choices[hit]))
  }
  one <- if (several_ok) "one or more of" else "one of"
  bad <- if (ok_type) x[pmatch(x, choices, nomatch = 0L, duplicates.ok = TRUE) == 0L] else x
  if (is.character(bad) && length(bad) == 1 && !is.na(bad)) {
    sug <- .closest_arg(bad, choices)
    if (length(sug) == 1) hint <- paste0("Did you mean ", .or_text(sug), "?")
  }
  if (!several_ok && is.character(x) && length(x) > 1) {
    hint <- "Give a single value."
  }
  cli_abort(c(
    paste0("{.arg {arg}} must be ", one, " ", .cli_escape(.or_text(choices)), "."),
    "x" = "You supplied {.code {(.given_text(x))}}.",
    "i" = hint
  ), call = call)
}

#' Check a TRUE/FALSE argument
#' @noRd
.check_flag <- function(x, arg = rlang::caller_arg(x),
                        call = rlang::caller_env()) {
  if (isTRUE(x) || isFALSE(x)) return(invisible(x))
  cli_abort(c(
    "{.arg {arg}} must be TRUE or FALSE.",
    "x" = "You supplied {.code {(.given_text(x))}}."
  ), call = call)
}

#' Check a confidence level: a single number strictly between 0 and 1
#' @noRd
.check_conf_level <- function(x, arg = rlang::caller_arg(x),
                              call = rlang::caller_env()) {
  if (is.numeric(x) && length(x) == 1 && !is.na(x) && x > 0 && x < 1) {
    return(invisible(x))
  }
  cli_abort(c(
    "{.arg {arg}} must be a single number between 0 and 1, for example 0.95.",
    "x" = "You supplied {.code {(.given_text(x))}}."
  ), call = call)
}

#' Check probabilities: numbers in [0, 1] without missing values
#' @noRd
.check_probs <- function(x, arg = rlang::caller_arg(x),
                         call = rlang::caller_env()) {
  if (is.numeric(x) && length(x) >= 1 && !anyNA(x) && all(x >= 0 & x <= 1)) {
    return(invisible(x))
  }
  cli_abort(c(
    "{.arg {arg}} must be numbers between 0 and 1, for example {.code c(0.25, 0.5, 0.75)}.",
    "x" = "You supplied {.code {(.given_text(x))}}."
  ), call = call)
}

#' Check a single finite number (mu, test values)
#' @noRd
.check_number <- function(x, arg = rlang::caller_arg(x),
                          call = rlang::caller_env()) {
  if (is.numeric(x) && length(x) == 1 && is.finite(x)) return(invisible(x))
  cli_abort(c(
    "{.arg {arg}} must be a single finite number.",
    "x" = "You supplied {.code {(.given_text(x))}}."
  ), call = call)
}

#' Check a single whole number of at least `min` (B, digits)
#' @noRd
.check_whole <- function(x, min = 0, arg = rlang::caller_arg(x),
                         call = rlang::caller_env()) {
  if (is.numeric(x) && length(x) == 1 && is.finite(x) &&
      x == round(x) && x >= min) {
    return(invisible(x))
  }
  what <- if (min == 0) "a whole number of 0 or more" else
    if (min == 1) "a positive whole number" else
      paste0("a whole number of ", min, " or more")
  cli_abort(c(
    paste0("{.arg {arg}} must be ", what, "."),
    "x" = "You supplied {.code {(.given_text(x))}}."
  ), call = call)
}

#' Check the `digits` argument of print and summary methods
#' @noRd
.check_digits <- function(x, arg = rlang::caller_arg(x),
                          call = rlang::caller_env()) {
  .check_whole(x, min = 0, arg = arg, call = call)
}

#' `data =` given to a post-hoc generic whose first argument is `x`
#'
#' levene_test(data = df, age, group = g) bound `age` to `x` and failed
#' with the localized "object 'age' not found". For generics with a data
#' frame method (`redirect`) the call is re-run with the data as `x`; the
#' others take a test result, and the error shows the call to run first.
#'
#' @param env Environment of the generic
#' @param first Name of the test that produces the input (for the hint),
#'   or NULL to re-run the call with `x = data`
#' @return NULL when `data =` was not given; else the redirected result
#' @noRd
.posthoc_data_arg <- function(env, first = NULL) {
  nms <- eval(quote(...names()), env)
  if (is.null(nms) || !"data" %in% nms) return(NULL)
  cl <- sys.call(sys.parent())
  args <- as.list(cl)[-1]
  i <- which(names(args) == "data")[1]
  fn_name <- .frame_fn_name(env)
  if (is.null(first)) {
    new_call <- as.call(c(list(cl[[1]]), list(x = args[[i]]), args[-i]))
    return(list(value = eval(new_call, rlang::caller_env(2))))
  }
  # Suggested call: the user's arguments, given to the test that comes first
  rest <- args[-i]
  test_call <- as.call(c(list(as.name(first)), list(args[[i]]), rest))
  txt <- paste(deparse(test_call, width.cutoff = 500L), collapse = " ")
  cli_abort(c(
    paste0("{.fn ", fn_name, "} takes the result of {.fn ", first,
           "}, not {.arg data}."),
    "i" = paste0("Run the test first: {.code ", .cli_escape(txt), " |> ",
                 fn_name, "()}.")
  ), call = env)
}

#' Environment of the user-facing function that is running
#'
#' For errors raised in internal helpers (.parse_rec_rules(),
#' .row_op_matrix(), ...): their header named the helper ("Error in
#' `.parse_rec_rules()`") instead of the function the user called. Walks
#' the call stack outwards to the nearest frame of an exported mariposa
#' function or of a mariposa S3 method; falls back to the helper's caller.
#'
#' @return An environment, for `call =` of cli_abort()
#' @noRd
.user_env <- function() {
  ns <- topenv(environment())
  exports <- getNamespaceExports(ns)
  n <- sys.nframe()
  for (i in rev(seq_len(n - 1L))) {
    fn <- sys.function(i)
    if (!identical(environment(fn), ns)) next
    env <- sys.frame(i)
    if (is.character(get0(".Generic", envir = env, inherits = FALSE))) return(env)
    head <- sys.call(i)[[1]]
    nm <- if (is.name(head)) {
      as.character(head)
    } else if (rlang::is_call(head, c("::", ":::"))) {
      as.character(head[[3]])
    } else {
      ""
    }
    if (nm %in% exports) return(env)
  }
  parent.frame(2)
}
