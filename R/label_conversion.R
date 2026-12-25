# ============================================================================
# Label Conversion Functions
# ============================================================================
# Functions for converting between labelled, factor, character, and numeric
# representations of survey data.


# ============================================================================
# to_label() — Labelled → Factor
# ============================================================================

#' Convert Labelled Variables to Factors
#'
#' @description
#' Converts `haven_labelled` variables to factors, using value labels as
#' factor levels. This is the primary function for making labelled survey
#' data ready for plotting, cross-tabulation, and regression analysis.
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty, converts every `haven_labelled` column whose values are all
#'   value-labelled; metric variables (e.g. age with labels only for its
#'   missing codes), weights and partially labelled variables are left
#'   unchanged with a message. Selected variables are always converted.
#' @param ordered If `TRUE`, creates an ordered factor. Default: `FALSE`.
#' @param drop_na If `TRUE` (default), tagged NAs are converted to regular
#'   `NA` (excluded from factor levels). If `FALSE`, tagged NAs are kept as
#'   factor levels with their label text.
#' @param drop_unused If `TRUE`, removes factor levels with zero observations.
#'   Default: `FALSE`.
#' @param add_non_labelled If `TRUE`, values without labels are included as
#'   factor levels using their numeric value as the level name.
#'   Default: `FALSE` (unlabelled values become `NA`, with a warning naming
#'   the variables).
#' @param drop.na,drop.unused,add.non.labelled Defunct dot-case argument
#'   names, removed in mariposa 0.6.9. Calling the function with any of
#'   them is an error; use the snake_case equivalents instead. (The formals
#'   are retained only so that the old names error clearly instead of being
#'   swallowed by `...`.)
#'
#' @return The input with labelled variables converted to factors. For
#'   single vector input, returns a factor.
#'
#' @details
#' For each labelled variable, the numeric codes are replaced by their
#' associated value labels. The resulting factor levels are ordered by the
#' original numeric values (not alphabetically). Distinct codes that share a
#' label text (e.g. ".." for the unlabelled points of a scale) stay distinct
#' levels with their code appended: `".. (2)"`, `".. (3)"`.
#'
#' The original code of every level is kept in the factor's `"codes"`
#' attribute (a named numeric vector, names = levels), so [to_numeric()]
#' and [to_labelled()] can restore the original values (e.g. 6, 42, 90)
#' instead of renumbering the levels 1, 2, 3. The attribute survives dplyr
#' verbs (`filter()`, `mutate()`, `arrange()`, ...) but, like the variable
#' label, is dropped by base subsetting (`x[i]`) and no longer applies once
#' the levels are renamed or extended.
#'
#' SPSS user-missing codes of a `haven_labelled_spss` vector (from
#' `haven::read_sav(user_na = TRUE)`) are missing values, as in
#' [read_spss()]: they become `NA`, or levels named by their label with
#' `drop_na = FALSE`.
#'
#' String variables with value labels (SPSS string variables read with
#' [read_spss()]) are converted the same way: their text codes are replaced
#' by the labels and user-missing strings become `NA`.
#'
#' ## When to Use This
#'
#' Use `to_label()` when you:
#' \itemize{
#'   \item Want human-readable labels in plots (ggplot2)
#'   \item Need factor variables for regression models
#'   \item Want to create frequency tables with label text
#' }
#'
#' @seealso [to_character()] for character output, [to_labelled()] for the
#'   reverse operation, [val_labels()] for viewing labels
#'
#' @family labels
#'
#' @examples
#' # Convert a single variable
#' to_label(survey_data$gender)
#'
#' # Convert specific columns in a data frame
#' data <- to_label(survey_data, gender, region)
#'
#' # Convert all labelled columns
#' data <- to_label(survey_data)
#'
#' # Keep values without labels as factor levels
#' to_label(survey_data$life_satisfaction, add_non_labelled = TRUE)
#'
#' @export
to_label <- function(data, ..., ordered = FALSE, drop_na = TRUE,
                     drop_unused = FALSE, add_non_labelled = FALSE,
                     drop.na = NULL, drop.unused = NULL,
                     add.non.labelled = NULL) {
  .check_required("data")
  .check_flag_args(c("ordered", "drop_na", "drop_unused", "add_non_labelled"),
                   data)
  # ---- Removed dot-case arguments: hard error (see VERSIONING_POLICY.md, 4).
  # The formals stay as NULL sentinels because `...` is consumed by
  # tidyselect: without them, an old dot-case name would silently be
  # misinterpreted as a variable selection.
  if (!is.null(drop.na)) .stop_removed_arg("drop.na", "drop_na")
  if (!is.null(drop.unused)) .stop_removed_arg("drop.unused", "drop_unused")
  if (!is.null(add.non.labelled)) {
    .stop_removed_arg("add.non.labelled", "add_non_labelled")
  }

  if (!is.data.frame(data)) {
    var_name <- sub(".*\\$", "", deparse(substitute(data))[1])
    data <- .spss_na_as_tags(data)
    .warn_unlabelled_values(list(data), var_name, add_non_labelled)
    return(.to_label_vec(data, ordered, drop_na, drop_unused,
                         add_non_labelled))
  }

  cols <- .label_conversion_cols(data, rlang::enexprs(...),
                                 rlang::expr(c(...)), add_non_labelled,
                                 "to_label")

  for (i in cols) {
    data[[i]] <- .to_label_vec(data[[i]], ordered, drop_na, drop_unused,
                                add_non_labelled)
  }

  data
}


#' Internal: convert a single vector to factor using labels
#' @noRd
.to_label_vec <- function(x, ordered = FALSE, drop_na = TRUE,
                          drop_unused = FALSE, add_non_labelled = FALSE) {
  # Already a factor? Return as-is
  if (is.factor(x)) return(x)
  # SPSS user-missing codes are missing types, not categories
  x <- .spss_na_as_tags(x)

  # String variables with value labels (SPSS A-format, read_spss())
  if (is.character(x) && inherits(x, "haven_labelled")) {
    return(.to_label_chr(x, ordered, drop_na, drop_unused, add_non_labelled))
  }

  labels <- attr(x, "labels", exact = TRUE)

  # No labels: convert to factor using unique values
  if (is.null(labels) || length(labels) == 0L) {
    return(factor(x))
  }

  # Separate valid labels from NA labels
  na_mask <- is.na(labels)
  valid_labels <- labels[!na_mask]
  na_labels <- labels[na_mask]

  # Build level order: sorted by numeric value
  level_order <- sort(valid_labels)
  level_names <- names(level_order)
  level_values <- as.double(.plain_numeric(level_order))
  # Distinct codes sharing a label text (ALLBUS uses ".." for unlabelled
  # scale points) get their code appended, as in .group_factor(): merging
  # them into one level lost data and broke the to_numeric() round trip.
  dup <- level_names %in% level_names[duplicated(level_names)]
  level_names[dup] <- paste0(level_names[dup], " (", level_values[dup], ")")
  # Original code of each level (see "codes" attribute below)
  code_map <- stats::setNames(level_values, level_names)

  # Map data values to label text
  raw <- as.double(.plain_numeric(x))
  mapped <- level_names[match(raw, level_values)]
  mapped[is.na(raw)] <- NA_character_

  # Handle tagged NAs
  if (!isTRUE(drop_na) && length(na_labels) > 0L &&
      requireNamespace("haven", quietly = TRUE)) {
    na_idx <- which(is.na(raw))
    match_idx <- match(.na_tags(raw[na_idx]), .na_tags(na_labels))
    hit <- !is.na(match_idx)
    mapped[na_idx[hit]] <- names(na_labels)[match_idx[hit]]
    # Levels in order of first appearance in the data, as before
    first <- unique(match_idx[hit])
    level_names <- unique(c(level_names, names(na_labels)[first]))
    code_map <- c(code_map, na_labels[first])
  }

  # Handle unlabelled values
  if (isTRUE(add_non_labelled)) {
    unlabelled_mask <- is.na(mapped) & !is.na(raw)
    if (any(unlabelled_mask)) {
      unlabelled_vals <- sort(unique(raw[unlabelled_mask]))
      unlabelled_names <- as.character(unlabelled_vals)
      mapped[unlabelled_mask] <- as.character(raw[unlabelled_mask])
      level_names <- c(level_names, unlabelled_names)
      code_map <- c(code_map, stats::setNames(unlabelled_vals, unlabelled_names))
    }
  }

  result <- factor(mapped, levels = unique(level_names), ordered = ordered)

  if (isTRUE(drop_unused)) {
    result <- droplevels(result)
  }

  # Keep the original code of every level so to_numeric() / to_labelled()
  # can restore 6, 42, 90 instead of renumbering 1..k. A dedicated
  # attribute (not "labels") so functions reading value labels keep
  # treating the result as a plain factor.
  lv <- levels(result)
  attr(result, "codes") <- code_map[match(lv, names(code_map))]

  # Preserve variable label
  var_lbl <- attr(x, "label", exact = TRUE)
  if (!is.null(var_lbl)) attr(result, "label") <- var_lbl

  result
}


#' to_label() for a labelled string variable
#'
#' Same rules as for numeric codes: levels ordered by code, codes sharing a
#' label text stay distinct, SPSS user-missing strings are missing (levels
#' with drop_na = FALSE), unlabelled values NA unless add_non_labelled. The
#' "codes" attribute holds the string codes, so to_labelled() and
#' write_spss() restore the string variable.
#' @noRd
.to_label_chr <- function(x, ordered = FALSE, drop_na = TRUE,
                          drop_unused = FALSE, add_non_labelled = FALSE) {
  raw <- as.character(.plain_numeric(x))
  labels <- attr(x, "labels", exact = TRUE)
  lab_vals <- if (is.null(labels)) character(0) else as.character(unname(labels))
  lab_names <- if (is.null(labels)) character(0) else names(labels)
  miss_vals <- .string_missing_values(x)

  is_na_lab <- lab_vals %in% miss_vals
  valid_vals <- lab_vals[!is_na_lab]
  valid_names <- lab_names[!is_na_lab]
  ord <- order(valid_vals)
  valid_vals <- valid_vals[ord]
  level_names <- valid_names[ord]
  dup <- level_names %in% level_names[duplicated(level_names)]
  level_names[dup] <- paste0(level_names[dup], " (", valid_vals[dup], ")")
  code_map <- stats::setNames(valid_vals, level_names)

  is_miss <- !is.na(raw) & raw %in% miss_vals
  mapped <- level_names[match(raw, valid_vals)]
  mapped[is.na(raw) | is_miss] <- NA_character_

  if (!isTRUE(drop_na) && any(is_na_lab)) {
    na_vals <- lab_vals[is_na_lab]
    na_names <- lab_names[is_na_lab]
    hit <- which(is_miss & raw %in% na_vals)
    if (length(hit) > 0L) {
      idx <- match(raw[hit], na_vals)
      mapped[hit] <- na_names[idx]
      first <- unique(idx)
      level_names <- unique(c(level_names, na_names[first]))
      code_map <- c(code_map, stats::setNames(na_vals[first], na_names[first]))
    }
  }

  if (isTRUE(add_non_labelled)) {
    unl <- is.na(mapped) & !is.na(raw) & !is_miss
    if (any(unl)) {
      vals <- sort(unique(raw[unl]))
      mapped[unl] <- raw[unl]
      level_names <- c(level_names, vals)
      code_map <- c(code_map, stats::setNames(vals, vals))
    }
  }

  result <- factor(mapped, levels = unique(level_names), ordered = ordered)
  if (isTRUE(drop_unused)) result <- droplevels(result)

  lv <- levels(result)
  attr(result, "codes") <- code_map[match(lv, names(code_map))]
  var_lbl <- attr(x, "label", exact = TRUE)
  if (!is.null(var_lbl)) attr(result, "label") <- var_lbl
  result
}


#' SPSS user-missing values of a string variable
#'
#' Strings listed in na_values, or inside na_range (compared as text, as
#' haven does); character(0) for every other vector.
#' @noRd
.string_missing_values <- function(x) {
  if (!is.character(x)) return(character(0))
  out <- as.character(attr(x, "na_values", exact = TRUE))
  rng <- attr(x, "na_range", exact = TRUE)
  if (length(rng) == 2L) {
    raw <- unique(c(as.character(.plain_numeric(x)),
                    as.character(attr(x, "labels", exact = TRUE))))
    raw <- raw[!is.na(raw)]
    out <- c(out, raw[raw >= rng[1] & raw <= rng[2]])
  }
  unique(out)
}


#' Observed valid values of a labelled vector that carry no value label
#'
#' These become NA in to_label()/to_character() unless add_non_labelled =
#' TRUE. Non-labelled inputs (plain numeric, character, factor) are
#' converted by their values and lose nothing: numeric(0).
#' @noRd
.unlabelled_values <- function(x) {
  if (inherits(x, "haven_labelled") && is.character(x)) {
    labels <- attr(x, "labels", exact = TRUE)
    lab_vals <- if (is.null(labels)) character(0) else as.character(labels)
    obs <- .observed_values(x)
    return(sort(obs[!obs %in% lab_vals]))
  }
  if (!inherits(x, "haven_labelled") || !is.numeric(x)) return(numeric(0))
  x <- .spss_na_as_tags(x)
  raw <- as.double(.plain_numeric(x))
  labels <- attr(x, "labels", exact = TRUE)
  lab_vals <- if (is.null(labels)) numeric(0) else as.double(.plain_numeric(labels))
  sort(unique(raw[!is.na(raw) & !(raw %in% lab_vals)]))
}


#' Distinct observed valid values (string user-missing values excluded)
#' @noRd
.observed_values <- function(x) {
  raw <- .plain_numeric(x)
  if (is.character(raw)) {
    raw <- raw[!is.na(raw) & !raw %in% .string_missing_values(x)]
    return(unique(raw))
  }
  raw <- as.double(raw)
  unique(raw[!is.na(raw)])
}


#' Columns to_label()/to_character() convert
#'
#' Without a selection: every haven_labelled column whose observed values
#' are all labelled (with add_non_labelled = TRUE: at least one observed
#' value labelled). Metric variables whose only labels are missing codes
#' (ALLBUS age, isei08), unlabelled weights and partially labelled
#' variables used to become (nearly) all-NA factors; they are left
#' unchanged with one message. An explicit selection converts every
#' selected column and warns about values that become NA.
#' @noRd
.label_conversion_cols <- function(data, dots, select_expr, add_non_labelled,
                                   fn, call = rlang::caller_env()) {
  .check_dot_names(names(dots), call = call)
  if (length(dots) > 0L) {
    # evaluated in the caller's frame, where `...` lives
    cols <- tidyselect::eval_select(select_expr, data, env = call)
    .warn_unlabelled_values(data[cols], names(data)[cols], add_non_labelled,
                            call = call)
    return(cols)
  }

  cols <- which(vapply(data, inherits, logical(1), "haven_labelled"))
  skip <- vapply(cols, function(i) {
    x <- .spss_na_as_tags(data[[i]])
    unlab <- .unlabelled_values(x)
    if (length(unlab) == 0L) return(FALSE)
    if (!isTRUE(add_non_labelled)) return(TRUE)
    # add_non_labelled: skip only variables without any labelled value
    length(unlab) == length(.observed_values(x))
  }, logical(1))

  if (any(skip)) {
    skipped <- names(data)[cols[skip]]
    cli::cli_inform(c(
      "i" = "{.fn {fn}} left {length(skipped)} variable{?s} unchanged whose values are not (all) value-labelled, e.g. metric variables or weights: {.var {skipped}}.",
      " " = "Select a variable explicitly to convert it anyway (with {.code add_non_labelled = TRUE} to keep unlabelled values)."
    ))
  }
  cols[!skip]
}


#' Warn when to_label()/to_character() turn unlabelled values into NA
#' @noRd
.warn_unlabelled_values <- function(columns, var_names, add_non_labelled,
                                    call = rlang::caller_env()) {
  if (isTRUE(add_non_labelled)) return(invisible(NULL))
  lossy <- vapply(columns, function(x) length(.unlabelled_values(x)) > 0L,
                  logical(1))
  if (any(lossy)) {
    cli::cli_warn(c(
      "Values without a value label became {.val NA} in {.var {var_names[lossy]}}.",
      "i" = "Use {.code add_non_labelled = TRUE} to keep them as levels named by their code."
    ), call = call)
  }
  invisible(NULL)
}


#' Original codes of a factor made by to_label(), or NULL
#'
#' Returns the named code vector (names = levels) only when it still covers
#' every level exactly - after the levels were renamed or extended (e.g.
#' forcats) the stored map no longer applies and callers fall back to the
#' level-based conversion.
#' @noRd
.factor_codes <- function(x) {
  codes <- attr(x, "codes", exact = TRUE)
  if (is.null(codes) || !identical(names(codes), levels(x))) return(NULL)
  codes
}


# ============================================================================
# to_character() — Labelled → Character
# ============================================================================

#' Convert Labelled Variables to Character
#'
#' @description
#' Converts `haven_labelled` variables to character vectors using value
#' labels as text. Same as [to_label()] but returns character instead of
#' factor.
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty, converts every `haven_labelled` column whose values are all
#'   value-labelled (metric variables are left unchanged with a message, as
#'   in [to_label()]).
#' @param drop_na If `TRUE` (default), tagged NAs become regular `NA`.
#' @param add_non_labelled If `TRUE`, unlabelled values are included as
#'   their numeric string representation. Default: `FALSE`.
#' @param drop.na,add.non.labelled Defunct dot-case argument names, removed
#'   in mariposa 0.6.9. Calling the function with any of them is an error;
#'   use the snake_case equivalents instead. (The formals are retained only
#'   so that the old names error clearly instead of being swallowed by
#'   `...`.)
#'
#' @return The input with labelled variables converted to character. For
#'   single vector input, returns a character vector.
#'
#' @details
#' This is a convenience wrapper around [to_label()] that calls
#' `as.character()` on the result. Use this when you need character output
#' (e.g., for string operations) rather than factor output.
#'
#' The variable label (`"label"` attribute) is preserved on the output.
#'
#' @seealso [to_label()] for factor output, [val_labels()]
#'
#' @family labels
#'
#' @examples
#' # Convert a single variable to character
#' to_character(survey_data$gender)
#'
#' # Convert specific columns in a data frame
#' data <- to_character(survey_data, gender, region)
#'
#' @export
to_character <- function(data, ..., drop_na = TRUE,
                         add_non_labelled = FALSE,
                         drop.na = NULL, add.non.labelled = NULL) {
  .check_required("data")
  .check_flag_args(c("drop_na", "add_non_labelled"), data)
  # ---- Removed dot-case arguments: hard error (see VERSIONING_POLICY.md, 4).
  # The formals stay as NULL sentinels because `...` is consumed by
  # tidyselect: without them, an old dot-case name would silently be
  # misinterpreted as a variable selection.
  if (!is.null(drop.na)) .stop_removed_arg("drop.na", "drop_na")
  if (!is.null(add.non.labelled)) {
    .stop_removed_arg("add.non.labelled", "add_non_labelled")
  }

  if (!is.data.frame(data)) {
    var_name <- sub(".*\\$", "", deparse(substitute(data))[1])
    data <- .spss_na_as_tags(data)
    .warn_unlabelled_values(list(data), var_name, add_non_labelled)
    result <- .to_label_vec(data, ordered = FALSE, drop_na = drop_na,
                            drop_unused = FALSE,
                            add_non_labelled = add_non_labelled)
    out <- as.character(result)
    var_lbl <- attr(data, "label", exact = TRUE)
    if (!is.null(var_lbl)) attr(out, "label") <- var_lbl
    return(out)
  }

  cols <- .label_conversion_cols(data, rlang::enexprs(...),
                                 rlang::expr(c(...)), add_non_labelled,
                                 "to_character")

  for (i in cols) {
    result <- .to_label_vec(data[[i]], ordered = FALSE, drop_na = drop_na,
                            drop_unused = FALSE,
                            add_non_labelled = add_non_labelled)
    var_lbl <- attr(data[[i]], "label", exact = TRUE)
    data[[i]] <- as.character(result)
    if (!is.null(var_lbl)) attr(data[[i]], "label") <- var_lbl
  }

  data
}


# ============================================================================
# to_numeric() — Factor/Labelled → Numeric
# ============================================================================

#' Convert Factors or Labelled Variables to Numeric
#'
#' @description
#' Converts factor levels or labelled values to numeric. For factors, uses
#' the underlying integer codes (or the numeric value of levels if they are
#' numeric strings). For labelled variables, extracts the underlying numeric
#' values.
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty, converts all factor columns.
#' @param use_labels If `TRUE` (default), restores the original codes of
#'   a factor created by [to_label()], otherwise uses the numeric value of
#'   factor levels (e.g., level `"3"` becomes `3`). If `FALSE`, uses
#'   sequential integers (1, 2, 3, ...).
#' @param start_at If not `NULL`, the lowest numeric value in the output
#'   starts at this number. Default: `NULL` (use original values).
#' @param keep_labels If `TRUE`, the result is a `haven_labelled` vector:
#'   the former factor levels (or the existing value labels and missing-value
#'   types of a labelled input) are kept, so they survive [write_spss()].
#'   Default: `FALSE` (plain numeric; missing-value types become `NA`).
#' @param use.labels,start.at,keep.labels Defunct dot-case argument names,
#'   removed in mariposa 0.6.9. Calling the function with any of them is an
#'   error; use the snake_case equivalents instead. (The formals are
#'   retained only so that the old names error clearly instead of being
#'   swallowed by `...`.)
#'
#' @return The input with variables converted to numeric. For single vector
#'   input, returns a numeric vector.
#'
#' @details
#' This function handles five input types:
#' \enumerate{
#'   \item **Factors from [to_label()]**: Restores the original codes
#'     stored in the `"codes"` attribute, so a `to_label()` /
#'     `to_numeric()` round trip returns the original values (6, 42, 90,
#'     ...) instead of 1, 2, 3.
#'   \item **Numeric factors** (levels like `"1"`, `"2"`, `"3"`): Extracts
#'     the numeric values from the level names.
#'   \item **Other text factors** (levels like `"Male"`, `"Female"`):
#'     Converts to sequential integers (1, 2, 3, ... in level order). Use
#'     `use_labels = FALSE` to force this behavior for any factor.
#'   \item **haven_labelled**: Extracts the underlying numeric vector,
#'     stripping the labelled class. Missing-value types of imported data
#'     (tagged NAs) and SPSS user-missing codes of a `haven_labelled_spss`
#'     vector become plain `NA`.
#'   \item **Character**: numbers stored as text are converted. Text that
#'     is not a number (e.g. `"1,5"` with a decimal comma) becomes `NA`
#'     with a warning that names the values.
#' }
#'
#' @seealso [to_label()] for the reverse (numeric -> factor),
#'   [to_labelled()] for creating labelled vectors
#'
#' @family labels
#'
#' @examples
#' # Numeric factor levels -> numeric
#' x <- factor(c("1", "3", "5", "3"))
#' to_numeric(x)
#' # [1] 1 3 5 3
#'
#' # Sequential integers
#' to_numeric(x, use_labels = FALSE)
#' # [1] 1 2 3 2
#'
#' # Haven labelled -> plain numeric
#' to_numeric(survey_data$life_satisfaction)
#'
#' @export
to_numeric <- function(data, ..., use_labels = TRUE, start_at = NULL,
                       keep_labels = FALSE,
                       use.labels = NULL, start.at = NULL,
                       keep.labels = NULL) {
  .check_required("data")
  .check_flag_args(c("use_labels", "keep_labels"), data)
  # ---- Removed dot-case arguments: hard error (see VERSIONING_POLICY.md, 4).
  # The formals stay as NULL sentinels because `...` is consumed by
  # tidyselect: without them, an old dot-case name would silently be
  # misinterpreted as a variable selection.
  if (!is.null(use.labels)) .stop_removed_arg("use.labels", "use_labels")
  if (!is.null(start.at)) .stop_removed_arg("start.at", "start_at")
  if (!is.null(keep.labels)) .stop_removed_arg("keep.labels", "keep_labels")

  if (!is.data.frame(data)) {
    return(.to_numeric_vec(data, use_labels, start_at, keep_labels,
                           var_name = sub(".*\\$", "",
                                          deparse(substitute(data))[1])))
  }

  dots <- rlang::enexprs(...)
  .check_dot_names(names(dots))
  if (length(dots) == 0L) {
    cols <- which(vapply(data, function(x) {
      is.factor(x) || inherits(x, "haven_labelled")
    }, logical(1)))
  } else {
    cols <- tidyselect::eval_select(rlang::expr(c(...)), data)
  }

  for (i in cols) {
    data[[i]] <- .to_numeric_vec(data[[i]], use_labels, start_at,
                                  keep_labels, var_name = names(data)[i])
  }

  data
}


#' Internal: convert a single vector to numeric
#' @noRd
.to_numeric_vec <- function(x, use_labels = TRUE, start_at = NULL,
                            keep_labels = FALSE, var_name = "x",
                            call = rlang::caller_env()) {
  var_lbl <- attr(x, "label", exact = TRUE)
  # SPSS user-missing codes are missing types, as in read_spss()
  x <- .spss_na_as_tags(x)

  # Labelled string variable: its codes as numbers (user-missing strings
  # are missing); keep_labels keeps the labels of numeric codes
  if (inherits(x, "haven_labelled") && is.character(x)) {
    raw <- as.character(.plain_numeric(x))
    miss <- .string_missing_values(x)
    raw[raw %in% miss] <- NA_character_
    result <- .text_to_number(raw)
    .warn_text_not_numbers(attr(result, "not_numbers"), var_name, call = call)
    attr(result, "not_numbers") <- NULL
    labels <- attr(x, "labels", exact = TRUE)
    if (isTRUE(keep_labels) && length(labels) > 0L) {
      lab_vals <- suppressWarnings(as.numeric(labels))
      keep <- !is.na(lab_vals) & !as.character(labels) %in% miss
      if (any(keep)) {
        return(haven::labelled(result,
                               labels = stats::setNames(lab_vals[keep],
                                                        names(labels)[keep]),
                               label = var_lbl))
      }
    }
    if (!is.null(var_lbl)) attr(result, "label") <- var_lbl
    return(result)
  }

  # haven_labelled → extract underlying numeric. Missing types (tagged NAs)
  # become plain NA unless keep_labels = TRUE, which keeps the labelled
  # vector with its value labels and missing-value map (exportable).
  if (inherits(x, "haven_labelled")) {
    if (isTRUE(keep_labels)) {
      old_labels <- attr(x, "labels", exact = TRUE)
      return(.with_label_meta(x, x, labels = old_labels, label = var_lbl,
                              labelled = TRUE))
    }
    return(.with_label_meta(x, x, label = var_lbl, keep_missing = FALSE,
                            labelled = FALSE))
  }

  # Factor → numeric
  if (is.factor(x)) {
    lvls <- levels(x)

    codes <- .factor_codes(x)
    # String codes (to_label() of a string variable): numbers if they are
    if (!is.null(codes) && !is.numeric(codes)) {
      num <- suppressWarnings(as.numeric(codes))
      codes <- if (anyNA(num)) NULL else stats::setNames(num, names(codes))
    }
    numeric_lvls <- suppressWarnings(as.numeric(lvls))
    level_vals <- if (!isTRUE(use_labels)) {
      seq_along(lvls)
    } else if (!is.null(codes)) {
      unname(codes)            # original codes stored by to_label()
    } else if (!any(is.na(numeric_lvls))) {
      numeric_lvls             # levels are numeric strings
    } else {
      seq_along(lvls)          # text levels: sequential integers
    }
    result <- level_vals[as.integer(x)]

    # Apply start_at offset
    if (!is.null(start_at)) {
      min_val <- min(result, na.rm = TRUE)
      result <- result - min_val + start_at
    }

    labels <- NULL
    if (isTRUE(keep_labels)) {
      vals <- level_vals
      if (!is.null(start_at)) {
        vals <- vals - min(vals, na.rm = TRUE) + start_at
      }
      labels <- stats::setNames(as.double(vals), lvls)
    }

    # haven_labelled when labels are kept (a bare "labels" attribute was
    # dropped by every exporter); tagged-NA codes restored from a
    # to_label(drop_na = FALSE) factor have no code map any more and become
    # plain NA.
    return(.with_label_meta(result, x, labels = labels, label = var_lbl))
  }

  # Already numeric
  if (is.numeric(x)) {
    if (!is.null(start_at)) {
      min_val <- min(x, na.rm = TRUE)
      x <- x - min_val + start_at
    }
    return(as.double(x))
  }

  # Character → numbers; text that is not a number becomes NA with a
  # warning that names it (e.g. a German decimal comma "1,5")
  result <- .text_to_number(x)
  .warn_text_not_numbers(attr(result, "not_numbers"), var_name, call = call)
  attr(result, "not_numbers") <- NULL
  if (!is.null(var_lbl)) attr(result, "label") <- var_lbl
  result
}


#' Parse text as numbers
#'
#' Missing values, empty strings and the string "NA" are missing without
#' complaint; every other entry that is not a number becomes NA and is
#' listed in the "not_numbers" attribute (unique values, trimmed).
#' @noRd
.text_to_number <- function(x) {
  x <- as.character(.plain_numeric(x))
  trimmed <- trimws(x)
  result <- suppressWarnings(as.numeric(trimmed))
  bad <- is.na(result) & !is.na(trimmed) & nzchar(trimmed) & trimmed != "NA"
  attr(result, "not_numbers") <- unique(trimmed[bad])
  result
}


#' Values for a cli message, joined with " and " (no serial comma)
#' @noRd
.and_vec <- function(x) cli::cli_vec(x, list("vec-last" = " and "))


#' Hint for text that is not a number (decimal comma)
#'
#' Returns a cli bullet with the example value embedded (braces escaped),
#' so it does not depend on the caller's environment.
#' @noRd
.not_number_hint <- function(bad) {
  comma <- bad[grepl("^[-+]?[0-9]*,[0-9]+$", bad)]
  if (length(comma) == 0L) return(NULL)
  example <- gsub("([{}])", "\\1\\1", comma[1])
  c("i" = paste0(
    "Values such as {.val ", example, "} use a decimal comma. ",
    "Replace it first, for example with ",
    "{.code sub(\",\", \".\", x, fixed = TRUE)}."
  ))
}


#' Warn that to_numeric() turned text into NA
#' @noRd
.warn_text_not_numbers <- function(bad, var_name, call = rlang::caller_env()) {
  if (length(bad) == 0L) return(invisible(NULL))
  shown <- .and_vec(if (length(bad) > 10L) c(utils::head(bad, 10L), "...") else bad)
  cli::cli_warn(c(
    "In {.var {var_name}}, {length(bad)} value{?s} {?is/are} not a number and became {.val NA}: {.val {shown}}.",
    .not_number_hint(bad)
  ), call = call)
  invisible(NULL)
}


# ============================================================================
# to_labelled() — Any → haven_labelled
# ============================================================================

#' Convert Variables to Labelled Format
#'
#' @description
#' Converts factors, character vectors, or plain numeric vectors to
#' `haven_labelled` class, optionally assigning value labels and a variable
#' label. This is the reverse of [to_label()].
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty on a data frame, converts all factor columns.
#' @param labels Optional: a named numeric vector of value labels to assign.
#'   If `NULL` and the input is a factor, factor levels are used as labels.
#' @param label Optional: a variable label string.
#'
#' @return The input with variables converted to `haven_labelled`. For
#'   single vector input, returns a `haven_labelled` vector.
#'
#' @details
#' ## Factor Conversion
#'
#' When converting a factor created by [to_label()], the original codes
#' stored in its `"codes"` attribute are restored (the round trip
#' `to_labelled(to_label(x))` returns the original values and labels).
#' For other factors, or when `labels` is supplied, the integer codes
#' (1, 2, 3, ...) become the numeric values and the factor levels become
#' the value labels.
#'
#' ## Character Conversion
#'
#' Character vectors are converted to numeric (sequential integers) with
#' the unique character values as labels.
#'
#' @seealso [to_label()] for the reverse operation, [val_labels()] for
#'   setting labels on existing labelled vectors
#'
#' @family labels
#'
#' @examples
#' # Factor -> haven_labelled
#' x <- factor(c("Male", "Female", "Male"))
#' to_labelled(x)
#'
#' # Numeric with custom labels
#' to_labelled(c(1, 2, 3),
#'   labels = c("Low" = 1, "Medium" = 2, "High" = 3),
#'   label = "Satisfaction level"
#' )
#'
#' # All factors in a data frame
#' data <- to_labelled(survey_data)
#'
#' @export
to_labelled <- function(data, ..., labels = NULL, label = NULL) {
  .check_required("data")
  .check_haven("{.fn to_labelled}")

  if (!is.data.frame(data)) {
    return(.to_labelled_vec(data, labels, label))
  }

  dots <- rlang::enexprs(...)
  .check_dot_names(names(dots))
  if (length(dots) == 0L) {
    cols <- which(vapply(data, is.factor, logical(1)))
  } else {
    cols <- tidyselect::eval_select(rlang::expr(c(...)), data)
  }

  for (i in cols) {
    data[[i]] <- .to_labelled_vec(data[[i]], labels, label)
  }

  data
}


#' Internal: convert a single vector to haven_labelled
#' @noRd
.to_labelled_vec <- function(x, labels = NULL, label = NULL) {
  # Already labelled? Just update labels if provided
  if (inherits(x, "haven_labelled")) {
    if (!is.null(labels)) attr(x, "labels") <- labels
    if (!is.null(label)) attr(x, "label") <- label
    return(x)
  }

  var_lbl <- label %||% attr(x, "label", exact = TRUE)

  if (is.factor(x)) {
    lvls <- levels(x)
    vals <- as.integer(x)
    codes <- .factor_codes(x)
    if (is.null(labels) && !is.null(codes)) {
      # Factor from to_label(): restore the original codes and labels
      vals <- unname(codes)[vals]
      labels <- codes
      if (is.character(codes)) {
        # string variable (to_label() of a labelled string)
        return(haven::labelled(vals, labels = labels, label = var_lbl))
      }
    } else if (is.null(labels)) {
      labels <- stats::setNames(seq_along(lvls), lvls)
    }
    result <- haven::labelled(as.double(vals), labels = labels,
                              label = var_lbl)
    return(result)
  }

  if (is.character(x)) {
    unique_vals <- sort(unique(x[!is.na(x)]))
    vals <- match(x, unique_vals)
    if (is.null(labels)) {
      labels <- stats::setNames(seq_along(unique_vals), unique_vals)
    }
    result <- haven::labelled(as.double(vals), labels = labels,
                              label = var_lbl)
    return(result)
  }

  if (is.numeric(x)) {
    # An existing bare "labels" attribute (e.g. from sjlabelled or older
    # mariposa versions) is used when no labels are given
    labels <- labels %||% attr(x, "labels", exact = TRUE)
    return(.with_label_meta(x, x, labels = labels, label = var_lbl,
                            labelled = TRUE))
  }

  cli::cli_abort("Cannot convert {.cls {class(x)}} to labelled. Expected factor, character, or numeric.", call = .user_env())
}
