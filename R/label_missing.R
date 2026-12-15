# ============================================================================
# Missing Value and Label Stripping Functions
# ============================================================================
# Functions for declaring missing values post-import and removing all
# label metadata from data.


# ============================================================================
# set_na() — Declare Values as Missing Post-Import
# ============================================================================

#' Declare Values as Missing
#'
#' @description
#' Replaces specific numeric values with `NA` (or tagged NAs) across one or
#' more variables. This is essential for data cleaning workflows where missing
#' value codes (e.g., -9, -8, 99) are stored as regular values and need to be
#' declared as missing after import.
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Values to set as missing. Can be:
#'   \itemize{
#'     \item **Unnamed numeric values**: Applied to all numeric columns
#'       (e.g., `set_na(data, -9, -8)`)
#'     \item **Named pairs**: Applied to specific variables
#'       (e.g., `set_na(data, income = c(-9, -8), age = -1)`)
#'   }
#'   Factors are left unchanged (with a warning when named explicitly):
#'   `set_na()` works on numeric codes.
#' @param tag If `TRUE` (default), uses tagged NAs to preserve distinct
#'   missing types. The resulting tagged NAs integrate with
#'   [na_frequencies()], [frequency()], and [codebook()].
#'   If `FALSE`, replaces with regular `NA`.
#' @param verbose If `TRUE`, prints a summary of conversions.
#'
#' @return The modified data (invisibly for data frames, visibly for vectors).
#'
#' @details
#' ## Tagged vs. Regular NA
#'
#' When `tag = TRUE` (default), each missing value code gets a unique tag
#' character, so you can distinguish between "No answer" (-9) and "Not
#' applicable" (-8) in downstream analysis. This is the same system used by
#' [read_spss()] with `tag_na = TRUE`.
#'
#' When `tag = FALSE`, all specified values become regular `NA` and the
#' distinction between different missing types is lost.
#'
#' ## Interaction with Existing Labels
#'
#' If a value being set to missing has an existing value label, that label
#' is preserved as a tagged NA label (when `tag = TRUE`), making it visible
#' in [frequency()] and [codebook()] output.
#'
#' ## Interaction with Existing Missing Types
#'
#' Missing types that a variable already has, for example from an earlier
#' `set_na()` call or from a Stata file, are kept. Additional codes get tags
#' that the variable does not use yet, so the types stay distinct. A code that
#' was declared missing before keeps its tag.
#'
#' @seealso [na_frequencies()] for inspecting missing types,
#'   [strip_tags()] for converting tagged NAs to regular NA,
#'   [untag_na()] for recovering original codes
#'
#' @family labels
#'
#' @examples
#' # Use regular NA instead of tagged NA (no packages required)
#' data <- set_na(survey_data, -9, -8, tag = FALSE)
#'
#' # Tagged NAs preserve the distinction between missing types
#' # (requires the haven package)
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # Set -9 and -8 as missing across all numeric variables
#'   data <- set_na(survey_data, -9, -8)
#'
#'   # Set missing for specific variables only
#'   data <- set_na(survey_data,
#'     income = c(-9, -8, -42),
#'     life_satisfaction = c(-9, -11)
#'   )
#'
#'   # Check the result
#'   na_frequencies(data$income)
#' }
#'
#' @export
set_na <- function(data, ..., tag = TRUE, verbose = FALSE) {
  .check_required("data")
  # `...` holds values, not a variable selection: a bare column name
  # (set_na(data, age)) failed with the localized "object 'age' not found"
  exprs <- rlang::enexprs(...)
  bare <- vapply(exprs, is.symbol, logical(1)) & !nzchar(rlang::names2(exprs))
  if (is.data.frame(data) && any(bare)) {
    cols <- intersect(vapply(exprs[bare], as.character, character(1)), names(data))
    if (length(cols) > 0) {
      cli::cli_abort(c(
        "{.fn set_na} takes the values to set missing, not variable names: {.var {cols}}.",
        "i" = "For one variable use name-value pairs, e.g. {.code set_na(data, {cols[1]} = c(-9, -8))}."
      ))
    }
  }
  dots <- list(...)

  # Remove named arguments that are parameters, not data
  # (tag and verbose are already captured by name)

  if (!is.data.frame(data)) {
    # Single vector mode
    if (length(dots) == 0L) {
      cli::cli_abort("No values specified. Provide numeric values to set as missing.")
    }
    na_values <- unlist(dots, use.names = FALSE)
    if (!is.numeric(na_values)) {
      cli::cli_abort("Missing values must be numeric.")
    }
    return(.set_na_vec(data, na_values, tag, verbose,
                       var_name = sub(".*\\$", "", deparse(substitute(data))[1])))
  }

  # Data frame mode
  nms <- names(dots)
  has_names <- !is.null(nms) && any(nzchar(nms))
  no_names  <- is.null(nms) || all(!nzchar(nms))

  if (no_names) {
    # Unnamed values → apply to all numeric columns
    na_values <- unlist(dots, use.names = FALSE)
    if (length(na_values) == 0L) {
      cli::cli_abort("No values specified. Provide numeric values to set as missing.")
    }
    if (!is.numeric(na_values)) {
      cli::cli_abort("Missing values must be numeric.")
    }

    if (isTRUE(tag)) {
      data <- .tag_user_missing_values(data, na_values, "spss", verbose)
    } else {
      # Same per-column path as the named form, so labels are kept
      for (i in seq_len(ncol(data))) {
        if (!is.numeric(data[[i]])) next
        data[[i]] <- .set_na_vec(data[[i]], na_values, tag = FALSE,
                                 verbose = verbose)
      }
    }
  } else {
    if (!all(nzchar(nms))) {
      cli::cli_abort(c(
        "Cannot mix codes for all variables and codes for single variables in {.fn set_na}.",
        "i" = "Use two calls, e.g. {.code set_na(data, -9)} and {.code set_na(data, age = -1)}."
      ))
    }
    # Named pairs → per-variable
    for (nm in nms) {
      if (!nm %in% names(data)) {
        cli::cli_abort("Variable {.var {nm}} not found in data.")
      }
      na_values <- dots[[nm]]
      if (!is.numeric(na_values)) {
        cli::cli_abort("Missing values for {.var {nm}} must be numeric.")
      }
      data[[nm]] <- .set_na_vec(data[[nm]], na_values, tag, verbose,
                                var_name = nm)
    }
  }

  invisible(data)
}


#' Internal: set values to NA in a single vector
#' @noRd
.set_na_vec <- function(x, na_values, tag = TRUE, verbose = FALSE,
                        var_name = "x") {
  if (is.factor(x)) {
    cli::cli_warn(c(
      "{.var {var_name}} is a factor and was left unchanged: {.fn set_na} works on numeric codes.",
      "i" = "Drop levels with {.code factor(x, exclude = ...)}, or convert it with {.fn to_labelled} first."
    ))
    return(x)
  }
  if (!is.numeric(x)) return(x)

  na_values <- sort(unique(na_values))
  if (length(na_values) == 0L) return(x)

  if (!isTRUE(tag)) {
    # Simple replacement with regular NA. Variable label, value labels of
    # the remaining codes, the labelled class and existing missing types
    # are kept (they used to be stripped, e.g. by the documented
    # set_na(survey_data, -9, -8, tag = FALSE)).
    raw <- .plain_numeric(x)
    mask <- !is.na(raw) & raw %in% na_values
    n_replaced <- sum(mask)
    labels <- attr(x, "labels", exact = TRUE)
    if (verbose && n_replaced > 0L) {
      cli::cli_inform("Set {n_replaced} value{?s} to NA.")
    }
    if (is.null(labels) && !inherits(x, "haven_labelled")) {
      if (n_replaced > 0L) x[mask] <- NA
      return(x)
    }
    raw <- as.double(raw)
    raw[mask] <- NA_real_
    if (!is.null(labels)) {
      lab_vals <- as.double(.plain_numeric(labels))
      labels <- labels[!is.na(lab_vals) & !lab_vals %in% na_values]
    }
    return(.with_label_meta(raw, x, labels = labels,
                            label = attr(x, "label", exact = TRUE),
                            labelled = TRUE))
  }

  # Tagged NA replacement
  if (!requireNamespace("haven", quietly = TRUE)) {
    cli::cli_abort("Package {.pkg haven} is required for tagged NAs.")
  }

  raw <- as.double(.plain_numeric(x))
  labels <- attr(x, "labels", exact = TRUE)

  # Codes declared missing before keep their tag (they may occur again, e.g.
  # in rows added later); a native Stata/SAS map has no numeric codes
  tag_map <- attr(x, "na_tag_map", exact = TRUE)
  code_map <- if (is.numeric(tag_map)) tag_map
  known <- na_values[na_values %in% code_map]
  new_values <- setdiff(na_values, known)
  if (length(new_values) == 0L && !any(raw %in% known)) return(x)

  # New codes get tags that are used nowhere in the variable. The map alone
  # is not enough: without it, or with tags it does not list, a second code
  # would share a tag with an existing missing type and be merged with it.
  # Compared in lower case, as current haven stores all tags in lower case.
  used_tags <- c(names(tag_map), .tags_in(x), .tags_in(labels))
  free_tags <- .na_tag_pool()
  free_tags <- free_tags[!free_tags %in% tolower(used_tags)]
  if (length(new_values) > length(free_tags)) {
    cli::cli_warn("Only {length(free_tags)} tag slot{?s} available. Some values will not be tagged.")
    new_values <- new_values[seq_along(free_tags)]
  }
  new_map <- stats::setNames(new_values, free_tags[seq_along(new_values)])

  na_values <- c(known, new_values)
  tag_chars <- c(names(code_map)[match(known, code_map)], names(new_map))
  tagged_nas <- haven::tagged_na(tag_chars)
  n_replaced <- 0L

  for (j in seq_along(na_values)) {
    mask <- !is.na(raw) & raw == na_values[j]
    n_matches <- sum(mask)
    if (n_matches > 0L) {
      raw[mask] <- tagged_nas[j]
      n_replaced <- n_replaced + n_matches
    }
  }

  # Update value labels
  if (!is.null(labels)) {
    valid_labels <- labels[!is.na(labels)]
    na_label_entries <- labels[is.na(labels)]

    # Move labels for missing values to tagged NA entries
    for (j in seq_along(na_values)) {
      match_idx <- match(na_values[j], unname(valid_labels))
      if (!is.na(match_idx)) {
        # A missing type that already has a label keeps it
        if (!tag_chars[j] %in% .tags_in(na_label_entries)) {
          tna <- tagged_nas[j]
          names(tna) <- names(valid_labels)[match_idx]
          na_label_entries <- c(na_label_entries, tna)
        }
        valid_labels <- valid_labels[-match_idx]
      }
    }

    labels <- c(valid_labels, na_label_entries)
  }

  new_x <- haven::labelled(
    raw,
    labels = labels,
    label = attr(x, "label", exact = TRUE)
  )

  attr(new_x, "na_tag_map") <- c(code_map, new_map)
  attr(new_x, "na_tag_format") <- attr(x, "na_tag_format", exact = TRUE) %||%
    "spss"
  if (length(new_values) == 0L) {
    # Same set of codes: the original SPSS definition still holds
    attr(new_x, "spss_missing") <- attr(x, "spss_missing", exact = TRUE)
  }

  if (verbose && n_replaced > 0L) {
    cli::cli_inform("Converted {n_replaced} value{?s} to tagged NAs.")
  }

  new_x
}


# ============================================================================
# unlabel() — Strip All Label Metadata
# ============================================================================

#' Remove All Label Metadata
#'
#' @description
#' Strips all label-related attributes from variables, converting
#' `haven_labelled` vectors to their base R types (numeric or character).
#' This is useful when you need plain data without any labelling for
#' functions or packages that do not support labelled data.
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty, applies to all columns.
#'
#' @return The data with all labelling removed. `haven_labelled` numeric
#'   vectors become plain `double`, factors remain factors (but lose their
#'   `"label"` attribute).
#'
#' @details
#' The following attributes are removed:
#' \itemize{
#'   \item `"label"` (variable label)
#'   \item `"labels"` (value labels)
#'   \item `"na_tag_map"` (tagged NA mapping)
#'   \item `"na_tag_format"` (tagged NA format)
#'   \item `"na_values"`, `"na_range"` (SPSS missing value specs)
#'   \item `"format.spss"`, `"format.stata"`, `"format.sas"` (format info)
#' }
#'
#' Tagged NAs are converted to regular `NA`.
#'
#' @seealso [strip_tags()] for removing only tagged NAs,
#'   [to_label()] for converting to factors (preserving label info)
#'
#' @family labels
#'
#' @examples
#' # Remove all labels from the entire dataset
#' data_plain <- unlabel(survey_data)
#'
#' # Remove labels from specific variables only
#' data <- unlabel(survey_data, gender, life_satisfaction)
#'
#' @export
unlabel <- function(data, ...) {
  .check_required("data")
  .ensure_haven(data)
  if (!is.data.frame(data)) {
    return(.unlabel_vec(data))
  }

  dots <- rlang::enexprs(...)
  .check_dot_names(names(dots))
  if (length(dots) == 0L) {
    cols <- seq_len(ncol(data))
  } else {
    cols <- tidyselect::eval_select(rlang::expr(c(...)), data)
  }

  for (i in cols) {
    data[[i]] <- .unlabel_vec(data[[i]])
  }

  data
}


#' Internal: remove all label attributes from a single vector
#' @noRd
.unlabel_vec <- function(x) {
  # Convert tagged NAs to regular NA first. Tagged NAs are NaN payloads
  # in doubles — integer vectors can never carry them, and
  # haven::na_tag() errors on non-double input, so gate on is.double().
  if (is.double(x) && any(is.na(x)) &&
      requireNamespace("haven", quietly = TRUE)) {
    # Check for tagged NAs
    has_tagged <- any(!is.na(.na_tags(x[is.na(x)])))
    if (has_tagged) {
      x <- strip_tags(x)
    }
  }

  # Remove all label-related attributes
  attrs_to_remove <- c(
    "label", "labels",
    "na_tag_map", "na_tag_format", "spss_missing",
    "na_values", "na_range",
    "format.spss", "format.stata", "format.sas",
    "display_width"
  )

  for (a in attrs_to_remove) {
    attr(x, a) <- NULL
  }

  # Strip haven_labelled class, convert to base type. SPSS string
  # variables are character haven_labelled(_spss); as.double() errors
  # on them, so they become plain character.
  if (inherits(x, "haven_labelled")) {
    x <- if (is.character(x)) as.character(unclass(x)) else as.double(x)
  }

  x
}
