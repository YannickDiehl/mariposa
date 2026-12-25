# ============================================================================
# Label Management Functions
# ============================================================================
# Functions for getting, setting, and manipulating variable labels and value
# labels on labelled survey data. Integrates with haven's labelling system
# and mariposa's tagged NA infrastructure.


# ============================================================================
# var_label() — Get/Set/Remove Variable Labels
# ============================================================================

#' Get or Set Variable Labels
#'
#' @description
#' Retrieves or assigns variable labels (the `"label"` attribute) on vectors
#' or data frame columns. Variable labels describe what a variable measures
#' (e.g., "Age of respondent") and are commonly used in survey data imported
#' from SPSS, Stata, or SAS.
#'
#' The function operates in two modes:
#' \itemize{
#'   \item **GET mode**: Called with bare variable names or no `...` arguments,
#'     returns existing labels.
#'   \item **SET mode**: Called with `name = "label"` pairs, assigns labels to
#'     variables and returns the modified data.
#' }
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... In GET mode: unquoted variable names (tidyselect supported).
#'   If empty, returns labels for all variables.
#'   In SET mode: named pairs where the name is a variable and the value is
#'   the label string. Use `NULL` to remove a label.
#'
#' @return
#' \itemize{
#'   \item **GET mode (vector input)**: A single character string (the label),
#'     or `NULL` if no label exists.
#'   \item **GET mode (data frame input)**: A named character vector of labels.
#'     Variables without labels return `NA`.
#'   \item **SET mode**: The modified data frame (invisibly), with labels
#'     assigned.
#' }
#'
#' @details
#' Variable labels are stored as the `"label"` attribute on each column,
#' which is the standard used by the `haven` package for SPSS/Stata/SAS
#' imports. These labels are preserved by mariposa's [codebook()],
#' [frequency()], and [describe()] functions.
#'
#' ## When to Use This
#'
#' Use `var_label()` when you:
#' \itemize{
#'   \item Want to inspect what variables measure in imported survey data
#'   \item Need to add labels to manually created data before using
#'     [codebook()] or [write_spss()]
#'   \item Want to update or correct labels after import
#' }
#'
#' @seealso [val_labels()] for value labels, [codebook()] for viewing all
#'   metadata, [copy_labels()] for restoring labels lost by base-R operations
#'
#' @family labels
#'
#' @examples
#' # GET: retrieve all variable labels
#' var_label(survey_data)
#'
#' # GET: specific variables
#' var_label(survey_data, age, gender)
#'
#' # GET: from a single vector
#' var_label(survey_data$age)
#'
#' # SET: assign labels
#' data <- var_label(survey_data,
#'   age = "Age of respondent",
#'   gender = "Gender identity"
#' )
#'
#' # REMOVE: set to NULL
#' data <- var_label(data, age = NULL)
#'
#' @export
var_label <- function(data, ...) {
  .check_required("data")
  # --- Single vector input ---
  if (!is.data.frame(data)) {
    dots <- rlang::enexprs(...)
    if (length(dots) > 0L) {
      cli::cli_abort("{.fn var_label} does not accept {.arg ...} when {.arg data} is a vector. Use a data frame for SET mode.")
    }
    return(attr(data, "label", exact = TRUE))
  }

  dots <- rlang::enexprs(...)

  # No arguments → GET all
  if (length(dots) == 0L) {
    return(.get_var_labels(data, seq_len(ncol(data))))
  }

  # Detect mode: all named → SET; all unnamed → GET
  nms <- names(dots)
  has_names <- !is.null(nms) && all(nzchar(nms))
  no_names  <- is.null(nms) || all(!nzchar(nms))

  if (no_names) {
    # GET mode with tidyselect
    pos <- tidyselect::eval_select(rlang::expr(c(...)), data)
    return(.get_var_labels(data, pos))
  }

  if (!has_names) {
    cli::cli_abort("Cannot mix named and unnamed arguments in {.fn var_label}. Use all named pairs for SET mode or all bare names for GET mode.")
  }

  # SET mode. Quosures evaluate each label where it was written: a wrapper
  # function(df, ...) var_label(df, ...) failed with "object not found"
  quos <- rlang::enquos(...)
  for (nm in nms) {
    if (!nm %in% names(data)) {
      cli::cli_abort("Variable {.var {nm}} not found in data.")
    }
    val <- rlang::eval_tidy(quos[[nm]])
    if (is.null(val)) {
      attr(data[[nm]], "label") <- NULL
    } else {
      if (!is.character(val) || length(val) != 1L) {
        cli::cli_abort("Label for {.var {nm}} must be a single character string.")
      }
      attr(data[[nm]], "label") <- val
    }
  }

  invisible(data)
}


#' @rdname var_label
#' @param x For the replacement form: a vector or a data frame.
#' @param value For the replacement form: a single character string (or
#'   `NULL` to remove the label) for a vector; for a data frame a named list
#'   or named character vector, names = columns (a `NULL` entry removes that
#'   label). Columns not named keep their labels.
#' @examples
#' # Replacement form
#' x <- c(1, 2, 3)
#' var_label(x) <- "Score"
#' d <- survey_data
#' var_label(d) <- list(age = "Age of respondent", gender = "Gender identity")
#'
#' @export
`var_label<-` <- function(x, value) {
  if (!is.data.frame(x)) {
    if (!is.null(value) &&
        (!is.character(value) || length(value) != 1L)) {
      cli::cli_abort("The label must be a single character string (or {.code NULL}).")
    }
    attr(x, "label") <- value
    return(x)
  }

  if (is.null(value)) {
    for (i in seq_along(x)) attr(x[[i]], "label") <- NULL
    return(x)
  }
  value <- as.list(value)
  nms <- names(value)
  if (is.null(nms) || any(!nzchar(nms))) {
    cli::cli_abort(c(
      "For a data frame, give the labels as a named list or named character vector.",
      "i" = "For example {.code var_label(data) <- list(age = \"Age\", sex = \"Sex\")}."
    ))
  }
  unknown <- setdiff(nms, names(x))
  if (length(unknown) > 0L) {
    cli::cli_abort("Variable{?s} {.var {unknown}} not found in data.")
  }
  for (nm in nms) {
    val <- value[[nm]]
    if (!is.null(val) && (!is.character(val) || length(val) != 1L)) {
      cli::cli_abort("Label for {.var {nm}} must be a single character string.")
    }
    attr(x[[nm]], "label") <- val
  }
  x
}


#' Internal: extract variable labels from selected columns
#' @param data A data frame.
#' @param positions Integer vector of column positions (or named).
#' @return Named character vector.
#' @noRd
.get_var_labels <- function(data, positions) {
  col_names <- names(data)[positions]
  labels <- vapply(col_names, function(nm) {
    lbl <- attr(data[[nm]], "label", exact = TRUE)
    if (is.null(lbl)) NA_character_ else as.character(lbl)
  }, character(1), USE.NAMES = FALSE)
  stats::setNames(labels, col_names)
}


# ============================================================================
# val_labels() — Get/Set/Add/Remove Value Labels
# ============================================================================

#' Get or Set Value Labels
#'
#' @description
#' Retrieves or assigns value labels (the `"labels"` attribute) on labelled
#' vectors or data frame columns. Value labels map numeric codes to
#' descriptive text (e.g., `1 = "Male"`, `2 = "Female"`).
#'
#' The function operates in two modes:
#' \itemize{
#'   \item **GET mode**: Called with bare variable names, returns existing
#'     value labels.
#'   \item **SET mode**: Called with `name = c(...)` pairs, assigns value
#'     labels to variables.
#' }
#'
#' @param data A data frame, tibble, or a single vector.
#' @param ... In GET mode: unquoted variable names (tidyselect supported).
#'   In SET mode: named pairs where the name is a variable and the value is
#'   a named vector of labels (e.g., `c("Male" = 1, "Female" = 2)`).
#'   Use `NULL` to remove all value labels from a variable.
#' @param .add If `TRUE`, adds labels to any existing ones instead of
#'   replacing them. Default: `FALSE`.
#' @param drop_na If `TRUE` (default), tagged NA labels are excluded from
#'   GET results.
#'
#' @return
#' \itemize{
#'   \item **GET mode (vector input)**: A named numeric vector of value
#'     labels, or `NULL`.
#'   \item **GET mode (data frame, single variable)**: A named numeric
#'     vector of value labels.
#'   \item **GET mode (data frame, multiple variables)**: A named list of
#'     label vectors.
#'   \item **SET mode**: The modified data frame (invisibly).
#' }
#'
#' @details
#' Value labels are stored as the `"labels"` attribute in haven's format:
#' a named numeric vector where names are the label text and values are
#' the numeric codes. This is the standard used by [read_spss()],
#' [read_stata()], and [read_sas()].
#'
#' ## Adding vs. Replacing Labels
#'
#' By default, SET mode replaces all existing value labels. Use `.add = TRUE`
#' to keep existing labels and only add new ones. If a value already has a
#' label, the new label overwrites it. Missing types (tagged NAs) are matched
#' by their tag: `c("Unsure" = haven::tagged_na("b"))` changes the label of
#' `NA(b)` only. A code that was declared missing with [set_na()] can also be
#' labelled by its code, e.g. `c("Refused" = 97)`.
#'
#' Value labels belong to numeric codes: setting them on a factor or a
#' character column is an error (convert it with [to_labelled()] first).
#'
#' @seealso [var_label()] for variable labels, [to_label()] for converting
#'   labelled vectors to factors, [drop_labels()] for removing unused labels
#'
#' @family labels
#'
#' @examples
#' # SET: assign value labels to a numeric rating (1-5)
#' data <- val_labels(survey_data,
#'   life_satisfaction = c("Very dissatisfied" = 1, "Very satisfied" = 5)
#' )
#'
#' # GET: retrieve value labels from a vector
#' val_labels(data$life_satisfaction)
#'
#' # GET: from specific variables (returns list)
#' val_labels(data, life_satisfaction, trust_government)
#'
#' # ADD: add labels without removing existing ones
#' data <- val_labels(data,
#'   life_satisfaction = c("Neither" = 3),
#'   .add = TRUE
#' )
#'
#' # REMOVE: set to NULL
#' data <- val_labels(data, life_satisfaction = NULL)
#'
#' @export
val_labels <- function(data, ..., .add = FALSE, drop_na = TRUE) {
  .check_required("data")
  .check_flag_args(c(".add", "drop_na"), data)
  # --- Single vector input ---
  if (!is.data.frame(data)) {
    dots <- rlang::enexprs(...)
    if (length(dots) > 0L) {
      cli::cli_abort("{.fn val_labels} does not accept {.arg ...} when {.arg data} is a vector. Use a data frame for SET mode.")
    }
    labels <- attr(data, "labels", exact = TRUE)
    if (!is.null(labels) && isTRUE(drop_na)) {
      labels <- labels[!is.na(labels)]
    }
    return(labels)
  }

  dots <- rlang::enexprs(...)

  # No arguments → GET all labelled variables
  if (length(dots) == 0L) {
    return(.get_val_labels_all(data, drop_na))
  }

  # Detect mode
  nms <- names(dots)
  has_names <- !is.null(nms) && all(nzchar(nms))
  no_names  <- is.null(nms) || all(!nzchar(nms))

  if (no_names) {
    # GET mode with tidyselect
    pos <- tidyselect::eval_select(rlang::expr(c(...)), data)
    col_names <- names(data)[pos]
    result <- lapply(col_names, function(nm) {
      labels <- attr(data[[nm]], "labels", exact = TRUE)
      if (!is.null(labels) && isTRUE(drop_na)) {
        labels <- labels[!is.na(labels)]
      }
      labels
    })
    names(result) <- col_names
    # Simplify: if single variable, return vector directly
    if (length(result) == 1L) return(result[[1L]])
    return(result)
  }

  if (!has_names) {
    cli::cli_abort("Cannot mix named and unnamed arguments in {.fn val_labels}.")
  }

  # SET mode (quosures: see var_label())
  quos <- rlang::enquos(...)
  for (nm in nms) {
    if (!nm %in% names(data)) {
      cli::cli_abort("Variable {.var {nm}} not found in data.")
    }
    new_labels <- rlang::eval_tidy(quos[[nm]])

    if (is.null(new_labels)) {
      # Remove all value labels
      attr(data[[nm]], "labels") <- NULL
      next
    }

    if (!is.numeric(new_labels) || is.null(names(new_labels))) {
      cli::cli_abort("Labels for {.var {nm}} must be a named numeric vector (e.g., {.code c(\"Male\" = 1, \"Female\" = 2)}).")
    }

    # Value labels map numeric codes to text; on a factor or character
    # column they were stored but never used by anything.
    if (is.factor(data[[nm]]) || is.character(data[[nm]])) {
      type <- if (is.factor(data[[nm]])) "a factor" else "a character variable"
      cli::cli_abort(c(
        "Cannot set value labels on {.var {nm}}: it is {type}.",
        "i" = "Value labels need numeric codes. Convert it first with {.fn to_labelled} (its levels/values become labelled codes){if (is.factor(data[[nm]])) ', or rename the levels with levels()' else ''}."
      ))
    }

    # A code declared missing (set_na(), read_spss()) is stored as its tagged
    # NA: its label goes there. As a valid label it named a value that no
    # longer occurs, and frequency() showed the missing type unlabelled.
    code_map <- attr(data[[nm]], "na_tag_map", exact = TRUE)
    if (is.numeric(code_map) && requireNamespace("haven", quietly = TRUE)) {
      hit <- match(as.double(.plain_numeric(new_labels)), code_map)
      if (any(!is.na(hit))) {
        vals <- as.double(.plain_numeric(new_labels))
        vals[!is.na(hit)] <- haven::tagged_na(names(code_map)[hit[!is.na(hit)]])
        new_labels <- stats::setNames(vals, names(new_labels))
      }
    }

    dup <- duplicated(.label_keys(new_labels))
    if (any(dup)) {
      key <- .label_keys(new_labels)
      both <- names(new_labels)[key %in% key[dup]]
      cli::cli_abort(c(
        "Labels for {.var {nm}} give one code more than one label: {.val {both}}.",
        "i" = "A code declared missing and its tagged NA are the same code."
      ))
    }

    if (isTRUE(.add)) {
      existing <- attr(data[[nm]], "labels", exact = TRUE)
      if (!is.null(existing)) {
        # Merge: new labels overwrite existing for same values
        existing <- existing[!.same_code(existing, new_labels)]
        new_labels <- c(existing, new_labels)
      }
    }

    if (anyNA(new_labels)) new_labels <- .sort_na_labels(new_labels)
    attr(data[[nm]], "labels") <- new_labels

    # Ensure haven_labelled class if not already
    if (!inherits(data[[nm]], "haven_labelled") && is.numeric(data[[nm]])) {
      if (requireNamespace("haven", quietly = TRUE)) {
        data[[nm]] <- haven::labelled(
          as.double(data[[nm]]),
          labels = new_labels,
          label = attr(data[[nm]], "label", exact = TRUE)
        )
      }
    }
  }

  invisible(data)
}


#' Is each labelled code of `x` also in `y`?
#'
#' `%in%` for value labels: tagged NAs match by tag. For R's matching all
#' NAs are equal, so updating the label of NA(b) removed that of NA(a).
#' @noRd
.same_code <- function(x, y) {
  .label_keys(x) %in% .label_keys(y)
}

#' Identity of labelled codes: the value, or the tag of a tagged NA
#' @noRd
.label_keys <- function(x) {
  v <- as.double(.plain_numeric(x))
  t <- .na_tags(v)
  ifelse(is.na(t), paste0("v", sprintf("%.17g", v)),
         paste0("t", t))
}


#' Internal: get value labels from all labelled columns
#' @noRd
.get_val_labels_all <- function(data, drop_na = TRUE) {
  has_labels <- vapply(data, function(x) {
    !is.null(attr(x, "labels", exact = TRUE)) || is.factor(x)
  }, logical(1))

  if (!any(has_labels)) return(list())

  col_names <- names(data)[has_labels]
  result <- lapply(col_names, function(nm) {
    x <- data[[nm]]
    if (is.factor(x)) {
      # Return factor levels as pseudo-labels
      lvls <- levels(x)
      stats::setNames(seq_along(lvls), lvls)
    } else {
      labels <- attr(x, "labels", exact = TRUE)
      if (!is.null(labels) && isTRUE(drop_na)) {
        labels <- labels[!is.na(labels)]
      }
      labels
    }
  })
  names(result) <- col_names
  result
}


# ============================================================================
# copy_labels() — Preserve Labels After dplyr Operations
# ============================================================================

#' Copy Labels from One Data Frame to Another
#'
#' @description
#' Copies variable labels, value labels, and tagged NA metadata from a source
#' data frame to a target data frame. dplyr verbs such as [dplyr::filter()],
#' [dplyr::select()] or [dplyr::arrange()] keep labels; they are lost by
#' base-R conversions and computations (e.g. `as.numeric()`, `ifelse()`,
#' arithmetic on labelled vectors), by [merge()] / `rbind()` of plain data
#' frames, or by a detour through CSV. `copy_labels()` restores them from
#' the original data.
#'
#' @param data The target data frame (e.g., after filtering or subsetting).
#' @param source The source data frame with the original labels.
#'
#' @return The target data frame with labels copied from the source. Only
#'   columns present in both data frames are affected. Columns only in
#'   the target are left unchanged.
#'
#' @details
#' The variable label (`"label"`) is always copied. The following are
#' copied only when the target column still holds the source's codes (a
#' numeric column whose values are observed values or labelled codes of the
#' source column):
#' \itemize{
#'   \item `"labels"` — value labels
#'   \item `"na_tag_map"` — tagged NA mapping
#'   \item `"na_tag_format"` — tagged NA format (spss/stata/sas)
#'   \item `"na_values"`, `"na_range"` — SPSS missing-value definitions
#'   \item `"class"` — vector class (e.g., `haven_labelled`)
#' }
#' A converted column (e.g. a factor from [to_label()]) or a summarised one
#' (e.g. group means) keeps its own type and gets the variable label only.
#'
#' @seealso [var_label()], [val_labels()]
#'
#' @family labels
#'
#' @examples
#' # as.numeric() drops the variable label
#' data_plain <- dplyr::mutate(survey_data, age = as.numeric(age))
#' attr(data_plain$age, "label")
#'
#' # Restore it
#' data_plain <- copy_labels(data_plain, survey_data)
#' attr(data_plain$age, "label")
#'
#' @export
copy_labels <- function(data, source) {
  .check_required(c("data", "source"))
  .check_value_arg("source", "a data frame")
  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }
  if (!is.data.frame(source)) {
    cli::cli_abort("{.arg source} must be a data frame.")
  }

  shared_cols <- intersect(names(data), names(source))

  for (nm in shared_cols) {
    src <- source[[nm]]
    tgt <- data[[nm]]

    # Copy variable label (always)
    lbl <- attr(src, "label", exact = TRUE)
    if (!is.null(lbl)) attr(tgt, "label") <- lbl

    # Value labels, missing-value metadata and the labelled class only when
    # the target still holds the source's codes. A converted (to_label()
    # factor) or summarised (means) column used to get the source class
    # forced onto it: the factor became int+lbl 1, 2, 3 with labels 1/5/9.
    if (.labels_compatible(tgt, src)) {
      if (is.integer(tgt) && is.double(src)) tgt <- as.double(tgt)
      own_map <- attr(tgt, "na_tag_map", exact = TRUE)
      own_labels <- attr(tgt, "labels", exact = TRUE)
      for (a in c("labels", "na_tag_map", "na_tag_format", "spss_missing", "na_values",
                  "na_range")) {
        val <- attr(src, a, exact = TRUE)
        if (!is.null(val)) attr(tgt, a) <- val
      }
      if (!is.null(own_map)) tgt <- .keep_own_missing_types(tgt, own_map, own_labels)
      src_class <- class(src)
      if (!identical(class(tgt), src_class) &&
          any(grepl("haven_labelled", src_class))) {
        class(tgt) <- src_class
      }
    }

    data[[nm]] <- tgt
  }

  data
}


#' Keep the target's own missing types in copy_labels()
#'
#' A tag of the target may stand for another code than in the source (tags
#' swapped with set_na(), another wave). Taking the source's map then turned
#' the target's 97s into 98s in untag_na(), and its labels named the wrong
#' types. The target's map entries win; for tags whose code differs, the
#' target keeps its own missing-type labels.
#' @noRd
.keep_own_missing_types <- function(tgt, own_map, own_labels) {
  src_map <- attr(tgt, "na_tag_map", exact = TRUE)
  same_kind <- is.numeric(src_map) == is.numeric(own_map)
  if (!same_kind) src_map <- NULL
  shared <- intersect(names(own_map), names(src_map))
  # Tags whose code differs, and types only the target has
  differs <- c(shared[as.character(own_map[shared]) != as.character(src_map[shared])],
               setdiff(names(own_map), names(src_map)))
  attr(tgt, "na_tag_map") <- c(own_map, src_map[setdiff(names(src_map), names(own_map))])
  labels <- attr(tgt, "labels", exact = TRUE)
  if (length(differs) > 0L && !is.null(labels)) {
    lab_tags <- .na_tags(labels)
    keep <- !(lab_tags %in% differs)
    own <- own_labels[.na_tags(own_labels) %in% differs]
    # A source label of a code goes to the target's tag for that code
    moved <- labels[!keep]
    if (is.numeric(own_map) && is.numeric(src_map) && length(moved) > 0L) {
      code <- src_map[.na_tags(moved)]
      to <- names(own_map)[match(code, own_map)]
      ok <- !is.na(to) & !(to %in% .na_tags(own))
      if (any(ok)) {
        own <- c(own, stats::setNames(haven::tagged_na(to[ok]), names(moved)[ok]))
      }
    }
    attr(tgt, "labels") <- .sort_na_labels(c(labels[keep], own))
  }
  tgt
}


#' Can a column take over the value labels of its source column?
#'
#' TRUE when the source carries value labels / missing-value metadata and
#' the target is a numeric (non-factor) vector whose observed values are
#' codes of the source (its observed values or labelled codes) and whose
#' tagged NAs occur in the source (data, value labels or na_tag_map).
#' @noRd
.labels_compatible <- function(tgt, src) {
  has_meta <- !is.null(attr(src, "labels", exact = TRUE)) ||
    !is.null(attr(src, "na_tag_map", exact = TRUE)) ||
    inherits(src, "haven_labelled")
  if (!has_meta || !is.numeric(tgt) || is.factor(tgt) || !is.numeric(src)) {
    return(FALSE)
  }
  t_raw <- as.double(.plain_numeric(tgt))
  s_raw <- as.double(.plain_numeric(src))
  labels <- attr(src, "labels", exact = TRUE)
  codes <- c(s_raw[!is.na(s_raw)],
             if (is.numeric(labels)) as.double(.plain_numeric(labels)))
  if (!all(t_raw[!is.na(t_raw)] %in% codes)) return(FALSE)
  t_tags <- .na_tags(t_raw)
  t_tags <- unique(t_tags[!is.na(t_tags)])
  all(t_tags %in% c(names(attr(src, "na_tag_map", exact = TRUE)),
                    names(attr(tgt, "na_tag_map", exact = TRUE)),
                    .tags_in(src), .tags_in(labels)))
}


# ============================================================================
# drop_labels() — Remove Unused Value Labels
# ============================================================================

#' Remove Unused Value Labels
#'
#' @description
#' Removes value labels for values that are not present in the data, and
#' unused levels of factors. This is useful after filtering or subsetting,
#' when some categories may no longer exist but their labels remain
#' attached.
#'
#' @param data A data frame or a single vector.
#' @param ... Optional: unquoted variable names (tidyselect supported). If
#'   empty, applies to all labelled and factor columns.
#' @param drop_na If `TRUE`, also removes tagged NA labels. Default: `FALSE`
#'   (tagged NA labels are preserved even if no tagged NAs of that type exist).
#'
#' @return The data with unused labels removed.
#'
#' @details
#' This is useful after subsetting data (e.g., filtering out a category).
#' The removed category's label still exists on the variable, which can
#' cause confusing output in [frequency()] or [codebook()].
#' `drop_labels()` cleans this up by keeping only labels for values
#' actually present in the data. For factors, unused levels are dropped;
#' the variable label and the original codes of a [to_label()] factor are
#' kept.
#'
#' By default, tagged NA labels are preserved (`drop_na = FALSE`) because
#' they represent missing value types, not substantive categories.
#'
#' @seealso [val_labels()], [copy_labels()]
#'
#' @family labels
#'
#' @examples
#' # After filtering, "Basic Secondary" no longer occurs but remains a level
#' data_subset <- dplyr::filter(survey_data, education != "Basic Secondary")
#' levels(data_subset$education)
#' data_clean <- drop_labels(data_subset)
#' levels(data_clean$education)
#'
#' # Value labels of labelled vectors
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   x <- haven::labelled(c(1, 2, 2), labels = c(low = 1, mid = 2, high = 3))
#'   drop_labels(x)   # the unused label "high" is removed
#' }
#'
#' @export
drop_labels <- function(data, ..., drop_na = FALSE) {
  .check_required("data")
  .check_flag_args("drop_na", data)
  .ensure_haven(data)
  if (!is.data.frame(data)) {
    # Single vector
    return(.drop_labels_vec(data, drop_na))
  }

  dots <- rlang::enexprs(...)
  .check_dot_names(names(dots))
  if (length(dots) == 0L) {
    cols <- seq_len(ncol(data))
  } else {
    cols <- tidyselect::eval_select(rlang::expr(c(...)), data)
  }

  for (i in cols) {
    data[[i]] <- .drop_labels_vec(data[[i]], drop_na)
  }

  data
}


#' Internal: drop unused labels from a single vector
#' @noRd
.drop_labels_vec <- function(x, drop_na = FALSE) {
  # Factors: their levels are the labels -> drop unused levels, keeping the
  # variable label and the original codes of a to_label() factor
  if (is.factor(x)) {
    used <- levels(x) %in% unique(as.character(x[!is.na(x)]))
    if (all(used)) return(x)
    keep_attrs <- attributes(x)[setdiff(names(attributes(x)),
                                        c("levels", "class", "names"))]
    codes <- .factor_codes(x)
    out <- factor(as.character(x), levels = levels(x)[used],
                  ordered = is.ordered(x))
    for (a in names(keep_attrs)) attr(out, a) <- keep_attrs[[a]]
    if (!is.null(codes)) attr(out, "codes") <- codes[used]
    return(out)
  }

  labels <- attr(x, "labels", exact = TRUE)
  if (is.null(labels) || length(labels) == 0L) return(x)

  # Separate NA labels from valid labels
  na_mask <- is.na(labels)
  valid_labels <- labels[!na_mask]
  na_labels <- labels[na_mask]

  # Keep only labels whose values exist in the data
  if (length(valid_labels) > 0L) {
    present <- unname(valid_labels) %in% unique(as.double(x[!is.na(x)]))
    valid_labels <- valid_labels[present]
  }

  # Optionally drop NA labels too
  if (isTRUE(drop_na) && length(na_labels) > 0L) {
    # Keep only tagged NA labels whose tags exist in the data
    if (requireNamespace("haven", quietly = TRUE)) {
      data_tags <- unique(.na_tags(x[is.na(x)]))
      label_tags <- vapply(na_labels, haven::na_tag, character(1))
      na_labels <- na_labels[label_tags %in% data_tags]
    }
  }

  attr(x, "labels") <- c(valid_labels, na_labels)
  x
}
