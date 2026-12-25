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
#'   Name a code to choose its tag, e.g.
#'   `set_na(data, income = c(a = -9, z = -8))`; see "Choosing the Tags".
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
#' ## Choosing the Tags
#'
#' By default the codes of a variable get the tags `a`, `b`, `c`, ... in
#' ascending order. If a missing type should have the same tag in every
#' variable or survey, name each code with its tag:
#'
#' ```
#' wave1 <- set_na(wave1, trust = c(a = 97, b = 98, z = 99))
#' wave2 <- set_na(wave2, trust = c(a = -9, b = -8))
#' ```
#'
#' After `bind_rows(wave1, wave2)`, `NA(a)` then stands for the same type in
#' both waves. Codes without a name get one of the remaining tags. A code that
#' already has a tag, for example from [read_spss()], gets the new one. A
#' tag that the variable uses without a code, for example after
#' `bind_rows()` of waves with different codes, takes the code it is given:
#' `set_na(both, trust = c(a = 97))` gives every `NA(a)` the code 97 for
#' [untag_na()] and the export.
#'
#' `bind_rows()` takes the labels of missing types from the first data frame.
#' If a type is labelled only in a later one, add its label afterwards with
#' `val_labels(.add = TRUE)`.
#'
#' Tags are single characters: the letters a to z (also the only ones that
#' Stata and SAS files can store) or the digits 0 to 9, without distinction
#' of upper and lower case. Within a variable each code needs its own tag.
#' SPSS and Excel files store the codes but not the tags, so choose the tags
#' again after reading such a file.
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
#' was declared missing before keeps its tag unless you choose another one.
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
#'
#'   # Choose the tags: 97 becomes NA(a), 99 becomes NA(z)
#'   x <- set_na(c(1, 2, 97, 99), c(a = 97, z = 99))
#'   na_frequencies(x)
#' }
#'
#' @export
set_na <- function(data, ..., tag = TRUE, verbose = FALSE) {
  .check_required("data")
  .check_flag_args(c("tag", "verbose"), data)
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
  # list2(): set_na(data, !!name := -9) and set_na(data, !!!codes) work
  dots <- rlang::list2(...)

  # Remove named arguments that are parameters, not data
  # (tag and verbose are already captured by name)

  if (!is.data.frame(data)) {
    # Single vector mode
    if (length(dots) == 0L) {
      cli::cli_abort("No values specified. Provide numeric values to set as missing.")
    }
    na_values <- unlist(dots)
    .check_na_values(na_values)
    return(.set_na_vec(data, na_values, tag, verbose,
                       var_name = sub(".*\\$", "", deparse(substitute(data))[1])))
  }

  # Data frame mode
  nms <- names(dots)
  has_names <- !is.null(nms) && any(nzchar(nms))
  no_names  <- is.null(nms) || all(!nzchar(nms))

  if (no_names) {
    # Unnamed values → apply to all numeric columns
    na_values <- unlist(dots)
    if (length(na_values) == 0L) {
      cli::cli_abort("No values specified. Provide numeric values to set as missing.")
    }
    .check_na_values(na_values)

    if (isTRUE(tag)) {
      spec <- .parse_na_values(na_values)
      data <- .tag_user_missing_values(data, spec$values, "spss", verbose,
                                       tags = spec$tags)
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
      .check_na_values(na_values, nm)
      data[[nm]] <- .set_na_vec(data[[nm]], na_values, tag, verbose,
                                var_name = nm)
    }
  }

  invisible(data)
}


#' Check the codes given to set_na()
#'
#' Codes are numeric; a tag is given as the name of its code. The reverse
#' notation (`c("97" = "a")`, `c("97" = haven::tagged_na("a"))`) gets an
#' error that shows the right call.
#' @noRd
.check_na_values <- function(na_values, var_name = NULL,
                             call = rlang::caller_env()) {
  tags <- if (is.character(na_values)) na_values else .na_tags(na_values)
  reversed <- !is.na(tags) & nchar(tags) == 1L
  if (is.numeric(na_values) && !any(reversed)) return(invisible(TRUE))

  codes <- suppressWarnings(as.numeric(names(na_values)))
  hint <- if (any(reversed) && length(codes) > 0L && !anyNA(codes)) {
    example <- paste0("c(", paste(tags, "=", codes, collapse = ", "), ")")
    c("i" = "To choose the tags, name each code with its tag: {.code {example}}.")
  }
  msg <- if (is.null(var_name)) {
    "Missing values must be numeric codes."
  } else {
    "Missing values for {.var {var_name}} must be numeric codes."
  }
  cli::cli_abort(c(msg, hint), call = call)
}


#' Split the codes given to set_na() into codes and chosen tags
#'
#' @param na_values Numeric codes; names are tags, e.g. `c(a = 97, 98)`
#' @return List: `values` (sorted, unique) and `tags` (NA = assign one)
#' @noRd
.parse_na_values <- function(na_values, valid = c(letters, as.character(0:9)),
                             call = rlang::caller_env()) {
  tags <- names(na_values) %||% rep("", length(na_values))
  tags[!nzchar(tags)] <- NA_character_
  values <- as.double(.plain_numeric(na_values))
  given <- !is.na(tags)

  # Longer names are no tags. Without any tag they are taken for a plain
  # named vector of codes, e.g. c("Refused" = 97).
  long <- given & nchar(tags) > 1L
  if (any(long)) {
    example <- paste0("c(a = ", values[long][1], ")")
    if (!all(long[given])) {
      cli::cli_abort(c(
        "Tags must be single characters, not {.val {tags[long]}}.",
        "i" = "Name each code with its tag, e.g. {.code {example}}."
      ), call = call)
    }
    cli::cli_warn(c(
      "The name{?s} {.val {tags[long]}} {?is/are} ignored.",
      "i" = "Name a code with a single character to choose its tag, e.g. {.code {example}}. Use {.fn val_labels} for labels."
    ))
    tags[long] <- NA_character_
    given[long] <- FALSE
  }

  # haven stores tags in lower case
  tags <- tolower(tags)
  invalid <- given & !tags %in% valid
  if (any(invalid)) {
    cli::cli_abort(c(
      "{.val {tags[invalid]}} cannot be used as {?a tag/tags}.",
      "i" = "Use the letters a to z or the digits 0 to 9."
    ), call = call)
  }

  # A code without a tag given again with one: the tag counts
  ord <- order(values, !given)
  values <- values[ord]
  tags <- tags[ord]
  keep <- !is.na(values) & !duplicated(values)
  repeated <- !is.na(tags) & !keep & !is.na(values) &
    tags != tags[match(values, values)]
  if (any(repeated)) {
    code <- values[repeated][1]
    cli::cli_abort("Code {.val {code}} is given more than one tag.", call = call)
  }
  values <- values[keep]
  tags <- tags[keep]

  shared <- unique(tags[!is.na(tags) & duplicated(tags)])
  if (length(shared) > 0L) {
    codes <- values[tags %in% shared[1]]
    cli::cli_abort(c(
      "Tag {.val {shared[1]}} is given to more than one code: {.val {codes}}.",
      "i" = "Each code of a variable needs its own tag, otherwise the original codes cannot be restored. Combine the codes with {.fn rec} first if they mean the same."
    ), call = call)
  }
  list(values = values, tags = tags)
}


#' Can the chosen tags be used in this variable?
#'
#' A tag is free unless another missing type has it that is not given a new
#' tag in the same call. A tag that only has a label is free: the label may
#' have been set first.
#' @noRd
.check_tags_free <- function(tags, old_tags, x, code_map, var_name,
                             call = rlang::caller_env()) {
  tag_map <- attr(x, "na_tag_map", exact = TRUE)
  in_use <- c(names(tag_map), .tags_in(x))
  # A type without a code (bound waves, haven::tagged_na()) takes the code
  # it is given, unless that code belongs to another type: moving it would
  # merge the two types. A native Stata/SAS map cannot hold numeric codes.
  if (is.null(tag_map) || is.numeric(tag_map)) {
    uncoded <- setdiff(in_use, names(tag_map))
    takes_other <- !is.na(tags) & tags %in% uncoded & !is.na(old_tags)
    in_use <- c(intersect(in_use, names(tag_map)), tags[takes_other])
  }
  in_use <- setdiff(in_use, old_tags[!is.na(tags)])
  clash <- intersect(tags, tolower(in_use))
  if (length(clash) == 0L) return(invisible(TRUE))

  clash <- clash[1]
  code <- code_map[match(clash, names(code_map))]
  labels <- attr(x, "labels", exact = TRUE)
  label <- names(labels)[match(clash, .na_tags(labels))]
  type <- if (length(label) == 1L && !is.na(label)) paste0(" (", label, ")") else ""
  if (length(code) == 1L && !is.na(code)) {
    cli::cli_abort(c(
      "Tag {.val {clash}} of {.var {var_name}} already belongs to code {.val {unname(code)}}{type}.",
      "i" = "Choose another tag, or give code {.val {unname(code)}} a new tag in the same call."
    ), call = call)
  }
  cli::cli_abort(c(
    "Tag {.val {clash}} of {.var {var_name}} already marks another missing type{type}.",
    "i" = "Choose a tag that the variable does not use yet, see {.fn na_frequencies}."
  ), call = call)
}


#' Internal: set values to NA in a single vector
#'
#' @param na_values Numeric codes, named with tags to choose them
#' @param reserved Tags that automatic assignment must not use
#' @param pool_tags Accept every tag of .na_tag_pool() (internal callers)
#' @noRd
.set_na_vec <- function(x, na_values, tag = TRUE, verbose = FALSE,
                        var_name = "x", reserved = NULL, pool_tags = FALSE,
                        call = rlang::caller_env()) {
  if (is.factor(x)) {
    cli::cli_warn(c(
      "{.var {var_name}} is a factor and was left unchanged: {.fn set_na} works on numeric codes.",
      "i" = "Drop levels with {.code factor(x, exclude = ...)}, or convert it with {.fn to_labelled} first."
    ))
    return(x)
  }
  if (!is.numeric(x)) return(x)
  # SPSS user-missing values (haven::read_sav(user_na = TRUE)) become missing
  # types first, as in read_spss(): haven::labelled() below drops na_values
  # and na_range, which turned them into valid values
  if (inherits(x, "haven_labelled_spss")) {
    x <- .tag_spss_missing_values(tibble::tibble(x = x), verbose = FALSE)$x
  }

  if (!isTRUE(tag)) {
    na_values <- sort(unique(na_values))
    if (length(na_values) == 0L) return(x)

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
    cli::cli_abort("Package {.pkg haven} is required for tagged NAs.", call = .user_env())
  }

  raw <- as.double(.plain_numeric(x))
  labels <- attr(x, "labels", exact = TRUE)

  # Internal callers pass tags of the whole pool (62 per variable)
  spec <- .parse_na_values(
    na_values, valid = if (pool_tags) .na_tag_pool() else c(letters, as.character(0:9)),
    call = call
  )
  na_values <- spec$values
  if (length(na_values) == 0L) return(x)

  # Codes declared missing before keep their tag unless a new one is given
  # (they may occur again, e.g. in rows added later); a native Stata/SAS map
  # has no numeric codes
  tag_map <- attr(x, "na_tag_map", exact = TRUE)
  code_map <- if (is.numeric(tag_map)) tag_map
  old_tags <- (names(code_map) %||% character(0))[match(na_values, code_map)]
  .check_tags_free(spec$tags, old_tags, x, code_map, var_name, call = call)
  tag_chars <- ifelse(is.na(spec$tags), old_tags, spec$tags)

  # Other codes get tags that are used nowhere in the variable. The map alone
  # is not enough: without it, or with tags it does not list, a second code
  # would share a tag with an existing missing type and be merged with it.
  # Compared in lower case, as current haven stores all tags in lower case.
  used_tags <- c(names(tag_map), .tags_in(x), .tags_in(labels), spec$tags,
                 reserved)
  free_tags <- .na_tag_pool()
  free_tags <- free_tags[!free_tags %in% tolower(used_tags)]
  open <- which(is.na(tag_chars))
  tag_chars[open] <- free_tags[seq_along(open)]
  if (length(open) > length(free_tags)) {
    cli::cli_warn("Only {length(free_tags)} tag slot{?s} available. Some values will not be tagged.")
    tagged <- !is.na(tag_chars)
    na_values <- na_values[tagged]
    old_tags <- old_tags[tagged]
    tag_chars <- tag_chars[tagged]
  }
  known <- !is.na(old_tags)
  moved <- known & old_tags != tag_chars
  if (all(known) && !any(moved) && !any(raw %in% na_values)) return(x)

  # Types that get a new tag: all at once, so that tags can be swapped
  if (any(moved)) {
    raw <- .move_tags(raw, old_tags[moved], tag_chars[moved])
    if (!is.null(labels)) {
      # A label that was set for the new tag beforehand counts
      lab_tags <- .na_tags(labels)
      staying <- lab_tags[!lab_tags %in% old_tags[moved]]
      drop <- lab_tags %in% old_tags[moved][tag_chars[moved] %in% staying]
      labels <- .move_tags(labels[!drop], old_tags[moved], tag_chars[moved])
    }
    names(code_map)[match(na_values[moved], code_map)] <- tag_chars[moved]
  }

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

    labels <- .sort_na_labels(c(valid_labels, na_label_entries))
  }

  new_x <- haven::labelled(
    raw,
    labels = labels,
    label = attr(x, "label", exact = TRUE)
  )

  attr(new_x, "na_tag_map") <- c(
    code_map, stats::setNames(na_values[!known], tag_chars[!known])
  )
  attr(new_x, "na_tag_format") <- attr(x, "na_tag_format", exact = TRUE) %||%
    "spss"
  if (all(known)) {
    # Same set of codes: the original SPSS definition still holds
    attr(new_x, "spss_missing") <- attr(x, "spss_missing", exact = TRUE)
  }

  if (verbose && n_replaced > 0L) {
    cli::cli_inform("Converted {n_replaced} value{?s} to tagged NAs.")
  }
  if (verbose && any(moved)) {
    cli::cli_inform("Changed the tag of {sum(moved)} missing type{?s}.")
  }

  new_x
}


#' Valid labels first, then the labels of the missing types by tag
#'
#' haven compares the missing labels of two vectors by position: bind_rows()
#' warned about conflicting labels when the same types were in another order.
#' @noRd
.sort_na_labels <- function(labels) {
  miss <- is.na(labels)
  c(labels[!miss], labels[miss][order(.na_tags(labels[miss]))])
}


#' Replace tags `from` by tags `to` in data values or value labels
#' @noRd
.move_tags <- function(x, from, to) {
  hit <- match(.na_tags(x), from)
  found <- !is.na(hit)
  out <- as.double(.plain_numeric(x))
  out[found] <- haven::tagged_na(to[hit[found]])
  stats::setNames(out, names(x))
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
