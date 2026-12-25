# ============================================================================
# write_xpt: SAS transport (.xpt) export with tagged NA support
# ============================================================================

#' Export Data to SAS Transport Format
#'
#' @description
#' Writes a data frame to a SAS transport file (`.xpt`), preserving variable
#' labels and missing value types. Tagged NAs from any source format (SPSS,
#' Stata, SAS) are written as SAS special missing values (`.A` through `.Z`,
#' `._`).
#'
#' @param data A data frame to export.
#' @param path Path to the output file. Must end in `.xpt`.
#' @param version SAS transport file version. Either `5` (default, SAS
#'   Transport v5, most compatible, variable names of up to 8 characters)
#'   or `8` (SAS Transport v8, names of up to 32 characters). Longer names
#'   are truncated with a warning; if truncation would create duplicate
#'   names, the export stops.
#' @param name Member name for the dataset within the transport file. If
#'   `NULL`, derived from the file name. Maximum 8 characters for version 5.
#'
#' @return Invisibly returns the file path.
#'
#' @details
#' ## Tagged NA Handling
#'
#' SAS supports 28 special missing values: `.` (system missing), `.A`
#' through `.Z`, and `._`. When exporting data with tagged NAs:
#' \itemize{
#'   \item **From SAS** (`read_sas()`, `read_xpt()`): Native special missing
#'     values are preserved in a full roundtrip.
#'   \item **From SPSS** (`read_spss()`): Tagged NAs are written as SAS
#'     special missing values. The original SPSS numeric codes (e.g., -9, -8)
#'     are not preserved, but the distinct missing value types are.
#'   \item **From Stata** (`read_stata()`): Stata extended missing values
#'     are mapped to their SAS equivalents.
#' }
#'
#' ## Limitations
#'
#' SAS transport files do **not** store value labels. If your data has value
#' labels, consider using [write_spss()] or [write_xlsx()] instead, which
#' preserve full label metadata. Variable labels are preserved.
#'
#' ## Dates and Times
#'
#' SAS transport files store date-times without a time zone. A date-time is written
#' as the clock time it shows in its own time zone (12:00 in Europe/Berlin
#' becomes 12:00), with a message; [read_xpt()] returns the same clock time in
#' UTC.
#'
#' @seealso [read_xpt()] and [read_sas()] for importing SAS files,
#'   [write_spss()] for SPSS export,
#'   [write_stata()] for Stata export,
#'   [write_xlsx()] for Excel export
#'
#' @family data-export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # Roundtrip: write to a temporary .xpt transport file, read back
#'   tmp <- tempfile(fileext = ".xpt")
#'   write_xpt(survey_data, tmp, version = 8)  # names longer than 8 chars
#'   data <- read_xpt(tmp)
#'
#'   unlink(tmp)
#' }
#' }
#'
#' @export
write_xpt <- function(data, path, version = 5, name = NULL) {
  .check_required(c("data", "path"))
  .check_value_arg("path", "a file path (a character string)")
  .check_haven("SAS transport export")

  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }

  if (!grepl("\\.xpt$", path, ignore.case = TRUE)) {
    cli::cli_abort(c(
      "{.arg path} must end in {.val .xpt}.",
      "x" = "Got: {.file {path}}"
    ))
  }

  if (!version %in% c(5L, 8L)) {
    cli::cli_abort("{.arg version} must be 5 or 8.")
  }

  # Auto-derive a short member name if not provided
  # (SAS transport v5 requires name <= 8 characters)
  if (is.null(name)) {
    name <- tools::file_path_sans_ext(basename(path))
    max_len <- if (version == 5L) 8L else 32L
    if (nchar(name) > max_len) {
      name <- substr(name, 1L, max_len)
    }
  }

  # SAS transport limits variable names to 8 (v5) / 32 (v8) characters and
  # the format truncates longer ones silently; truncation can even produce
  # duplicate names (SAS names are case-insensitive).
  max_name <- if (version == 5L) 8L else 32L
  long <- nchar(names(data)) > max_name
  if (any(long)) {
    short <- substr(names(data), 1L, max_name)
    dup <- duplicated(toupper(short)) | duplicated(toupper(short), fromLast = TRUE)
    if (any(dup)) {
      clash <- paste0(names(data)[dup], " -> ", short[dup])
      cli::cli_abort(c(
        "SAS transport version {version} allows variable names of up to {max_name} characters; truncating them would create duplicate names:",
        stats::setNames(clash, rep("x", length(clash))),
        "i" = if (version == 5L) {
          "Use {.code version = 8} (up to 32 characters) or rename the variables."
        } else {
          "Rename the variables."
        }
      ))
    }
    renamed <- paste0(names(data)[long], " -> ", short[long])
    cli::cli_warn(c(
      "SAS transport version {version} truncates {sum(long)} variable name{?s} to {max_name} characters:",
      stats::setNames(utils::head(renamed, 10L), rep("*", min(10L, length(renamed)))),
      if (length(renamed) > 10L) c(" " = paste0("... and ", length(renamed) - 10L, " more.")),
      "i" = if (version == 5L) "Use {.code version = 8} to keep names of up to 32 characters."
    ))
    # Current haven errors on over-length names instead of truncating
    # silently, so truncate here as the warning announced
    names(data)[long] <- short[long]
  }

  .check_no_list_columns(data, "SAS transport")
  data <- .datetimes_as_clock_time(data, "SAS transport")

  # Prepare data: ensure tagged NAs are in haven format, clean up attributes
  export_data <- .prepare_for_xpt(data)
  .check_export_tags(export_data, "SAS", c(letters, LETTERS))

  .write_atomically(path, function(tmp) {
    haven::write_xpt(export_data, path = tmp, version = version, name = name)
  })

  cli::cli_alert_success(
    "Wrote {ncol(data)} variable{?s} ({nrow(data)} obs.) to {.file {basename(path)}}"
  )

  invisible(path)
}


# ---- Internal Helpers -------------------------------------------------------

#' Prepare data for SAS transport export
#'
#' Ensures tagged NAs are in haven's native format (which haven::write_xpt
#' writes as SAS special missing values). Also converts any
#' haven_labelled_spss columns to tagged NA format first. Warns about
#' value labels being lost (not supported in .xpt format).
#'
#' @param data A data frame potentially containing tagged NA columns.
#' @return The data frame ready for haven::write_xpt().
#' @noRd
.prepare_for_xpt <- function(data) {
  # Convert haven_labelled_spss columns to tagged NA format first
  data <- .ensure_tagged_na_format(data)

  has_spss_codes <- FALSE
  has_value_labels <- FALSE

  for (i in seq_len(ncol(data))) {
    x <- data[[i]]
    tag_map <- attr(x, "na_tag_map", exact = TRUE)
    format <- attr(x, "na_tag_format", exact = TRUE)

    if (!is.null(tag_map) && identical(format, "spss")) {
      has_spss_codes <- TRUE
    }

    # Check for value labels (not supported in .xpt)
    labels <- attr(x, "labels", exact = TRUE)
    if (!is.null(labels) && length(labels) > 0L) {
      has_value_labels <- TRUE
    }

    # SAS XPT only supports uppercase tags (A-Z, _). Older haven versions
    # reject lowercase tags on write, so convert them to uppercase; current
    # haven stores all tags in lower case and accepts any case, making
    # re-tagging unnecessary (and impossible).
    if (!.haven_lowercase_tags()) {
      x <- .retag_uppercase(x)
    }

    # Clean up mariposa-specific attributes
    attr(x, "na_tag_map") <- NULL
    attr(x, "na_tag_format") <- NULL
    attr(x, "spss_missing") <- NULL
    data[[i]] <- x
  }

  if (has_spss_codes) {
    cli::cli_alert_info(
      "SPSS numeric missing codes are mapped to SAS special missing values (.A, .B, ...)."
    )
  }

  if (has_value_labels) {
    cli::cli_alert_info(
      "SAS transport files do not store value labels. Use {.fn write_spss} or {.fn write_xlsx} to preserve labels."
    )
  }

  data
}


#' Stata and SAS store missing types only as .a to .z
#'
#' Tags chosen with set_na() (digits) or assigned by read_spss() from the
#' 27th code of a missing range on failed inside haven with "A provided tag
#' value was outside the range of allowed values".
#' @noRd
.check_export_tags <- function(data, format, allowed,
                               call = rlang::caller_env()) {
  bad <- lapply(data, function(v) setdiff(.tags_in(v), allowed))
  bad <- bad[lengths(bad) > 0L]
  if (length(bad) == 0L) return(invisible(TRUE))
  vars <- names(bad)
  tags <- unique(unlist(bad))
  example <- paste0("set_na(data, ", vars[1], " = c(a = ...))")
  cli::cli_abort(c(
    "{format} files store missing types only with the tags a to z.",
    "x" = "{.var {vars}} use{?s/} the tag{?s} {.val {tags}}.",
    "i" = "Give the types letters first, e.g. {.code {example}} with the type's code, or remove them with {.fn strip_tags}."
  ), call = call)
}


#' Does the installed haven store tagged NA tags in lower case?
#'
#' Current haven lowercases tags in tagged_na()/na_tag() (tidyverse/haven#787);
#' older versions keep the case given. Detected by behaviour, not version, so
#' it works with dev versions too.
#' @noRd
.haven_lowercase_tags <- function() {
  isTRUE(haven::na_tag(haven::tagged_na("A")) == "a")
}


#' Convert lowercase tagged NAs to uppercase for SAS XPT format
#'
#' SAS transport files only accept uppercase tags (A-Z, _). This helper
#' converts any lowercase tags (a-z, from SPSS or Stata data) to uppercase.
#'
#' @param x A numeric vector, possibly with tagged NAs.
#' @return The vector with any lowercase tags converted to uppercase.
#' @noRd
.retag_uppercase <- function(x) {
  # Tagged NAs exist only in doubles; haven::na_tag() errors on integer
  # input, so integers (which can carry no tags) pass through untouched.
  if (!is.double(x)) return(x)

  # Vectorized tag read (the former per-element haven::na_tag() loop went
  # through vctrs dispatch for every missing value)
  raw <- .plain_numeric(x)
  tags <- .na_tags(raw)
  lower <- !is.na(tags) & tags != toupper(tags)
  if (!any(lower)) return(x)

  # Rebuild tagged NAs with uppercase tags, keeping all attributes of x
  raw[lower] <- haven::tagged_na(toupper(tags[lower]))
  attributes(raw) <- attributes(x)
  x <- raw

  # Update value labels: remap any tagged NA labels from lowercase to uppercase
  labels <- attr(x, "labels", exact = TRUE)
  if (!is.null(labels)) {
    lab_raw <- .plain_numeric(labels)
    lab_tags <- .na_tags(lab_raw)
    lab_lower <- !is.na(lab_tags) & lab_tags != toupper(lab_tags)
    if (any(lab_lower)) {
      lab_raw[lab_lower] <- haven::tagged_na(toupper(lab_tags[lab_lower]))
      attr(x, "labels") <- stats::setNames(lab_raw, names(labels))
    }
  }

  x
}
