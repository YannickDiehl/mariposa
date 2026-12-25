# ============================================================================
# write_stata: Stata .dta export with tagged NA support
# ============================================================================

#' Export Data to Stata Format
#'
#' @description
#' Writes a data frame to a Stata `.dta` file, preserving variable labels,
#' value labels, and missing value types. Tagged NAs from any source format
#' (SPSS, Stata, SAS) are written as Stata extended missing values
#' (`.a` through `.z`).
#'
#' @param data A data frame to export. Columns of class `haven_labelled` will
#'   have their labels written to the `.dta` file.
#' @param path Path to the output file. Must end in `.dta`.
#' @param version Stata file version to use. Supported values: 8-15.
#'   Default is 14 (Stata 14/15, supports Unicode). Use 13 for compatibility
#'   with older Stata versions.
#'
#' @return Invisibly returns the file path.
#'
#' @details
#' ## Tagged NA Handling
#'
#' Stata natively supports 27 extended missing values: `.a` through `.z` and
#' `.` (system missing). When exporting data with tagged NAs:
#' \itemize{
#'   \item **From Stata** (`read_stata()`): Native extended missing values
#'     are preserved in a full roundtrip.
#'   \item **From SPSS** (`read_spss()`): Tagged NAs are written as Stata
#'     extended missing values (`.a`, `.b`, etc.). The original SPSS numeric
#'     codes (e.g., -9, -8) are not preserved in the Stata file, but the
#'     distinct missing value types and their labels are.
#'   \item **From SAS** (`read_sas()`, `read_xpt()`): SAS special missing
#'     values are mapped to their Stata equivalents.
#' }
#'
#' ## Limitations
#'
#' Stata supports at most 27 distinct missing types per variable. SPSS data
#' with more than 27 tagged NA types in a single variable may lose some
#' distinctions (though this is extremely rare in practice).
#'
#' Variable names must follow Stata's rules (at most 32 characters, letters,
#' digits and underscores, no reserved words such as `int` or `long`);
#' `write_stata()` lists every invalid name before it writes anything.
#'
#' ## Dates and Times
#'
#' Stata files store date-times without a time zone. A date-time is written
#' as the clock time it shows in its own time zone (12:00 in Europe/Berlin
#' becomes 12:00), with a message; [read_stata()] returns the same clock time in
#' UTC.
#'
#' @seealso [read_stata()] for importing Stata files,
#'   [write_spss()] for SPSS export,
#'   [write_xlsx()] for Excel export,
#'   [write_xpt()] for SAS transport export
#'
#' @family data-export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # Roundtrip: write to a temporary .dta, read back
#'   tmp <- tempfile(fileext = ".dta")
#'   write_stata(survey_data, tmp)
#'   data <- read_stata(tmp)
#'
#'   # Stata 13 compatibility
#'   tmp13 <- tempfile(fileext = ".dta")
#'   write_stata(survey_data, tmp13, version = 13)
#'
#'   unlink(c(tmp, tmp13))
#' }
#' }
#'
#' @export
write_stata <- function(data, path, version = 14) {
  .check_required(c("data", "path"))
  .check_value_arg("path", "a file path (a character string)")
  .check_haven("Stata export")

  if (!is.data.frame(data)) {
    cli::cli_abort("{.arg data} must be a data frame.")
  }

  if (!grepl("\\.dta$", path, ignore.case = TRUE)) {
    cli::cli_abort(c(
      "{.arg path} must end in {.val .dta}.",
      "x" = "Got: {.file {path}}"
    ))
  }

  .check_no_list_columns(data, "Stata")
  .check_stata_names(names(data), version)
  data <- .datetimes_as_clock_time(data, "Stata")

  # Prepare data: ensure tagged NAs are in haven format, clean up attributes
  export_data <- .prepare_for_stata(data)
  .check_export_tags(export_data, "Stata", letters)

  .write_atomically(path, function(tmp) {
    haven::write_dta(export_data, path = tmp, version = version)
  })

  cli::cli_alert_success(
    "Wrote {ncol(data)} variable{?s} ({nrow(data)} obs.) to {.file {basename(path)}}"
  )

  invisible(path)
}


# ---- Internal Helpers -------------------------------------------------------

#' Check variable names against Stata's rules
#'
#' Stata names have at most 32 characters, start with a letter or an
#' underscore, contain only letters, digits and underscores (letters other
#' than A-Z only from Stata 14 on) and are not one of Stata's reserved
#' words. haven/ReadStat reject such names only after the file was opened,
#' with a message that names one variable and no fix.
#' @noRd
.check_stata_names <- function(nms, version, call = rlang::caller_env()) {
  reserved <- c("_all", "_b", "byte", "_coef", "_cons", "double", "float",
                "if", "in", "int", "long", "_n", "_N", "_pi", "_pred", "_rc",
                "_skip", "strL", "using", "with")
  pattern <- if (version >= 14) {
    "^[\\p{L}_][\\p{L}\\p{N}_]*$"
  } else {
    "^[A-Za-z_][A-Za-z0-9_]*$"
  }
  nms[is.na(nms)] <- ""
  why <- rep(NA_character_, length(nms))
  why[!grepl(pattern, nms, perl = TRUE)] <- if (version >= 14) {
    "must start with a letter or _ and contain only letters, digits and _"
  } else {
    "must start with a letter (A-Z) or _ and contain only A-Z, a-z, 0-9 and _"
  }
  why[nchar(nms) > 32L] <- "is longer than 32 characters"
  why[nms %in% reserved | grepl("^str[0-9]+$", nms)] <-
    "is a reserved word in Stata"
  why[!nzchar(nms)] <- "is empty"

  bad <- which(!is.na(why))
  if (length(bad) > 0L) {
    shown <- paste0("{.var ", gsub("([{}])", "\\1\\1", nms[bad]), "} ",
                    why[bad])
    shown <- utils::head(shown, 10L)
    cli::cli_abort(c(
      "{length(bad)} variable name{?s} {?is/are} not valid in Stata:",
      stats::setNames(shown, rep("x", length(shown))),
      if (length(bad) > 10L) c(" " = paste0("... and ", length(bad) - 10L, " more.")),
      "i" = "Rename the variables first, for example with {.code dplyr::rename(data, new_name = old_name)}."
    ), call = call)
  }
  invisible(nms)
}

#' Prepare data for Stata export
#'
#' Ensures tagged NAs are in haven's native format (which haven::write_dta
#' writes as Stata extended missing values). Also converts any
#' haven_labelled_spss columns (with na_values/na_range attributes) to
#' tagged NA format first, so their missing values are preserved.
#'
#' @param data A data frame potentially containing tagged NA columns.
#' @return The data frame ready for haven::write_dta().
#' @noRd
.prepare_for_stata <- function(data) {
  # Convert haven_labelled_spss columns to tagged NA format first
  data <- .ensure_tagged_na_format(data)
  # to_label() factors keep their original codes; bare "labels" attributes
  # -> haven_labelled, or write_dta() drops them
  data <- .restore_factor_codes(data)
  data <- .promote_bare_labels(data)

  has_spss_codes <- FALSE
  non_int_labelled <- character(0)
  string_labelled <- character(0)

  for (i in seq_len(ncol(data))) {
    x <- data[[i]]
    tag_map <- attr(x, "na_tag_map", exact = TRUE)
    format <- attr(x, "na_tag_format", exact = TRUE)

    if (!is.null(tag_map) && identical(format, "spss")) {
      has_spss_codes <- TRUE
    }

    # Stata has value labels and missing values only for numbers: a
    # labelled string variable is written as plain text
    if (inherits(x, "haven_labelled") && is.character(x)) {
      if (length(attr(x, "labels", exact = TRUE)) > 0L ||
          length(.string_missing_values(x)) > 0L) {
        string_labelled <- c(string_labelled, names(data)[i])
      }
      lbl <- attr(x, "label", exact = TRUE)
      x <- as.character(.plain_numeric(x))
      attr(x, "label") <- lbl
    }

    # Stata only supports value labels for integer variables.
    # Strip non-NA value labels from non-integer labelled columns to prevent
    # haven::write_dta() errors; keep tagged NA labels and variable labels.
    labels <- attr(x, "labels", exact = TRUE)
    if (!is.null(labels) && length(labels) > 0L && is.numeric(x)) {
      valid <- as.double(x[!is.na(x)])
      if (length(valid) > 0L && any(valid != trunc(valid))) {
        non_int_labelled <- c(non_int_labelled, names(data)[i])
        # Keep only tagged NA labels (Stata accepts these on non-integer vars)
        na_labels <- labels[is.na(labels)]
        attr(x, "labels") <- if (length(na_labels) > 0L) na_labels else NULL
      }
    }

    # Clean up mariposa-specific attributes (haven doesn't need them)
    attr(x, "na_tag_map") <- NULL
    attr(x, "na_tag_format") <- NULL
    attr(x, "spss_missing") <- NULL
    data[[i]] <- x
  }

  if (has_spss_codes) {
    cli::cli_alert_info(
      "SPSS numeric missing codes are mapped to Stata extended missing values (.a, .b, ...)."
    )
  }

  if (length(string_labelled) > 0L) {
    cli::cli_alert_info(
      "Stata stores value labels and missing values only for numeric variables. Wrote {.var {string_labelled}} as plain text."
    )
  }

  if (length(non_int_labelled) > 0L) {
    cli::cli_alert_info(
      "Stata only supports value labels for integer variables. Value labels dropped for: {.var {non_int_labelled}}."
    )
  }

  data
}
