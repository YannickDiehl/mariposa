# ============================================================================
# Shared helpers for the file writers (write_spss, write_stata, write_xpt,
# write_xlsx)
# ============================================================================

#' Write a file without ever destroying an existing one
#'
#' haven and openxlsx2 open (and so truncate) the target file before they
#' validate the data, so a failed write left an existing file empty. The
#' writer runs on a temporary file in the same directory instead; only a
#' complete file replaces the target, by renaming it.
#'
#' @param path Target file path.
#' @param write_fun Function of one argument (the temporary path) that
#'   writes the file.
#' @param call Caller environment for error messages.
#' @return `path`, invisibly.
#' @noRd
.write_atomically <- function(path, write_fun, call = rlang::caller_env()) {
  path <- path.expand(path)
  # Write through a symbolic link to its target: renaming onto the link
  # would replace the link and leave the target unchanged
  if (nzchar(Sys.readlink(path))) {
    path <- normalizePath(path, mustWork = FALSE)
  }
  dir <- dirname(path)
  if (!dir.exists(dir)) {
    cli::cli_abort(c(
      "Cannot write {.file {path}}.",
      "x" = "Directory {.path {dir}} does not exist.",
      "i" = "Create the directory first or choose an existing one."
    ), call = call)
  }
  if (dir.exists(path)) {
    cli::cli_abort(c(
      "Cannot write {.file {path}}.",
      "x" = "{.path {path}} is a directory.",
      "i" = "Give a file name, for example {.file {file.path(path, paste0('data.', tools::file_ext(path)))}}."
    ), call = call)
  }

  # file.access() is unreliable on Windows and ACL-based shares; there the
  # write itself reports a missing permission
  if (.Platform$OS.type != "windows" && file.access(dir, 2L) != 0L) {
    cli::cli_abort(c(
      "Cannot write {.file {path}}.",
      "x" = "You have no permission to write to {.path {dir}}.",
      "i" = "Choose another directory."
    ), call = call)
  }

  ext <- tools::file_ext(path)
  tmp <- tempfile(pattern = ".mariposa-", tmpdir = dir,
                  fileext = if (nzchar(ext)) paste0(".", ext) else "")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)

  write_fun(tmp)

  if (!file.exists(tmp)) {
    cli::cli_abort("Writing {.file {path}} failed.", call = call)
  }
  # Keep the permissions of the file being replaced
  if (file.exists(path)) {
    suppressWarnings(Sys.chmod(tmp, file.info(path)$mode, use_umask = FALSE))
  }
  # rename() replaces the target in one step; copy as a fallback where it
  # cannot (some network or Windows file systems)
  ok <- suppressWarnings(file.rename(tmp, path))
  if (!ok) {
    ok <- file.copy(tmp, path, overwrite = TRUE)
  }
  if (!ok) {
    cli::cli_abort(c(
      "Cannot replace {.file {path}}.",
      "i" = "Check that the file is not open in another program and that you may write to it."
    ), call = call)
  }
  invisible(path)
}


#' Reject list columns before a haven writer sees them
#'
#' haven fails with "Columns of type list not supported yet", without
#' naming the column.
#' @noRd
.check_no_list_columns <- function(data, format, call = rlang::caller_env()) {
  is_list <- vapply(data, function(x) is.list(x) && !inherits(x, "POSIXlt"),
                    logical(1))
  if (any(is_list)) {
    bad <- names(data)[is_list]
    them <- if (length(bad) == 1L) "it" else "them"
    cli::cli_abort(c(
      "{format} files cannot store list columns.",
      "x" = "List column{?s}: {.var {bad}}.",
      "i" = "Convert {them} to plain columns first, for example with {.fn tidyr::unnest} or {.code sapply(x, toString)}, or drop {them}."
    ), call = call)
  }
  invisible(data)
}


#' Date-times as clock time in UTC
#'
#' SPSS, Stata, SAS transport and Excel files store date-times without a
#' time zone. Every non-UTC POSIXct column is converted to the same clock
#' time in UTC, so the file holds the clock time the user sees (12:00 in
#' Europe/Berlin is written as 12:00) and reading it back returns that
#' clock time, independent of how haven or openxlsx2 treat time zones.
#' One message names the converted columns.
#'
#' @param data A data frame.
#' @param format File format for the message (e.g. "SPSS").
#' @return `data` with POSIXct columns in UTC.
#' @noRd
.datetimes_as_clock_time <- function(data, format) {
  shifted <- character(0)
  zones <- character(0)
  for (i in seq_along(data)) {
    x <- data[[i]]
    if (!inherits(x, "POSIXct")) next
    tz <- attr(x, "tzone", exact = TRUE)
    tz <- if (is.null(tz) || !nzchar(tz[1])) Sys.timezone() else tz[1]
    y <- .utc_clock_time(x)
    secs_x <- as.numeric(x)
    secs_y <- as.numeric(y)
    if (any(secs_x != secs_y, na.rm = TRUE)) {
      shifted <- c(shifted, names(data)[i])
      zones <- c(zones, if (is.na(tz)) "local time" else tz)
    }
    data[[i]] <- y
  }
  if (length(shifted) > 0L) {
    zones <- .and_vec(unique(zones))
    cli::cli_inform(c(
      "i" = "{format} files store date-times without a time zone. Wrote the clock time of {.var {shifted}} ({zones}); reading the file returns the same clock time in UTC."
    ))
  }
  data
}


#' Same clock time in UTC (keeps all other attributes, e.g. the label)
#' @noRd
.utc_clock_time <- function(x) {
  secs <- as.numeric(x)
  whole <- floor(secs)
  clock <- as.POSIXct(format(x, "%Y-%m-%d %H:%M:%S"), tz = "UTC",
                      format = "%Y-%m-%d %H:%M:%S")
  out <- as.numeric(clock) + (secs - whole)
  attrs <- attributes(x)
  attrs$tzone <- "UTC"
  attributes(out) <- attrs
  out
}
