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

  ext <- tools::file_ext(path)
  tmp <- tempfile(pattern = ".mariposa-", tmpdir = dir,
                  fileext = if (nzchar(ext)) paste0(".", ext) else "")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)

  write_fun(tmp)

  if (!file.exists(tmp)) {
    cli::cli_abort("Writing {.file {path}} failed.", call = call)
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
