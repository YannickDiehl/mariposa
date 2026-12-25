#' Read SAS Data with Tagged Missing Values
#'
#' @description
#' Reads a SAS `.sas7bdat` file and integrates with mariposa's tagged NA
#' system. Handles two scenarios:
#' \enumerate{
#'   \item **Native special missing values** (`.A` through `.Z`, `._`):
#'     Automatically detected and annotated.
#'   \item **Numeric missing codes** (e.g., -9, -42): When `tag_na` is
#'     provided, these regular values are converted to tagged NAs, giving the
#'     same result as [read_spss()] with `tag_na = TRUE`.
#' }
#'
#' @param path Path to a SAS `.sas7bdat` data file.
#' @param catalog_file Path to a SAS catalog file (`.sas7bcat`) for value
#'   labels. If `NULL`, no catalog is used.
#' @param encoding Character encoding for the data file. If `NULL`, haven's
#'   default encoding detection is used.
#' @param catalog_encoding Character encoding for the catalog file. If `NULL`,
#'   the same encoding as the data file is used.
#' @param tag_na Numeric vector of values to treat as missing (e.g.,
#'   `c(-9, -8, -42)`). Name a code to choose its tag, as in [set_na()]:
#'   `c(a = -9, b = -8)`. These values will be converted to tagged NAs across
#'   all numeric variables. Use this when SAS files contain missing codes
#'   stored as regular values. Default: `NULL` (only detect native SAS
#'   special missing values).
#' @param verbose If `TRUE`, prints a message summarizing how many variables
#'   contain tagged missing values.
#'
#' @return A tibble with the SAS data. Variables with missing value codes
#'   have:
#'   \itemize{
#'     \item Tagged NAs for each missing type
#'     \item An `"na_tag_map"` attribute mapping tag characters to original
#'       codes
#'     \item `is.na()` returns `TRUE` for these values (standard R behavior)
#'   }
#'
#' @details
#' ## Native Special Missing Values
#'
#' SAS supports 28 distinct missing value types: `.` (system missing), `.A`
#' through `.Z`, and `._` (underscore). The `haven` package preserves these
#' as tagged NAs automatically. `read_sas()` adds the `na_tag_map` attribute
#' so that mariposa's tagged NA functions work seamlessly.
#'
#' ## Numeric Missing Codes (tag_na)
#'
#' Some SAS files store missing value codes as regular numeric values (e.g.,
#' -9 = "No answer"). The `tag_na` parameter converts these to tagged NAs,
#' enabling proper handling in [frequency()], [codebook()], and other
#' functions.
#'
#' When `tag_na` is used, [untag_na()] can recover the original numeric codes.
#'
#' @seealso [read_xpt()], [na_frequencies()], [strip_tags()], [untag_na()],
#'   [read_spss()], [read_stata()], [haven::read_sas()]
#'
#' @family data-import
#'
#' @examples
#' \donttest{
#' # .sas7bdat files cannot be produced from R, so this only runs when
#' # one is present in the working directory
#' if (requireNamespace("haven", quietly = TRUE) &&
#'     file.exists("survey.sas7bdat")) {
#'   # Read SAS file with native special missing values
#'   data <- read_sas("survey.sas7bdat")
#'
#'   # Read with catalog for value labels
#'   data <- read_sas("survey.sas7bdat", catalog_file = "formats.sas7bcat")
#'
#'   # Read SAS file with numeric missing codes
#'   data <- read_sas("survey.sas7bdat", tag_na = c(-9, -8, -42))
#' }
#' }
#'
#' @export
read_sas <- function(path, catalog_file = NULL, encoding = NULL,
                     catalog_encoding = NULL, tag_na = NULL, verbose = FALSE) {
  .check_required("path")
  .check_flag_args("verbose")
  .check_haven("SAS import")

  # Automatically delegate .xpt files to read_xpt()
  if (grepl("\\.xpt$", path, ignore.case = TRUE)) {
    cli::cli_alert_info(
      "Detected {.file .xpt} file. Using {.fn read_xpt} instead of {.fn read_sas}."
    )
    return(read_xpt(path = path, tag_na = tag_na, verbose = verbose))
  }

  if (!is.null(tag_na) && !is.numeric(tag_na)) {
    cli::cli_abort("{.arg tag_na} must be a numeric vector of missing value codes.")
  }
  .check_file_type(path, "sas7bdat", "read_sas")

  # haven rejects an explicit NULL catalog_encoding ("Expected string vector
  # of length 1"); its own default is the data file's encoding, where NULL
  # means "" (auto-detect). Resolve the documented fallback here.
  data <- haven::read_sas(
    data_file = path,
    catalog_file = catalog_file,
    encoding = encoding,
    catalog_encoding = catalog_encoding %||% encoding %||% ""
  )

  # Step 1: detect native special missing values (shared helper)
  data <- .detect_native_tags(data, "sas", verbose)

  # Step 2: Convert user-specified missing values to tagged NAs
  if (!is.null(tag_na)) {
    spec <- .parse_na_values(tag_na)
    data <- .tag_user_missing_values(data, spec$values, "sas", verbose,
                                     tags = spec$tags)
  }

  data
}


#' Read SAS Transport File with Tagged Missing Values
#'
#' @description
#' Reads a SAS transport file (`.xpt`) and integrates with mariposa's tagged
#' NA system. Handles both native SAS special missing values and user-specified
#' numeric missing codes (via `tag_na`). Transport files are a
#' platform-independent SAS data format commonly used for FDA submissions and
#' data exchange.
#'
#' @param path Path to a SAS transport file (`.xpt`).
#' @param tag_na Numeric vector of values to treat as missing (e.g.,
#'   `c(-9, -8, -42)`). Name a code to choose its tag, as in [set_na()]:
#'   `c(a = -9, b = -8)`. These values will be converted to tagged NAs across
#'   all numeric variables. Default: `NULL` (only detect native SAS special
#'   missing values).
#' @param verbose If `TRUE`, prints a message summarizing how many variables
#'   contain tagged missing values.
#'
#' @return A tibble with the SAS data. See [read_sas()] for details on
#'   tagged NA handling.
#'
#' @details
#' SAS transport files support the same special missing values as
#' `.sas7bdat` files (`.A`-`.Z`, `._`). This format is self-contained and
#' does not require a separate catalog file for value labels.
#'
#' When `tag_na` is used, [untag_na()] can recover the original numeric codes.
#'
#' @seealso [read_sas()], [na_frequencies()], [strip_tags()], [untag_na()],
#'   [haven::read_xpt()]
#'
#' @family data-import
#'
#' @examples
#' \donttest{
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # Roundtrip through a temporary .xpt transport file
#'   tmp <- tempfile(fileext = ".xpt")
#'   write_xpt(survey_data, tmp, version = 8)  # names longer than 8 chars
#'   data <- read_xpt(tmp)
#'
#'   # Read with numeric missing codes tagged as distinct NA types
#'   data <- read_xpt(tmp, tag_na = c(-9, -8))
#'
#'   unlink(tmp)
#' }
#' }
#'
#' @export
read_xpt <- function(path, tag_na = NULL, verbose = FALSE) {
  .check_required("path")
  .check_flag_args("verbose")
  .check_haven("SAS transport import")
  .check_file_type(path, "xpt", "read_xpt")

  if (!is.null(tag_na) && !is.numeric(tag_na)) {
    cli::cli_abort("{.arg tag_na} must be a numeric vector of missing value codes.")
  }

  data <- haven::read_xpt(file = path)

  # Step 1: detect native special missing values (shared helper)
  data <- .detect_native_tags(data, "sas", verbose)

  # Step 2: Convert user-specified missing values to tagged NAs
  if (!is.null(tag_na)) {
    spec <- .parse_na_values(tag_na)
    data <- .tag_user_missing_values(data, spec$values, "sas", verbose,
                                     tags = spec$tags)
  }

  data
}
