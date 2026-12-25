#' Read Stata Data with Tagged Missing Values
#'
#' @description
#' Reads a Stata `.dta` file and integrates with mariposa's tagged NA system.
#' Handles two scenarios:
#' \enumerate{
#'   \item **Native extended missing values** (`.a` through `.z`): Automatically
#'     detected and annotated.
#'   \item **Numeric missing codes** (e.g., -9, -42): When `tag_na` is provided,
#'     these regular values are converted to tagged NAs, giving the same result
#'     as [read_spss()] with `tag_na = TRUE`.
#' }
#'
#' @param path Path to a Stata `.dta` file.
#' @param encoding Character encoding for the file. If `NULL`, haven's default
#'   encoding detection is used. Generally only needed for Stata 13 files and
#'   earlier.
#' @param tag_na Numeric vector of values to treat as missing (e.g.,
#'   `c(-9, -8, -42)`). Name a code to choose its tag, as in [set_na()]:
#'   `c(a = -9, b = -8)`. These values will be converted to tagged NAs across
#'   all numeric variables. Use this when Stata files contain SPSS-style missing
#'   codes stored as regular values. Default: `NULL` (only detect native Stata
#'   extended missing values).
#' @param verbose If `TRUE`, prints a message summarizing how many variables
#'   contain tagged missing values.
#'
#' @return A tibble with the Stata data. Variables with missing value codes
#'   have:
#'   \itemize{
#'     \item Tagged NAs for each missing type
#'     \item An `"na_tag_map"` attribute mapping tag characters to original
#'       codes
#'     \item `is.na()` returns `TRUE` for these values (standard R behavior)
#'   }
#'
#' @details
#' ## Native Extended Missing Values
#'
#' Stata supports 27 distinct missing value types: `.` (system missing) and
#' `.a` through `.z` (extended missing values). The `haven` package preserves
#' these as tagged NAs automatically. `read_stata()` adds the `na_tag_map`
#' attribute so that mariposa's tagged NA functions work seamlessly.
#'
#' ## Numeric Missing Codes (tag_na)
#'
#' Many Stata files -- especially those converted from SPSS -- store missing
#' value codes as regular numeric values (e.g., -9 = "No answer", -42 =
#' "Data error"). The `tag_na` parameter converts these to tagged NAs,
#' enabling proper handling in [frequency()], [codebook()], and other
#' functions.
#'
#' When `tag_na` is used, [untag_na()] can recover the original numeric codes.
#'
#' @seealso [na_frequencies()], [strip_tags()], [untag_na()], [read_spss()],
#'   [read_sas()], [read_xpt()], [haven::read_dta()]
#'
#' @family data-import
#'
#' @examples
#' \donttest{
#' if (requireNamespace("haven", quietly = TRUE)) {
#'   # Roundtrip through a temporary .dta file (with your own data,
#'   # simply pass its path instead)
#'   tmp <- tempfile(fileext = ".dta")
#'   write_stata(survey_data, tmp)
#'   data <- read_stata(tmp)
#'
#'   # Read with SPSS-style missing codes tagged as distinct NA types
#'   data <- read_stata(tmp, tag_na = c(-9, -8))
#'
#'   # frequency() shows each missing type separately
#'   data |> frequency(income)
#'
#'   unlink(tmp)
#' }
#' }
#'
#' @export
read_stata <- function(path, encoding = NULL, tag_na = NULL, verbose = FALSE) {
  .check_required("path")
  .check_flag_args("verbose")
  .check_haven("Stata import")
  .check_file_type(path, "dta", "read_stata")

  if (!is.null(tag_na) && !is.numeric(tag_na)) {
    cli::cli_abort("{.arg tag_na} must be a numeric vector of missing value codes.")
  }

  data <- haven::read_dta(file = path, encoding = encoding)

  # Step 1: detect native extended missing values (shared helper)
  data <- .detect_native_tags(data, "stata", verbose)

  # Step 2: Convert user-specified missing values to tagged NAs
  if (!is.null(tag_na)) {
    spec <- .parse_na_values(tag_na)
    data <- .tag_user_missing_values(data, spec$values, "stata", verbose,
                                     tags = spec$tags)
  }

  data
}
