# =============================================================================
# SUMMARY METHOD HELPER FUNCTIONS
# =============================================================================
# Centralized helpers for all summary.* and print.summary.* methods.
# See .claude/SUMMARY_METHOD_STYLE_GUIDE.md for the full style guide.
#
# Pattern:
#   summary.{class}()         -> builds summary object with $show booleans
#   print.summary.{class}()   -> verbose output with boolean-gated sections
#   print.{class}()           -> compact one-liner overview
# =============================================================================

#' Build a summary object from a mariposa result
#'
#' Copies all fields from the original result object and adds
#' \code{$show} (boolean toggle list) and \code{$digits}.
#'
#' @param object The original result object
#' @param show Named list of logical toggles for sections
#' @param digits Number of decimal places for formatting
#' @param class_name Summary class name (e.g. \code{"summary.t_test"})
#' @param allow Names that the summary method accepts in `...` without
#'   using them (the summary.lm()/summary.glm() arguments that other
#'   packages pass to regression summaries)
#' @param env Environment of the summary method (for the argument checks)
#' @return A list with class \code{class_name}
#' @noRd
build_summary_object <- function(object, show, digits, class_name,
                                 allow = character(0),
                                 env = rlang::caller_env()) {
  .check_summary_args(show, digits, allow, env)
  out <- object
  out$show <- show
  out$digits <- digits
  class(out) <- class_name
  out
}

#' Check the arguments of a summary method
#'
#' The section toggles must be TRUE or FALSE, `digits` a whole number of 0
#' or more, and `...` must not hold anything else: a misspelled toggle
#' (`summary(x, resuts = FALSE)`) used to vanish in `...` and the section
#' was shown anyway.
#'
#' @param show Named list of the section toggles
#' @param digits The digits argument
#' @param allow Names accepted in `...` without being used (also abbreviated)
#' @param env Environment of the summary method
#' @noRd
.check_summary_args <- function(show, digits, allow = character(0),
                                env = rlang::caller_env()) {
  for (nm in names(show)) {
    val <- show[[nm]]
    if (isTRUE(val) || isFALSE(val)) next
    cli_abort(c(
      "{.arg {nm}} must be TRUE or FALSE.",
      "x" = "You supplied {.code {(.given_text(val))}}."
    ), call = env)
  }
  .check_digits(digits, call = env)

  if (!exists("...", envir = env, inherits = FALSE)) return(invisible(TRUE))
  n <- eval(quote(...length()), env)
  if (n == 0) return(invisible(TRUE))
  nms <- eval(quote(...names()), env)
  if (is.null(nms)) nms <- rep("", n)
  nms[is.na(nms)] <- ""
  # allowed names also as R abbreviates them (car::Anova() passes corr =)
  allowed <- vapply(nms, function(nm) nzchar(nm) && any(startsWith(allow, nm)),
                    logical(1))
  extra <- nms[!allowed]
  if (length(extra) == 0) return(invisible(TRUE))

  fn <- tryCatch(rlang::frame_fn(env), error = function(e) NULL)
  formal_names <- if (is.function(fn)) setdiff(names(formals(fn)), c("object", "...")) else character(0)
  named <- extra[nzchar(extra)]
  bullets <- character(0)
  for (nm in named) {
    sug <- .closest_arg(nm, formal_names)
    if (length(sug) > 0) {
      bullets <- c(bullets, i = paste0(
        "Did you mean ", paste0("{.arg ", .cli_escape(sug), "}", collapse = ", "),
        " instead of {.arg ", .cli_escape(nm), "}?"))
    }
  }
  if (length(formal_names) > 0) {
    bullets <- c(bullets, i = paste0(
      "The arguments of this {.fn summary} are ",
      .cli_escape(sub(" or ([^ ]+)$", " and \\1",
                      .or_text(paste0("`", formal_names, "`"), quote = FALSE))),
      "."))
  }
  head <- if (length(named) == length(extra)) {
    "Unknown argument{?s} {.arg {named}} in {.fn summary}."
  } else {
    "{length(extra)} unused argument{?s} in {.fn summary}."
  }
  cli_abort(c(head, bullets), call = env)
}

#' Format a compact p-value string
#'
#' Returns \code{"p < 0.001"} for very small values,
#' otherwise \code{"p = 0.XXX"}.
#'
#' @param p Numeric p-value
#' @param digits Decimal places (default 3)
#' @return Character string
#' @noRd
format_p_compact <- function(p, digits = 3) {
  if (is.na(p)) return("p = NA")
  if (p < 0.001) return("p < 0.001")
  sprintf("p = %s", format(round(p, digits), nsmall = digits))
}

#' Compact p-value with significance stars, without a dangling space
#'
#' "p = 0.550" or "p < 0.001 ***": stars are appended only when there are
#' any. The historical `sprintf("%s %s,", format_p_compact(p),
#' add_significance_stars(p))` pattern left "p = 0.550 ," behind whenever
#' the result was not significant.
#'
#' @param p Numeric scalar p-value
#' @param digits Decimal places
#' @return Character scalar
#' @noRd
format_p_stars <- function(p, digits = 3) {
  stars <- add_significance_stars(p)
  out <- format_p_compact(p, digits)
  if (nzchar(stars)) paste(out, stars) else out
}
