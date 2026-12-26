# =============================================================================
# Output formatting utilities
# =============================================================================
# The three building blocks every print method should use instead of
# hand-rolled sprintf/strrep blocks (the audit found ~25 private table
# renderers with three different width algorithms):
#
#   fmt_num()           one rounding + padding policy for numerics
#   fmt_p()             one p-value display policy ("<.001" / "p < 0.001")
#   print_stat_table() column-spec driven bordered ASCII table
#   for_each_group()    iterate grouped results uniformly
# =============================================================================

#' Format numeric values with a fixed number of decimals
#'
#' Single number-display policy: fixed decimals (so columns align), "" for
#' NA, integers without decimals when `digits = 0`. Halves round up (away
#' from zero) as in SPSS; formatC() alone rounds an exact .xx5 to the even
#' digit (a mean rank of 19.125 printed as 19.12, SPSS 19.13). The small
#' fuzz treats binary near-halves such as 2.675 (2.67499999...) as halves,
#' and a value that rounds to zero never prints as "-0.000".
#'
#' @param x Numeric vector
#' @param digits Decimal places
#' @return Character vector
#' @noRd
fmt_num <- function(x, digits = 3) {
  x <- as.numeric(x)
  scaled <- abs(x) * 10^digits
  exact <- !is.na(x) & is.finite(scaled) & scaled < 1e15
  x[exact] <- sign(x[exact]) *
    trunc(scaled[exact] + 0.5 + sqrt(.Machine$double.eps)) / 10^digits + 0
  out <- ifelse(
    is.na(x),
    "",
    formatC(x, format = "f", digits = digits)
  )
  as.character(out)
}

#' Round a weighted count half up, as SPSS displays it
#'
#' R's round() rounds half to even and a sum of weights such as 3722.5 can
#' land a hair below .5 on one platform and above it on another. SPSS shows
#' a weighted N of 3722.5 as 3723; the small epsilon (as in fmt_num())
#' removes the floating-point noise first.
#'
#' @param x Numeric vector of counts
#' @return Numeric vector of whole numbers
#' @noRd
.round_count <- function(x) {
  sign(x) * trunc(abs(x) + 0.5 + sqrt(.Machine$double.eps))
}

#' Width available for a printed table
#'
#' Tables print as one block like SPSS wherever that can be displayed:
#' Quarto HTML and the pkgdown website scroll a wide block, so there is no
#' limit there. Everywhere else a line wider than getOption("width") breaks:
#' in the console, in PDF and Word, and in R Markdown HTML (html_document,
#' html_vignette), whose style sheets wrap output lines. The printers then
#' split columns into blocks or wrap labels.
#'
#' @return Number of characters (Inf where wide blocks scroll)
#' @noRd
.output_width <- function() {
  if (isTRUE(getOption("knitr.in.progress")) &&
      requireNamespace("knitr", quietly = TRUE) &&
      isTRUE(tryCatch(knitr::is_html_output(), error = function(e) FALSE)) &&
      (!is.null(knitr::opts_knit$get("quarto.version")) ||
         identical(Sys.getenv("IN_PKGDOWN"), "true"))) {
    return(Inf)
  }
  getOption("width", 80L)
}

#' Format p-values for display
#'
#' @param p Numeric vector of p-values
#' @param digits Decimal places for non-tiny values
#' @param style "table" gives "<.001" / ".123" (SPSS column style);
#'   "compact" gives "p < 0.001" / "p = 0.123" (inline style)
#' @return Character vector
#' @noRd
fmt_p <- function(p, digits = 3, style = c("table", "compact")) {
  style <- match.arg(style)
  p <- as.numeric(p)
  tiny <- !is.na(p) & p < 0.001

  if (style == "table") {
    out <- ifelse(is.na(p), "",
                  ifelse(tiny, "<.001",
                         sub("^0\\.", ".", formatC(p, format = "f", digits = digits))))
  } else {
    out <- ifelse(is.na(p), "",
                  ifelse(tiny, "p < 0.001",
                         paste0("p = ", formatC(p, format = "f", digits = digits))))
  }
  as.character(out)
}

#' Format whole numbers (counts, N, sums of weights) for display
#'
#' formatC(format = "d") and sprintf("%d") coerce to integer: a count or a
#' sum of weights of 2^31 or more (expansion weights) became NA with a
#' coercion warning, or "invalid format '%d'" aborted the print. Rounds for
#' display only (Charter 5.1), no thousands separators (as SPSS tables), ""
#' for NA and no negative zero.
#'
#' @param x Numeric vector
#' @return Character vector
#' @noRd
fmt_int <- function(x) {
  x <- round(as.numeric(x))
  out <- formatC(x, format = "f", digits = 0)
  out[!is.na(x) & x == 0] <- "0"
  out[is.na(x)] <- ""
  as.character(out)
}

#' Print a bordered statistics table (column-spec driven)
#'
#' Replaces the hand-rolled "compute widths -> border -> sprintf rows ->
#' border" blocks. Columns are auto-typed and can be overridden:
#'
#'   print_stat_table(df, digits = 3,
#'                     col_types = c(p_adjusted = "pvalue", n = "int"),
#'                     col_labels = c(p_adjusted = "Adj. p"))
#'
#' Types: "num" (fmt_num), "pvalue" (fmt_p table style), "int" (fmt_int:
#' rounded, no decimals, safe beyond 2^31), "char" (as.character).
#' Auto-detection: columns named like p-values -> "pvalue"; whole-number
#' numerics -> "int"; other numerics -> "num"; everything else "char". NA
#' displays as "".
#'
#' Cells are padded by display width (pad_utf8()): sprintf("%-20s") counts
#' bytes, so every umlaut shifted the rest of its row. The leading text
#' columns (row labels such as "Group 1", "Group 2") are left-aligned,
#' numbers and everything after them right-aligned. A table wider than the
#' console is made to fit (.fit_table()).
#'
#' @param df Data frame to render
#' @param digits Decimal places for "num" columns
#' @param indent Spaces of left indent
#' @param col_types Named character vector overriding per-column types
#' @param col_labels Named character vector overriding header labels
#' @param left Number of leading left-aligned columns (row labels); NULL
#'   detects them
#' @return invisible(df); prints as a side effect
#' @noRd
print_stat_table <- function(df, digits = 3, indent = 2,
                              col_types = NULL, col_labels = NULL,
                              left = NULL) {
  if (nrow(df) == 0) return(invisible(df))

  p_like <- c("p", "p_value", "p_adj", "p_adjusted", "Sig", "sig_level",
              "p.value")

  detect_type <- function(name, values) {
    if (!is.null(col_types) && name %in% names(col_types)) {
      return(col_types[[name]])
    }
    if (name %in% p_like) return("pvalue")
    if (is.numeric(values)) {
      vals <- values[!is.na(values)]
      if (length(vals) > 0 && all(vals == round(vals)) && all(abs(vals) < 1e15)) {
        return("int")
      }
      return("num")
    }
    "char"
  }

  format_col <- function(type, values) {
    switch(type,
      pvalue = fmt_p(values, digits, style = "table"),
      num    = fmt_num(values, digits),
      int    = fmt_int(values),
      ifelse(is.na(values), "", as.character(values))
    )
  }

  cols <- names(df)
  labels <- vapply(cols, function(nm) {
    if (!is.null(col_labels) && nm %in% names(col_labels)) col_labels[[nm]] else nm
  }, character(1), USE.NAMES = FALSE)

  types <- vapply(cols, function(nm) detect_type(nm, df[[nm]]), character(1))
  cells <- lapply(seq_along(cols), function(j) {
    as.character(format_col(types[[j]], df[[cols[j]]]))
  })

  # Leading text columns are row labels (left-aligned); a text column that
  # only holds pre-formatted numbers ("2421", "<.001") is right-aligned
  if (is.null(left)) {
    textual <- function(v) {
      v <- v[nzchar(trimws(v))]
      length(v) > 0 && !all(grepl("^\\s*[-+<>]?\\.?[0-9]", v))
    }
    is_left <- logical(length(cols))
    is_left[1] <- types[[1]] == "char"
    for (j in seq_along(cols)[-1]) {
      if (!is_left[j - 1]) break
      is_left[j] <- types[[j]] == "char" && textual(cells[[j]])
    }
    left <- sum(is_left)
  }

  layout <- .fit_table(labels, cells, left, .output_width() - indent)
  pad_left <- strrep(" ", indent)
  for (b in seq_along(layout$blocks)) {
    idx <- layout$blocks[[b]]
    widths <- layout$widths[idx]
    align <- ifelse(idx <= left, "left", "right")
    gap <- strrep(" ", layout$gap)
    border <- paste0(pad_left, strrep("-", sum(widths) +
                                        layout$gap * (length(widths) - 1L)))
    # One table row; label cells that were wrapped continue below
    print_row <- function(row) {
      parts <- lapply(seq_along(idx), function(k) {
        if (idx[k] <= left) .ct_wrap(row[[k]], widths[k]) else row[[k]]
      })
      for (line in seq_len(max(lengths(parts)))) {
        txt <- vapply(parts, function(v) if (line <= length(v)) v[line] else "",
                      character(1))
        cat(pad_left, paste(mapply(pad_utf8, txt, widths, align), collapse = gap),
            "\n", sep = "")
      }
    }
    if (b > 1) cat("\n")
    cat(border, "\n", sep = "")
    print_row(labels[idx])
    cat(border, "\n", sep = "")
    for (i in seq_len(nrow(df))) {
      print_row(vapply(cells[idx], `[[`, character(1), i))
    }
    cat(border, "\n", sep = "")
  }

  invisible(df)
}

#' Fit a table into the console
#'
#' A table that fits prints as one block with two spaces between the
#' columns. A wider one is made to fit, in this order: one space between the
#' columns; wrapped row labels; several blocks that repeat the row labels.
#' Columns that belong together stay in one block: a lower and an upper
#' limit, and the significance stars with their p-value.
#'
#' @param labels Column headings
#' @param cells List of character vectors, one per column
#' @param left Number of leading row-label columns
#' @param avail Available width
#' @return list(blocks = list of column indices, widths, gap)
#' @noRd
.fit_table <- function(labels, cells, left, avail) {
  dw <- function(v) max(nchar(v, type = "width", allowNA = TRUE), 1L, na.rm = TRUE)
  k <- length(labels)
  widths <- vapply(seq_len(k), function(j) dw(c(labels[j], cells[[j]])), numeric(1))
  one_block <- function(gap) {
    list(blocks = list(seq_len(k)), widths = widths, gap = gap)
  }
  total <- function(w, gap) sum(w) + gap * (length(w) - 1L)
  if (total(widths, 2L) <= avail) return(one_block(2L))
  if (total(widths, 1L) <= avail) return(one_block(1L))

  lab <- seq_len(left)
  val <- setdiff(seq_len(k), lab)
  # Take width from the widest label column until all labels fit
  shrink <- function(room) {
    w <- widths[lab]
    while (sum(w) + 2L * length(w) > room && max(w) > 8L) {
      w[which.max(w)] <- w[which.max(w)] - 1L
    }
    w
  }

  if (left > 0 && length(val) > 0) {
    room <- avail - total(widths[val], 2L)
    if (room >= 0.3 * avail) {
      widths[lab] <- shrink(room)
      if (total(widths, 2L) <= avail) return(one_block(2L))
    }
  }

  # Stars at the end of the row would leave their p-value: move them next
  # to it
  stars <- val[vapply(val, function(j) {
    !nzchar(trimws(labels[j])) && all(grepl("^\\s*\\**\\s*$", cells[[j]]))
  }, logical(1))]
  p_col <- val[grepl("^(p|sig\\.?)([ .-]|$)", trimws(labels[val]), ignore.case = TRUE)]
  others <- setdiff(val, stars)
  if (length(stars) == 1L && all(!nzchar(trimws(cells[[stars]])))) {
    val <- others  # nothing significant: no star column
  } else if (length(stars) == 1L && length(p_col) > 0) {
    val <- append(others, stars, after = match(max(p_col), others))
  }

  # Units that must not be separated
  units <- list()
  prev <- 0L
  for (j in val) {
    glue <- length(units) > 0 &&
      (!nzchar(trimws(labels[j])) ||
         (grepl("upper|high", labels[j], ignore.case = TRUE) &&
            grepl("lower|low", labels[prev], ignore.case = TRUE)))
    if (glue) {
      units[[length(units)]] <- c(units[[length(units)]], j)
    } else {
      units[[length(units) + 1L]] <- j
    }
    prev <- j
  }
  unit_w <- vapply(units, function(u) sum(widths[u] + 2L), numeric(1))
  if (left > 0) {
    widths[lab] <- shrink(0.6 * avail)
    if (sum(widths[lab] + 2L) + max(unit_w) - 2L > avail) {
      widths[lab] <- shrink(avail - max(unit_w) + 2L)
    }
  }
  start <- sum(widths[lab] + 2L)
  blocks <- list()
  current <- lab
  used <- start
  for (u in seq_along(units)) {
    if (length(current) > left && used + unit_w[u] - 2L > avail) {
      blocks[[length(blocks) + 1L]] <- current
      current <- lab
      used <- start
    }
    current <- c(current, units[[u]])
    used <- used + unit_w[u]
  }
  blocks[[length(blocks) + 1L]] <- current
  list(blocks = blocks, widths = widths, gap = 2L)
}

#' Wrap one line of text to the console
#'
#' Breaks at spaces with a hanging indent. Comparisons ("p < 0.001 ***",
#' "N = 2421") stay together.
#'
#' @param line Character scalar without newlines
#' @param width Console width
#' @return Character vector of lines
#' @noRd
.wrap_line <- function(line, width = .output_width()) {
  dw <- function(x) nchar(x, type = "width")
  if (dw(line) <= width) return(line)
  indent <- sub("^(\\s*).*$", "\\1", line)
  words <- strsplit(trimws(line), " +")[[1]]
  # Join "a = b", "*** " and short "(...)" or "[...]" to one piece
  pieces <- character(0)
  glue <- FALSE
  open <- FALSE
  for (w in words) {
    if (open && dw(pieces[length(pieces)]) + dw(w) < 40L) {
      pieces[length(pieces)] <- paste(pieces[length(pieces)], w)
      open <- !grepl("[])]", w)
      next
    }
    open <- grepl("[[(][^])]*$", w)
    operator <- w %in% c("=", "<", ">", "<=", ">=")
    if (length(pieces) > 0 && (glue || operator || grepl("^\\*+,?$", w))) {
      pieces[length(pieces)] <- paste(pieces[length(pieces)], w)
    } else {
      pieces <- c(pieces, w)
    }
    glue <- operator || (length(pieces) == 1L && w %in% c("-", "--"))
  }
  lines <- character(0)
  current <- paste0(indent, pieces[1])
  for (w in pieces[-1]) {
    if (dw(current) + 1L + dw(w) <= width) {
      current <- paste(current, w)
    } else {
      lines <- c(lines, current)
      current <- paste0(indent, "  ", w)
    }
  }
  c(lines, current)
}

#' Print text that fits the console
#'
#' Use it for every text line of a print method: lines wider than the
#' console wrap (.wrap_line()), all others print unchanged.
#'
#' @param text Character scalar ending in a newline
#' @return invisible(NULL)
#' @noRd
print_line <- function(text) {
  if (length(text) != 1L || is.na(text) || !endsWith(text, "\n")) {
    cat(text)
    return(invisible(NULL))
  }
  body <- substr(text, 1, nchar(text) - 1L)
  lines <- if (nzchar(body)) strsplit(paste0(body, "\n "), "\n", fixed = TRUE)[[1]] else c("", " ")
  for (line in lines[-length(lines)]) {
    cat(paste0(.wrap_line(line), "\n"), sep = "")
  }
  invisible(NULL)
}

#' Print "label: text" lines, aligned when they fit the console
#'
#' @param labels Labels (with their colon)
#' @param texts Text after each label
#' @return invisible(NULL)
#' @noRd
print_labelled_lines <- function(labels, texts) {
  padded <- paste0("  ", pad_utf8(labels, max(nchar(labels, type = "width"))), " ", texts)
  fits <- all(nchar(padded, type = "width") <= .output_width())
  lines <- if (fits) padded else paste0("  ", labels, " ", texts)
  for (l in lines) print_line(paste0(l, "\n"))
  invisible(NULL)
}

#' Format a one-row group key as "var = value, var2 = value2"
#'
#' The single group-label policy for every grouped print path: factor
#' levels and haven value labels are shown instead of codes (as SPSS split
#' headers do), a missing key prints as "NA". Pasting a data frame
#' directly - the historical pattern - printed factor codes ("region = 1").
#'
#' @param group_values One-row data frame of group values
#' @return Character scalar
#' @noRd
.format_group_label <- function(group_values) {
  paste(vapply(names(group_values), function(g) {
    val <- group_values[[g]][1]
    shown <- if (is.na(val)) {
      "NA"
    } else if (is.factor(val)) {
      as.character(val)
    } else {
      labs <- attr(val, "labels", exact = TRUE)
      hit <- if (!is.null(labs)) {
        match(.plain_numeric(val), .plain_numeric(labs))
      } else NA_integer_
      if (!is.na(hit)) names(labs)[hit] else as.character(val)
    }
    paste(g, "=", shown)
  }, character(1)), collapse = ", ")
}

#' NA-safe group-key match
#'
#' `x == value` is NA wherever x or value is NA, and indexing with NA rows
#' yields all-NA ghost rows. Here an NA key matches NA entries (dplyr puts
#' all missing keys - including every tagged NA - into one group) and
#' never matches anything else. Labelled keys are compared as bare numbers
#' (see .plain_numeric).
#'
#' @param x Group column of a results table
#' @param value One group value
#' @return Logical vector without NAs
#' @noRd
.group_match <- function(x, value) {
  if (inherits(x, "haven_labelled")) {
    x <- .plain_numeric(x)
    value <- .plain_numeric(value)
  }
  eq <- x == value
  (!is.na(eq) & eq) | (is.na(x) & is.na(value))
}

#' Iterate a grouped results table uniformly
#'
#' Replaces the ~30 hand-rolled "unique(results[group_vars]) + nested
#' filter loop" blocks in print methods. Handles factor group values,
#' skips empty combinations, and prints a group header unless disabled.
#'
#' @param results Data frame with group columns
#' @param group_vars Character vector of group column names
#' @param fun Called as fun(rows, group_values) per combination, where
#'   group_values is a one-row data frame
#' @param header Print a group header line before each call?
#' @return invisible(NULL)
#' @noRd
for_each_group <- function(results, group_vars, fun, header = TRUE) {
  if (is.null(group_vars) || length(group_vars) == 0) {
    fun(results, NULL)
    return(invisible(NULL))
  }

  combos <- unique(results[group_vars])

  for (i in seq_len(nrow(combos))) {
    combo <- combos[i, , drop = FALSE]
    rows <- results
    for (g in group_vars) {
      rows <- rows[.group_match(rows[[g]], combo[[g]]), , drop = FALSE]
    }
    if (nrow(rows) == 0) next

    if (header) {
      print_group_label(.format_group_label(combo[group_vars]))
    }
    fun(rows, combo)
  }
  invisible(NULL)
}
