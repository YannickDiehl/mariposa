# ============================================================================
# write_xlsx: Excel export with label support
# ============================================================================

#' Export Data to Excel with Label Support
#'
#' @description
#' Writes data to an Excel (`.xlsx`) file with support for variable labels,
#' value labels, and tagged NA metadata. When exporting labelled survey data,
#' a "Labels" reference sheet is automatically included so that reviewers
#' can look up what each numeric code means -- even without R access.
#'
#' Four input types are supported:
#' \enumerate{
#'   \item **Data frame**: Exports the data plus a "Labels" reference sheet
#'     with variable labels, value labels, and missing value codes.
#'   \item **Codebook object**: Exports the codebook as it appears in the
#'     HTML viewer -- with values, value labels, and frequencies stacked
#'     inside each cell, tagged NAs separated by a line, and an overview
#'     sheet with dataset metadata.
#'   \item **Analysis results**: [frequency()] and [crosstab()] tables in
#'     their printed layout; every other result (e.g. [describe()],
#'     [t_test()], [oneway_anova()], [reliability()],
#'     [linear_regression()]) as its result tables.
#'   \item **Named list**: Each list element becomes a separate sheet.
#'     Elements can be data frames, [codebook()] results, or any analysis
#'     result -- types can be mixed freely. For data frame elements, a
#'     combined "Labels" sheet is appended.
#' }
#'
#' @param x Object to export: a data frame, a [codebook()] result, an
#'   analysis result, or a named list of these.
#' @param file Path to the output `.xlsx` file. Must end in `.xlsx`.
#' @param overwrite Overwrite existing file? Default: `TRUE`.
#' @param ... Additional arguments passed to methods:
#'   \describe{
#'     \item{`labels`}{(data.frame and list methods) Include a "Labels"
#'       reference sheet? Default: `TRUE`}
#'     \item{`frequencies`}{(codebook method) Include per-variable frequency
#'       sheets? Default: `FALSE`}
#'   }
#'
#' @return Invisibly returns the file path.
#'
#' @details
#' ## Data Frame Export
#'
#' The "Labels" sheet provides a complete lookup table for all variable and
#' value labels in your data, structured in long format. The "Type" column
#' distinguishes between regular value labels ("valid") and tagged missing
#' value labels ("missing"), making it easy to filter in Excel.
#'
#' Data values are written as their underlying numeric or character codes
#' (not as label text), preserving the original coding scheme.
#'
#' Date-times are written as the clock time they show in their own time
#' zone (Excel has no time zones); [read_xlsx()] returns that clock time in
#' UTC. Excel cannot store dates before 1 March 1900 correctly, so a date
#' column with such dates is written as text (`YYYY-MM-DD`) with a warning;
#' [read_xlsx()] turns it back into dates.
#'
#' ## Codebook Export
#'
#' The codebook export reproduces the HTML codebook layout: each variable
#' occupies one row, with values, value labels, and frequencies stacked
#' within their cells using line breaks. Tagged NAs are shown below a
#' separator line, matching the visual style of `codebook()` in the
#' RStudio Viewer.
#'
#' ## When to Use This
#'
#' Use `write_xlsx()` when you:
#' \itemize{
#'   \item Need to share survey data with non-R users who need label context
#'   \item Want to export a codebook for manual review or documentation
#'   \item Need to combine multiple tables (data, codebook, frequencies) in
#'     one Excel file
#'   \item Want to hand analysis results (descriptives, crosstabs, test
#'     results) to colleagues as Excel tables
#' }
#'
#' @seealso [codebook()] for generating codebook objects,
#'   [frequency()] for frequency tables,
#'   [as.data.frame()][as.data.frame.mariposa] for analysis results as data
#'   frames,
#'   [read_spss()], [read_por()], [read_stata()], [read_sas()],
#'   [read_xpt()], [read_xlsx()] for importing labelled data
#'
#' @family data-export
#'
#' @examples
#' \donttest{
#' if (requireNamespace("openxlsx2", quietly = TRUE)) {
#'   # Export data with automatic label reference sheet
#'   tmp <- tempfile(fileext = ".xlsx")
#'   write_xlsx(survey_data, tmp)
#'
#'   # Export a codebook (reproduces HTML layout in Excel)
#'   tmp_cb <- tempfile(fileext = ".xlsx")
#'   codebook(survey_data) |> write_xlsx(tmp_cb)
#'
#'   # Export frequency tables
#'   tmp_freq <- tempfile(fileext = ".xlsx")
#'   frequency(survey_data, gender) |> write_xlsx(tmp_freq)
#'
#'   # Multi-sheet export (mixed types: data frames, frequencies, codebooks)
#'   tmp_multi <- tempfile(fileext = ".xlsx")
#'   write_xlsx(
#'     list(
#'       "Frequencies" = frequency(survey_data, gender, life_satisfaction),
#'       "Codebook"    = codebook(survey_data),
#'       "Data"        = survey_data
#'     ),
#'     tmp_multi
#'   )
#'
#'   unlink(c(tmp, tmp_cb, tmp_freq, tmp_multi))
#' }
#' }
#'
#' @export
write_xlsx <- function(x, file, ...) {
  .check_required(c("x", "file"))
  .check_value_arg("file", "a file path (a character string)")
  if (is.data.frame(x)) .ensure_haven(x)
  UseMethod("write_xlsx")
}


# ---- data.frame method ------------------------------------------------------

#' @export
write_xlsx.data.frame <- function(x, file, labels = TRUE,
                                  overwrite = TRUE, ...) {
  .check_dots_unused(...)
  .check_flag_args(c("labels", "overwrite"))
  .check_openxlsx2()
  .validate_xlsx_path(file, overwrite)

  # Convert haven_labelled_spss to tagged NA format for proper roundtripping
  x <- .ensure_tagged_na_format(x)
  .warn_uncoded_types(x, "empty cells")
  x <- .xlsx_prepare_datetimes(x)

  wb <- openxlsx2::wb_workbook()

  # Sheet 1: Data
  .write_sheet(wb, "Data", x)

  # Sheet 2: Labels (optional)
  if (isTRUE(labels)) {
    labels_df <- .build_labels_sheet(x)
    if (nrow(labels_df) > 0L) {
      .write_sheet(wb, "Labels", labels_df)
    }
  }

  .save_workbook(wb, file)
  invisible(file)
}


# ---- codebook method --------------------------------------------------------

#' @export
write_xlsx.codebook <- function(x, file, frequencies = FALSE,
                                overwrite = TRUE, ...) {
  .check_dots_unused(...)
  .check_flag_args(c("frequencies", "overwrite"))
  .check_openxlsx2()
  .validate_xlsx_path(file, overwrite)

  wb <- openxlsx2::wb_workbook()

  # Sheet 1: Overview
  overview_df <- .build_overview_sheet(x)
  .write_sheet(wb, "Overview", overview_df)

  # Sheet 2: Codebook (mirrors HTML layout with stacked cells)
  .write_codebook_sheet(wb, x)

  # Optional: Per-variable frequency sheets
  if (isTRUE(frequencies) && !is.null(x$frequencies)) {
    freq_sheets <- .unique_sheet_names(names(x$frequencies),
                                       reserved = c("Overview", "Codebook"))
    names(freq_sheets) <- names(x$frequencies)
    for (var_name in names(x$frequencies)) {
      freq_df <- x$frequencies[[var_name]]
      if (is.data.frame(freq_df) && nrow(freq_df) > 0L) {
        # Round percentage/effective-n columns for display (2 decimals)
        round_cols <- intersect(c("prc", "valid_prc", "cum_prc", "n_eff"),
                                names(freq_df))
        for (col in round_cols) {
          freq_df[[col]] <- round(freq_df[[col]], 2)
        }
        sheet_name <- freq_sheets[[var_name]]
        .write_sheet(wb, sheet_name, freq_df)
      }
    }
  }

  .save_workbook(wb, file)
  invisible(file)
}


# ---- list method -------------------------------------------------------------

#' @export
write_xlsx.list <- function(x, file, labels = TRUE, overwrite = TRUE, ...) {
  .check_dots_unused(...)
  .check_flag_args(c("labels", "overwrite"))
  .check_openxlsx2()
  .validate_xlsx_path(file, overwrite)

  # Validate: must be a named list
  if (is.null(names(x)) || any(names(x) == "")) {
    cli::cli_abort(c(
      "{.arg x} must be a named list.",
      "i" = "Each list element becomes a sheet, named after the list entry."
    ))
  }

  # Validate: all elements must be supported types (analysis results such
  # as describe() or t_test() used to be rejected here)
  supported_types <- vapply(x, function(el) {
    is.data.frame(el) || !is.na(.xp_class(el))
  }, logical(1))
  if (any(!supported_types)) {
    bad <- names(x)[!supported_types]
    cli::cli_abort(c(
      "All list elements must be data frames or mariposa results (e.g. {.fn describe}, {.fn crosstab}, {.fn t_test}, {.fn codebook}).",
      "x" = "Unsupported element{?s}: {.val {bad}}"
    ))
  }

  wb <- openxlsx2::wb_workbook()

  # Unique sheet names (31-character limit, case-insensitive), including
  # the combined Labels sheet
  sheet_names <- .unique_sheet_names(c(names(x), "Labels"))
  labels_sheet <- sheet_names[length(sheet_names)]
  sheet_names <- stats::setNames(sheet_names[seq_along(x)], names(x))

  # Write each element to its own sheet, dispatching by type
  for (k in seq_along(x)) {
    el <- x[[k]]
    sheet_name <- sheet_names[[k]]

    if (inherits(el, "frequency")) {
      # Frequency: create sheet, then write formatted frequency tables
      wb$add_worksheet(sheet_name)
      .write_frequency_tables(wb, sheet_name, el)

    } else if (inherits(el, "codebook")) {
      # Codebook: write codebook sheet (without separate Overview)
      .write_codebook_sheet(wb, el, sheet_name = sheet_name)

    } else if (!is.data.frame(el)) {
      # Any other analysis result: its tables (crosstab: table layout)
      .write_result_sheet(wb, sheet_name, el)

    } else if (is.data.frame(el)) {
      # Data frame: standard export with header styling
      el <- .ensure_tagged_na_format(el)
      .warn_uncoded_types(el, "empty cells")
      el <- .xlsx_prepare_datetimes(el)
      .write_sheet(wb, sheet_name, el)
      # the Labels sheet below describes the columns as written
      x[[k]] <- el
    }
  }

  # Combined Labels sheet (only from data.frame elements)
  if (isTRUE(labels)) {
    df_names <- names(x)[vapply(x, is.data.frame, logical(1))]
    if (length(df_names) > 0L) {
      df_idx <- which(vapply(x, is.data.frame, logical(1)))
      all_labels <- do.call(rbind, lapply(df_idx, function(k) {
        lbl <- .build_labels_sheet(x[[k]])
        if (nrow(lbl) > 0L) {
          lbl <- cbind(Sheet = sheet_names[[k]], lbl, stringsAsFactors = FALSE)
        }
        lbl
      }))
      if (!is.null(all_labels) && nrow(all_labels) > 0L) {
        .write_sheet(wb, labels_sheet, all_labels)
      }
    }
  }

  .save_workbook(wb, file)
  invisible(file)
}


# ---- frequency method -------------------------------------------------------

#' @describeIn write_xlsx Export frequency tables to Excel
#'
#' Exports one or more frequency tables to a single Excel sheet, mirroring
#' the console print output. Each variable gets a header row, stats summary,
#' column headers, data rows, and total rows. Multiple variables are separated
#' by 3 blank rows.
#'
#' @examples
#' \donttest{
#' if (requireNamespace("openxlsx2", quietly = TRUE)) {
#'   # Single variable
#'   tmp <- tempfile(fileext = ".xlsx")
#'   frequency(survey_data, gender) |> write_xlsx(tmp)
#'
#'   # Multiple variables on one sheet
#'   tmp2 <- tempfile(fileext = ".xlsx")
#'   frequency(survey_data, gender, life_satisfaction, region) |>
#'     write_xlsx(tmp2)
#'
#'   unlink(c(tmp, tmp2))
#' }
#' }
#'
#' @export
write_xlsx.frequency <- function(x, file, overwrite = TRUE, ...) {
  .check_dots_unused(...)
  .check_flag_args("overwrite")
  .check_openxlsx2()
  .validate_xlsx_path(file, overwrite)

  wb <- openxlsx2::wb_workbook()
  wb$add_worksheet("Frequency")

  .write_frequency_tables(wb, "Frequency", x)

  .save_workbook(wb, file)
  invisible(file)
}


# ---- analysis results (default method) -----------------------------------------

#' @describeIn write_xlsx Export any other mariposa analysis result (e.g.
#'   [describe()], [crosstab()], [t_test()], [reliability()],
#'   [linear_regression()]) to one sheet. [crosstab()] results are written
#'   in the SPSS table layout (counts and the requested percentages per
#'   row category, with totals); all other results as the table
#'   [as.data.frame()][as.data.frame.mariposa] returns, followed by the
#'   secondary tables SPSS
#'   shows next to it (group descriptives, mean ranks, item statistics,
#'   model summary, ...). Grouped results keep the grouping variables as
#'   leading columns (crosstabs get one block per group).
#'
#' @examples
#' if (requireNamespace("openxlsx2", quietly = TRUE)) {
#'   # Analysis results: one sheet each, or several in one workbook
#'   tmp_res <- tempfile(fileext = ".xlsx")
#'   t_test(survey_data, age, income, group = gender) |> write_xlsx(tmp_res)
#'
#'   tmp_list <- tempfile(fileext = ".xlsx")
#'   write_xlsx(
#'     list(
#'       "Descriptives" = describe(survey_data, age, income),
#'       "Crosstab"     = crosstab(survey_data, gender, region),
#'       "ANOVA"        = oneway_anova(survey_data, age, group = education)
#'     ),
#'     tmp_list
#'   )
#'
#'   unlink(c(tmp_res, tmp_list))
#' }
#'
#' @export
write_xlsx.default <- function(x, file, overwrite = TRUE, ...) {
  .check_dots_unused(...)
  .check_flag_args("overwrite")
  if (is.na(.xp_class(x))) {
    hint <- if (any(startsWith(class(x), "summary."))) {
      c("i" = "Export the result itself, not its {.fn summary}.")
    }
    cli::cli_abort(c(
      "{.fn write_xlsx} cannot export an object of class {.cls {class(x)}}.",
      "i" = "Supported: data frames, named lists, {.fn codebook}, {.fn frequency} and the results of mariposa's analysis functions.",
      hint
    ))
  }
  .check_openxlsx2()
  .validate_xlsx_path(file, overwrite)

  wb <- openxlsx2::wb_workbook()
  .write_result_sheet(wb, .xp_title(.xp_class(x)), x)

  .save_workbook(wb, file)
  invisible(file)
}


# ============================================================================
# Frequency Table Writer
# ============================================================================

#' Write frequency tables for all variables in a frequency object
#'
#' Iterates over each variable in the frequency object and writes its
#' frequency table as a formatted block. Multiple variables are stacked
#' vertically with 3 blank rows between them.
#'
#' @param wb An openxlsx2 workbook object.
#' @param sheet Sheet name to write to.
#' @param freq_obj A frequency object (class "frequency").
#' @noRd
.write_frequency_tables <- function(wb, sheet, freq_obj) {
  opts     <- freq_obj$options
  vars     <- freq_obj$variables
  results  <- freq_obj$results
  stats_df <- freq_obj$stats
  labels   <- freq_obj$labels

  # Determine active columns based on options
  col_headers <- "Value"
  if (isTRUE(opts$show_labels)) col_headers <- c(col_headers, "Label")
  col_headers <- c(col_headers, "N")
  if (isTRUE(opts$show_prc))   col_headers <- c(col_headers, "Raw %")
  if (isTRUE(opts$show_valid)) col_headers <- c(col_headers, "Valid %")
  if (isTRUE(opts$show_sum))   col_headers <- c(col_headers, "Cum. %")

  ncols <- length(col_headers)
  cur_row <- 1L

  # One block per variable and (for grouped results) per group: all groups
  # used to be written as a single block under the first group's header,
  # with their rows summed (Total Raw % = 200) and no group labels.
  group_vars <- if (isTRUE(freq_obj$is_grouped)) {
    intersect(freq_obj$groups, names(results))
  } else {
    character(0)
  }
  groups <- if (length(group_vars) > 0L) {
    unique(results[group_vars])
  } else {
    NULL
  }
  n_groups <- if (is.null(groups)) 1L else nrow(groups)

  blocks <- list()
  for (var_name in vars) {
    for (g in seq_len(n_groups)) {
      var_results <- results[results$Variable == var_name, , drop = FALSE]
      var_stats   <- stats_df[stats_df$Variable == var_name, , drop = FALSE]
      group_text  <- NULL
      if (!is.null(groups)) {
        gv <- groups[g, , drop = FALSE]
        for (gn in group_vars) {
          var_results <- var_results[.group_match(var_results[[gn]], gv[[gn]]), ,
                                     drop = FALSE]
          if (gn %in% names(var_stats)) {
            var_stats <- var_stats[.group_match(var_stats[[gn]], gv[[gn]]), ,
                                   drop = FALSE]
          }
        }
        group_text <- .format_group_label(gv)
      }
      if (nrow(var_results) == 0L) next
      blocks[[length(blocks) + 1L]] <- list(var = var_name, results = var_results,
                                            stats = var_stats, group = group_text)
    }
  }

  for (b_idx in seq_along(blocks)) {
    blk <- blocks[[b_idx]]
    var_name <- blk$var
    var_label <- if (!is.null(labels) && var_name %in% names(labels)) {
      labels[var_name]
    } else {
      ""
    }

    # --- Row 1: Variable header (merged, bold), with the group ---
    header_text <- if (!is.na(var_label) && nzchar(var_label)) {
      paste0(var_name, " (", var_label, ")")
    } else {
      var_name
    }
    if (!is.null(blk$group)) header_text <- paste0(header_text, " \u2014 ", blk$group)
    .freq_write_variable_header(wb, sheet, cur_row, ncols, header_text)
    cur_row <- cur_row + 1L

    # --- Row 2: Stats summary (gray text) ---
    if (nrow(blk$stats) > 0L) {
      .freq_write_stats_row(wb, sheet, cur_row, ncols, blk$stats)
      cur_row <- cur_row + 1L
    }

    # --- Row 3: Column headers ---
    .freq_write_col_headers(wb, sheet, cur_row, col_headers)
    cur_row <- cur_row + 1L

    # --- Data rows + summary rows ---
    cur_row <- .freq_write_data_rows(
      wb, sheet, cur_row, blk$results, col_headers, opts
    )

    # 3 blank rows between blocks (except after the last one)
    if (b_idx < length(blocks)) {
      cur_row <- cur_row + 3L
    }
  }

  # Column widths
  .freq_set_col_widths(wb, sheet, col_headers)

  # Freeze pane: nothing to freeze (headers repeat per variable)
}


#' Write the variable header row (merged, bold)
#' @noRd
.freq_write_variable_header <- function(wb, sheet, row, ncols, text) {
  start_col <- openxlsx2::int2col(1)
  end_col   <- openxlsx2::int2col(ncols)
  dims <- paste0(start_col, row, ":", end_col, row)

  wb$add_data(sheet = sheet, x = text,
              dims = paste0(start_col, row), col_names = FALSE)
  wb$merge_cells(sheet = sheet, dims = dims)

  # Bold, 11pt
  wb$add_font(sheet = sheet, dims = dims, bold = TRUE, size = 11)
}


#' Write the stats summary row (gray text)
#' @noRd
.freq_write_stats_row <- function(wb, sheet, row, ncols, var_stats) {
  # Counts rounded like the console print (%.0f): weighted N used to show
  # floating-point noise ("N=5245.99999999998")
  parts <- c(paste0("N=", format(round(var_stats$total_n[1]), big.mark = "")))
  if ("valid_n" %in% names(var_stats)) {
    parts <- c(parts, paste0("Valid N=",
                             format(round(var_stats$valid_n[1]), big.mark = "")))
  }
  if ("mean" %in% names(var_stats) && !is.na(var_stats$mean[1])) {
    parts <- c(parts, paste0("Mean=", fmt_num(var_stats$mean[1], 2)))
  }
  if ("sd" %in% names(var_stats) && !is.na(var_stats$sd[1])) {
    parts <- c(parts, paste0("SD=", fmt_num(var_stats$sd[1], 2)))
  }
  if ("skewness" %in% names(var_stats) && !is.na(var_stats$skewness[1])) {
    parts <- c(parts, paste0("Skewness=", fmt_num(var_stats$skewness[1], 2)))
  }

  stats_text <- paste(parts, collapse = "    ")

  start_col <- openxlsx2::int2col(1)
  end_col   <- openxlsx2::int2col(ncols)
  dims <- paste0(start_col, row, ":", end_col, row)

  wb$add_data(sheet = sheet, x = stats_text,
              dims = paste0(start_col, row), col_names = FALSE)
  wb$merge_cells(sheet = sheet, dims = dims)

  # Gray text, regular size
  wb$add_font(sheet = sheet, dims = dims, size = 10,
              color = openxlsx2::wb_color("888888"))
}


#' Write column headers row (bold, bottom border)
#' @noRd
.freq_write_col_headers <- function(wb, sheet, row, col_headers) {
  for (j in seq_along(col_headers)) {
    dims <- paste0(openxlsx2::int2col(j), row)
    wb$add_data(sheet = sheet, x = col_headers[j], dims = dims,
                col_names = FALSE)
  }

  dims_range <- paste0(
    openxlsx2::int2col(1), row, ":",
    openxlsx2::int2col(length(col_headers)), row
  )
  wb$add_font(sheet = sheet, dims = dims_range, bold = TRUE, size = 10)
  wb$add_border(sheet = sheet, dims = dims_range,
                bottom_color = openxlsx2::wb_color("000000"),
                bottom_border = "thin")
}


#' Write data rows, summary rows, and tagged NA rows
#'
#' Mirrors the print_table() logic from frequency.R.
#'
#' @return The next available row index after writing.
#' @noRd
.freq_write_data_rows <- function(wb, sheet, start_row, results, col_headers, opts) {
  cur_row <- start_row

  has_tagged_rows <- "na_display_value" %in% names(results) &&
    any(!is.na(results$na_display_value))

  if (has_tagged_rows) {
    cur_row <- .freq_write_tagged_layout(
      wb, sheet, cur_row, results, col_headers, opts
    )
  } else {
    cur_row <- .freq_write_standard_layout(
      wb, sheet, cur_row, results, col_headers, opts
    )
  }

  cur_row
}


#' Standard layout: valid rows -> Total Valid -> NA rows -> Total Missing
#' @noRd
.freq_write_standard_layout <- function(wb, sheet, start_row, results,
                                         col_headers, opts) {
  cur_row <- start_row
  ncols <- length(col_headers)

  na_idx <- is.na(results$value)
  valid_rows <- results[!na_idx, , drop = FALSE]
  na_rows    <- results[na_idx, , drop = FALSE]
  has_na <- nrow(na_rows) > 0L && isTRUE(opts$show_na)

  # Write valid data rows
  for (i in seq_len(nrow(valid_rows))) {
    .freq_write_one_row(wb, sheet, cur_row, valid_rows[i, ], col_headers,
                        opts, style = "data")
    cur_row <- cur_row + 1L
  }

  # Summary section
  valid_freq <- sum(valid_rows$freq, na.rm = TRUE)
  valid_prc  <- sum(valid_rows$prc, na.rm = TRUE)

  if (has_na) {
    na_freq <- sum(na_rows$freq, na.rm = TRUE)
    na_prc  <- sum(na_rows$prc, na.rm = TRUE)

    # Total Valid row
    .freq_write_summary_row(wb, sheet, cur_row, col_headers, opts,
                            value = "Total", sublabel = "Total Valid",
                            freq = valid_freq, prc = valid_prc,
                            valid_prc = 100, cum_prc = NA)
    cur_row <- cur_row + 1L

    # NA data rows
    for (i in seq_len(nrow(na_rows))) {
      .freq_write_one_row(wb, sheet, cur_row, na_rows[i, ], col_headers,
                          opts, style = "na")
      cur_row <- cur_row + 1L
    }

    # Total Missing row
    .freq_write_summary_row(wb, sheet, cur_row, col_headers, opts,
                            value = "Total", sublabel = "Total Missing",
                            freq = na_freq, prc = na_prc,
                            valid_prc = NA, cum_prc = NA)
    cur_row <- cur_row + 1L
  } else {
    # Simple total
    .freq_write_summary_row(wb, sheet, cur_row, col_headers, opts,
                            value = "Total", sublabel = "",
                            freq = valid_freq, prc = valid_prc,
                            valid_prc = 100, cum_prc = NA)
    cur_row <- cur_row + 1L
  }

  cur_row
}


#' Tagged NA layout: uses pre-expanded results with na_display_value
#' @noRd
.freq_write_tagged_layout <- function(wb, sheet, start_row, results,
                                       col_headers, opts) {
  cur_row <- start_row
  ncols <- length(col_headers)

  prev_was_na_row <- FALSE

  for (i in seq_len(nrow(results))) {
    row <- results[i, ]

    is_na_row <- isTRUE(row$is_na_row)
    ndv <- row$na_display_value

    # Determine row style and whether to insert a separator
    if (!is.na(ndv)) {
      if (ndv == "Total") {
        # Total Valid summary row
        lbl <- as.character(row$label)
        .freq_write_summary_row(
          wb, sheet, cur_row, col_headers, opts,
          value = "Total", sublabel = if (is.na(lbl)) "Total Valid" else lbl,
          freq = row$freq, prc = row$prc,
          valid_prc = if (is.na(row$valid_prc)) NA else row$valid_prc,
          cum_prc = if (is.na(row$cum_prc)) NA else row$cum_prc
        )
        cur_row <- cur_row + 1L
        prev_was_na_row <- FALSE
        next

      } else if (ndv == "NA(total)") {
        # Total Missing summary row
        lbl <- as.character(row$label)
        .freq_write_summary_row(
          wb, sheet, cur_row, col_headers, opts,
          value = "Total", sublabel = if (is.na(lbl)) "Total Missing" else lbl,
          freq = row$freq, prc = row$prc,
          valid_prc = NA, cum_prc = NA
        )
        cur_row <- cur_row + 1L
        prev_was_na_row <- FALSE
        next

      } else if (is_na_row) {
        # Individual tagged NA row
        .freq_write_one_row(wb, sheet, cur_row, row, col_headers, opts,
                            style = "tagged_na", display_value = ndv)
        cur_row <- cur_row + 1L
        prev_was_na_row <- TRUE
        next
      }
    }

    # Regular data row
    .freq_write_one_row(wb, sheet, cur_row, row, col_headers, opts,
                        style = "data")
    cur_row <- cur_row + 1L
    prev_was_na_row <- FALSE
  }

  cur_row
}


#' Write a single data row to the frequency sheet
#' @param style One of "data", "na", "tagged_na"
#' @param display_value Optional override for the value cell (for tagged NAs)
#' @noRd
.freq_write_one_row <- function(wb, sheet, row, data_row, col_headers, opts,
                                 style = "data", display_value = NULL) {
  ncols <- length(col_headers)
  col_idx <- 0L

  # Value
  col_idx <- col_idx + 1L
  if (!is.null(display_value)) {
    val <- display_value
  } else if (is.na(data_row$value)) {
    val <- "NA"
  } else {
    val <- as.character(data_row$value)
  }
  # System-missing values as SPSS FREQUENCIES labels them
  if (identical(val, "NA")) val <- "System"
  .write_cell(wb, sheet, row, col_idx, val)

  # Label
  if (isTRUE(opts$show_labels)) {
    col_idx <- col_idx + 1L
    lbl <- if (is.na(data_row$label) || data_row$label == "") "" else as.character(data_row$label)
    .write_cell(wb, sheet, row, col_idx, lbl)
  }

  # N
  col_idx <- col_idx + 1L
  .write_cell(wb, sheet, row, col_idx, round(data_row$freq))

  # Raw %
  if (isTRUE(opts$show_prc)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(data_row$prc)) "" else round(data_row$prc, 2))
  }

  # Valid %
  if (isTRUE(opts$show_valid)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(data_row$valid_prc)) "" else round(data_row$valid_prc, 2))
  }

  # Cum. %
  if (isTRUE(opts$show_sum)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(data_row$cum_prc)) "" else round(data_row$cum_prc, 2))
  }

  .freq_format_percent(wb, sheet, row, col_headers)

  # NA rows: gray text to visually separate from valid data
  if (style == "tagged_na" || style == "na") {
    dims <- paste0(openxlsx2::int2col(1), row, ":",
                   openxlsx2::int2col(ncols), row)
    wb$add_font(sheet = sheet, dims = dims,
                color = openxlsx2::wb_color("999999"))
  }
}


#' Write a summary row (Total Valid, Total Missing, Total)
#' @noRd
.freq_write_summary_row <- function(wb, sheet, row, col_headers, opts,
                                     value, sublabel, freq, prc,
                                     valid_prc, cum_prc) {
  ncols <- length(col_headers)
  col_idx <- 0L

  # Value column: "Total"

  col_idx <- col_idx + 1L
  .write_cell(wb, sheet, row, col_idx, value)

  # Label column: "Total Valid" / "Total Missing" / ""
  if (isTRUE(opts$show_labels)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx, sublabel)
  }

  # N
  col_idx <- col_idx + 1L
  .write_cell(wb, sheet, row, col_idx, round(freq))

  # Raw %
  if (isTRUE(opts$show_prc)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(prc)) "" else round(prc, 2))
  }

  # Valid %
  if (isTRUE(opts$show_valid)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(valid_prc)) "" else round(valid_prc, 2))
  }

  # Cum. %
  if (isTRUE(opts$show_sum)) {
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row, col_idx,
                if (is.na(cum_prc)) "" else round(cum_prc, 2))
  }

  .freq_format_percent(wb, sheet, row, col_headers)

  # Bold + top border
  dims <- paste0(openxlsx2::int2col(1), row, ":",
                 openxlsx2::int2col(ncols), row)
  wb$add_font(sheet = sheet, dims = dims, bold = TRUE, size = 10)
  wb$add_border(sheet = sheet, dims = dims,
                top_color = openxlsx2::wb_color("000000"),
                top_border = "thin")
}


#' Show the percentages of a frequency row with two decimals
#' @noRd
.freq_format_percent <- function(wb, sheet, row, col_headers) {
  for (j in grep("%", col_headers, fixed = TRUE)) {
    wb$add_numfmt(sheet = sheet, dims = paste0(openxlsx2::int2col(j), row),
                  numfmt = "0.00")
  }
}


#' Set column widths for frequency sheet
#' @noRd
.freq_set_col_widths <- function(wb, sheet, col_headers) {
  for (j in seq_along(col_headers)) {
    w <- switch(col_headers[j],
      "Value" = 18,
      "Label" = 28,
      "N"     = 12,
      "Raw %" = 12,
      "Valid %" = 12,
      "Cum. %" = 12,
      14  # default
    )
    wb$set_col_widths(sheet = sheet, cols = j, widths = w)
  }
}


# ============================================================================
# Internal Helpers
# ============================================================================

#' Convert haven_labelled_spss columns to tagged NA format
#'
#' When data is loaded with `haven::read_sav(user_na = TRUE)` directly
#' (instead of through `read_spss()`), columns have `haven_labelled_spss`
#' class with `na_values`/`na_range` attributes but no tagged NAs.
#' This function converts them to the tagged NA format with `na_tag_map`
#' so that write_xlsx() can produce a correct Labels sheet and read_xlsx()
#' can reconstruct the missing value structure on roundtrip.
#'
#' @param data A data frame potentially containing haven_labelled_spss columns.
#' @return The data frame with haven_labelled_spss columns converted.
#' @noRd
.ensure_tagged_na_format <- function(data) {
  has_spss_na <- vapply(data, .has_spss_na, logical(1))

  if (any(has_spss_na)) {
    data <- .tag_spss_missing_values(data, verbose = FALSE)
  }

  data
}


#' Does a column carry SPSS user-missing definitions (na_values/na_range)?
#' @noRd
.has_spss_na <- function(col) {
  inherits(col, "haven_labelled_spss") ||
    (inherits(col, "haven_labelled") &&
       (!is.null(attr(col, "na_values", exact = TRUE)) ||
        !is.null(attr(col, "na_range", exact = TRUE))))
}


#' One vector in the tagged-NA form of read_spss()
#'
#' User-missing codes of a haven_labelled_spss vector
#' (haven::read_sav(user_na = TRUE)) become missing types; every other
#' vector is returned unchanged.
#' @noRd
.spss_na_as_tags <- function(x) {
  if (!.has_spss_na(x)) return(x)
  .tag_spss_missing_values(tibble::tibble(x = x), verbose = FALSE)$x
}


#' Dates Excel cannot store, written as text
#'
#' Excel counts days from 1900-01-01 and treats 1900 as a leap year, so it
#' cannot store dates before 1900-01-01, and dates before 1900-03-01 moved
#' by a day in a write_xlsx()/read_xlsx() round trip. A Date or POSIXct
#' column with such values is written as ISO text instead (with a warning);
#' the Labels sheet marks it so read_xlsx() restores the dates. Date-times
#' are written as clock time (.datetimes_as_clock_time()).
#' @noRd
.xlsx_prepare_datetimes <- function(data) {
  data <- .datetimes_as_clock_time(data, "Excel")
  as_text <- character(0)
  for (i in seq_along(data)) {
    x <- data[[i]]
    if (inherits(x, "Date")) {
      early <- any(x < as.Date("1900-03-01"), na.rm = TRUE)
      fmt <- "%Y-%m-%d"
      type <- "Date"
    } else if (inherits(x, "POSIXct")) {
      early <- any(x < as.POSIXct("1900-03-01", tz = "UTC"), na.rm = TRUE)
      fractional <- any(as.numeric(x) %% 1 != 0, na.rm = TRUE)
      fmt <- if (fractional) "%Y-%m-%d %H:%M:%OS6" else "%Y-%m-%d %H:%M:%S"
      type <- "POSIXct"
    } else {
      next
    }
    if (!early) next
    txt <- format(x, fmt)
    txt[is.na(x)] <- NA_character_
    attr(txt, "label") <- attr(x, "label", exact = TRUE)
    attr(txt, "xlsx_column_type") <- type
    data[[i]] <- txt
    as_text <- c(as_text, names(data)[i])
  }
  if (length(as_text) > 0L) {
    them <- if (length(as_text) == 1L) "it" else "them"
    cli::cli_warn(c(
      "Excel cannot store dates before 1 March 1900 correctly. Wrote {.var {as_text}} as text (YYYY-MM-DD).",
      "i" = "{.fn read_xlsx} turns {them} back into dates; Excel shows {them} as text."
    ))
  }
  data
}


#' Save a workbook without ever destroying an existing file
#'
#' The overwrite check happened before (.validate_xlsx_path()); the file is
#' written to a temporary file first and replaces `file` only when complete.
#' @noRd
.save_workbook <- function(wb, file, call = rlang::caller_env()) {
  .write_atomically(file, function(tmp) {
    openxlsx2::wb_save(wb, file = tmp, overwrite = TRUE)
  }, call = call)
}


#' Check openxlsx2 availability
#' @noRd
.check_openxlsx2 <- function() {
  if (!requireNamespace("openxlsx2", quietly = TRUE)) {
    cli::cli_abort(c(
      "Package {.pkg openxlsx2} is required for Excel export.",
      "i" = "Install it with: {.code install.packages(\"openxlsx2\")}"
    ), call = .user_env())
  }
}


#' Validate xlsx file path
#' @noRd
.validate_xlsx_path <- function(file, overwrite, call = rlang::caller_env()) {
  if (!is.character(file) || length(file) != 1L ||
      !grepl("\\.xlsx$", file, ignore.case = TRUE)) {
    cli::cli_abort(c(
      "{.arg file} must end in {.val .xlsx}.",
      "x" = "Got: {.file {file}}"
    ), call = call)
  }
  file_dir <- dirname(file)
  if (!dir.exists(file_dir)) {
    cli::cli_abort(c(
      "Cannot write the Excel file to {.path {file}}.",
      "x" = "Directory {.path {file_dir}} does not exist.",
      "i" = "Create the directory first or choose an existing one."
    ), call = call)
  }
  if (!isTRUE(overwrite) && file.exists(file)) {
    cli::cli_abort(c(
      "File already exists: {.file {file}}",
      "i" = "Use {.code overwrite = TRUE} to replace it."
    ), call = .user_env())
  }
}


#' Sanitize sheet name to Excel limits
#' @noRd
.sanitize_sheet_name <- function(name) {
  # Replace invalid Excel sheet name characters: [ ] * ? / \ :
  name <- gsub("[][*?/\\\\:]", "_", name)
  # Truncate to 31 characters (Excel limit)
  if (nchar(name) > 31L) {
    name <- substr(name, 1L, 31L)
  }
  name
}


#' Unique, valid Excel sheet names
#'
#' Excel sheet names are case-insensitive and limited to 31 characters, so
#' two long list names sharing their first 31 characters (or a data sheet
#' called "Labels") collided and openxlsx2 aborted without writing a file.
#' Collisions get a numeric suffix within the 31-character limit; renamed
#' sheets are announced once.
#'
#' @param nms Requested names (in order)
#' @param reserved Names already taken (e.g. "Overview")
#' @return Character vector of final sheet names, same length as `nms`
#' @noRd
.unique_sheet_names <- function(nms, reserved = character(0)) {
  out <- character(length(nms))
  taken <- tolower(reserved)
  for (k in seq_along(nms)) {
    base <- .sanitize_sheet_name(nms[k])
    cand <- base
    j <- 1L
    while (tolower(cand) %in% taken) {
      j <- j + 1L
      suffix <- paste0("_", j)
      cand <- paste0(substr(base, 1L, 31L - nchar(suffix)), suffix)
    }
    out[k] <- cand
    taken <- c(taken, tolower(cand))
  }
  changed <- out != nms
  if (any(changed)) {
    shown <- paste0(nms[changed], " -> ", out[changed])
    cli::cli_inform(c(
      "i" = "Excel sheet names are limited to 31 characters and must be unique; renamed {sum(changed)} sheet{?s}:",
      stats::setNames(shown, rep("*", length(shown)))
    ))
  }
  out
}


#' Write a data frame to a worksheet with header formatting
#' @noRd
.write_sheet <- function(wb, sheet_name, df) {
  # Sanitize name to ensure add_worksheet and add_data use the same name
  sheet_name <- .sanitize_sheet_name(sheet_name)
  wb$add_worksheet(sheet_name)

  # Convert haven_labelled columns to base types for Excel compatibility
  for (i in seq_len(ncol(df))) {
    if (inherits(df[[i]], "haven_labelled") && is.character(df[[i]])) {
      # labelled string variable: its codes as text
      df[[i]] <- as.character(.plain_numeric(df[[i]]))
    } else if (inherits(df[[i]], "haven_labelled")) {
      tag_map <- attr(df[[i]], "na_tag_map")
      if (!is.null(tag_map) && is.numeric(tag_map)) {
        # Preserve original missing codes (-9, -11, etc.) in data cells
        # so read_xlsx() can reconstruct tagged NAs on roundtrip
        df[[i]] <- as.double(.plain_numeric(untag_na(df[[i]])))
      } else {
        df[[i]] <- as.double(df[[i]])
      }
    }
  }

  wb$add_data(sheet = sheet_name, x = df)

  # Style header row: bold, dark background, white text
  if (nrow(df) > 0L || ncol(df) > 0L) {
    .style_header_row(wb, sheet_name, ncol(df))
    # Freeze first row
    wb$freeze_pane(sheet = sheet_name, first_row = TRUE)
    # Auto column widths
    wb$set_col_widths(sheet = sheet_name, cols = seq_len(ncol(df)),
                      widths = "auto")
  }
}


#' Apply header formatting to a worksheet
#' @noRd
.style_header_row <- function(wb, sheet, ncol) {
  if (ncol == 0L) return(invisible(NULL))
  dims <- paste0(openxlsx2::int2col(1), "1:",
                 openxlsx2::int2col(ncol), "1")
  wb$add_font(sheet = sheet, dims = dims, bold = TRUE,
              color = openxlsx2::wb_color("FFFFFF"))
  wb$add_fill(sheet = sheet, dims = dims,
              color = openxlsx2::wb_color("3B3F51"))
}


# ============================================================================
# Labels Sheet Builder (for data.frame and list methods)
# ============================================================================

#' Build the Labels reference sheet from a data frame
#' @noRd
.build_labels_sheet <- function(data) {
  # Rows are collected as column vectors per variable and bound once at the
  # end: rbind() of thousands of one-row data frames (plus a per-row
  # vapply(haven::na_tag)) dominated write_xlsx() on ALLBUS.
  rows <- list()
  add_rows <- function(value, value_label, type) {
    n <- length(value)
    rows[[length(rows) + 1L]] <<- list(
      Variable = rep(col_name, n),
      Variable_Label = rep(var_label, n),
      Value = as.character(value),
      Value_Label = as.character(value_label),
      Type = rep(type, n),
      Column_Type = rep(col_type, n)
    )
  }

  for (col_name in names(data)) {
    x <- data[[col_name]]
    var_label <- attr(x, "label", exact = TRUE)
    if (is.null(var_label)) var_label <- ""

    labels_attr <- attr(x, "labels", exact = TRUE)
    tag_map <- attr(x, "na_tag_map", exact = TRUE)

    # Determine column type for roundtrip reconstruction
    col_type <- if (inherits(x, "haven_labelled") && is.character(x)) {
      "haven_labelled_chr"
    } else if (inherits(x, "haven_labelled")) {
      "haven_labelled"
    } else if (is.factor(x)) {
      "factor"
    } else if (!is.null(attr(x, "xlsx_column_type", exact = TRUE))) {
      # dates written as text (.xlsx_prepare_datetimes())
      attr(x, "xlsx_column_type", exact = TRUE)
    } else {
      ""
    }

    has_content <- FALSE

    # Labelled string variable: valid labels, then the SPSS user-missing
    # strings (with their labels) as "missing" rows
    if (identical(col_type, "haven_labelled_chr")) {
      miss <- .string_missing_values(x)
      lab_vals <- if (is.null(labels_attr)) character(0) else as.character(labels_attr)
      lab_names <- if (is.null(labels_attr)) character(0) else names(labels_attr)
      valid <- !lab_vals %in% miss
      if (any(valid)) {
        add_rows(lab_vals[valid], lab_names[valid], "valid")
        has_content <- TRUE
      }
      if (length(miss) > 0L) {
        add_rows(miss, lab_names[match(miss, lab_vals)], "missing")
        has_content <- TRUE
      }
      labels_attr <- NULL
    }

    # Value labels (non-NA entries, excluding values claimed by na_tag_map)
    if (!is.null(labels_attr)) {
      valid_labels <- labels_attr[!is.na(labels_attr)]
      # Exclude values that are in na_tag_map (those are missing, not valid)
      if (!is.null(tag_map)) {
        valid_labels <- valid_labels[!unname(valid_labels) %in% unname(tag_map)]
      }
      if (length(valid_labels) > 0L) {
        add_rows(unname(valid_labels), names(valid_labels), "valid")
        has_content <- TRUE
      }
    }

    # Factor levels (if not haven-labelled)
    if (is.factor(x) && is.null(labels_attr)) {
      add_rows(levels(x), levels(x), "valid")
      has_content <- TRUE
    }

    # Tagged NA entries
    if (!is.null(tag_map)) {
      na_label <- rep("", length(tag_map))
      if (!is.null(labels_attr)) {
        # First: tagged NA entries (normal case after .tag_spss_missing_values)
        na_entries <- labels_attr[is.na(labels_attr)]
        if (length(na_entries) > 0L) {
          hit <- match(names(tag_map), .na_tags(na_entries))
          na_label[!is.na(hit)] <- names(na_entries)[hit[!is.na(hit)]]
        }
        # Fallback: look up the numeric code in non-NA labels
        # (covers the case where labels were not converted to tagged NAs)
        non_na_entries <- labels_attr[!is.na(labels_attr)]
        code_hit <- match(unname(tag_map), unname(non_na_entries))
        fill <- !nzchar(na_label) & !is.na(code_hit)
        na_label[fill] <- names(non_na_entries)[code_hit[fill]]
      }
      add_rows(unname(tag_map), na_label, "missing")
      has_content <- TRUE
    }

    # Variable with label but no value labels, or dates written as text:
    # still include
    if (!has_content && (nzchar(var_label) || nzchar(col_type))) {
      add_rows("", "", "")
    }
  }

  cols <- c("Variable", "Variable_Label", "Value", "Value_Label", "Type",
            "Column_Type")
  out <- lapply(stats::setNames(cols, cols), function(nm) {
    as.character(unlist(lapply(rows, `[[`, nm), use.names = FALSE))
  })
  as.data.frame(out, stringsAsFactors = FALSE)
}


# ============================================================================
# Codebook Sheet Builder (mirrors HTML layout)
# ============================================================================

#' Write the Codebook sheet that mirrors the HTML codebook layout
#'
#' Each variable gets ONE row. Values, Value Labels, and Freq. are stacked
#' inside cells using line breaks. Tagged NAs appear below a "---" separator,
#' matching the visual style of the HTML codebook.
#'
#' @noRd
.write_codebook_sheet <- function(wb, cb_obj, sheet_name = "Codebook") {
  sheet <- .sanitize_sheet_name(sheet_name)
  wb$add_worksheet(sheet)

  tbl <- cb_obj$codebook
  opts <- cb_obj$options
  freq_list <- cb_obj$frequencies

  # Determine columns based on codebook options
  headers <- c()
  if (isTRUE(opts$show_id)) headers <- c(headers, "ID")
  headers <- c(headers, "Name")
  if (isTRUE(opts$show_type)) headers <- c(headers, "Type")
  if (isTRUE(opts$show_labels)) headers <- c(headers, "Label")
  if (isTRUE(opts$show_values)) headers <- c(headers, "Values", "Value Labels")
  if (isTRUE(opts$show_freq)) headers <- c(headers, "Freq.")

  ncols <- length(headers)

  # Write header row
  for (j in seq_along(headers)) {
    dims <- paste0(openxlsx2::int2col(j), "1")
    wb$add_data(sheet = sheet, x = headers[j], dims = dims,
                col_names = FALSE)
  }
  .style_header_row(wb, sheet, ncols)
  wb$freeze_pane(sheet = sheet, first_row = TRUE)

  # Build each variable row
  for (i in seq_len(nrow(tbl))) {
    row_idx <- i + 1L  # Excel row (1-based, header is row 1)
    col_idx <- 0L

    # --- ID ---
    if (isTRUE(opts$show_id)) {
      col_idx <- col_idx + 1L
      .write_cell(wb, sheet, row_idx, col_idx, tbl$position[i])
    }

    # --- Name ---
    col_idx <- col_idx + 1L
    .write_cell(wb, sheet, row_idx, col_idx, tbl$name[i])

    # --- Type ---
    if (isTRUE(opts$show_type)) {
      col_idx <- col_idx + 1L
      .write_cell(wb, sheet, row_idx, col_idx, tbl$type_short[i])
    }

    # --- Label ---
    if (isTRUE(opts$show_labels)) {
      col_idx <- col_idx + 1L
      lbl <- if (!is.na(tbl$label[i])) tbl$label[i] else ""
      .write_cell(wb, sheet, row_idx, col_idx, lbl)
    }

    # --- Values, Value Labels, Freq (stacked cells) ---
    if (isTRUE(opts$show_values) || isTRUE(opts$show_freq)) {
      stacked <- .build_stacked_cells(tbl, i, freq_list, opts)

      if (isTRUE(opts$show_values)) {
        col_idx <- col_idx + 1L
        .write_cell(wb, sheet, row_idx, col_idx, stacked$values, wrap = TRUE)
        col_idx <- col_idx + 1L
        .write_cell(wb, sheet, row_idx, col_idx, stacked$labels, wrap = TRUE)
      }

      if (isTRUE(opts$show_freq)) {
        col_idx <- col_idx + 1L
        .write_cell(wb, sheet, row_idx, col_idx, stacked$freqs, wrap = TRUE)
      }
    }
  }

  # Column widths: auto for metadata columns, fixed for stacked columns
  wb$set_col_widths(sheet = sheet, cols = seq_len(ncols), widths = "auto")

  # Widen value/label/freq columns since auto-width doesn't handle \n well
  if (isTRUE(opts$show_values)) {
    val_col <- which(headers == "Values")
    lbl_col <- which(headers == "Value Labels")
    if (length(val_col) > 0L) {
      wb$set_col_widths(sheet = sheet, cols = val_col, widths = 14)
    }
    if (length(lbl_col) > 0L) {
      wb$set_col_widths(sheet = sheet, cols = lbl_col, widths = 28)
    }
  }
  if (isTRUE(opts$show_freq)) {
    freq_col <- which(headers == "Freq.")
    if (length(freq_col) > 0L) {
      wb$set_col_widths(sheet = sheet, cols = freq_col, widths = 10)
    }
  }

  # Vertical alignment: top for all data cells
  if (nrow(tbl) > 0L) {
    data_dims <- paste0(
      openxlsx2::int2col(1), "2:",
      openxlsx2::int2col(ncols), nrow(tbl) + 1L
    )
    wb$add_cell_style(sheet = sheet, dims = data_dims,
                      vertical = "top")
  }
}


#' Build stacked cell content for Values, Value Labels, and Freq columns
#'
#' Mirrors the HTML codebook: valid values first, then "---" separator,
#' then tagged NAs (italic in the HTML, shown with their codes).
#'
#' @return List with elements: values, labels, freqs (each a single string
#'   with \\n line breaks)
#' @noRd
.build_stacked_cells <- function(tbl, i, freq_list, opts) {
  emp_vals <- tbl$empirical_values[[i]]
  # Raw matching keys (display values may be formatted/truncated); NA keys
  # mark display-only entries such as "... (N more)" truncation notes
  emp_keys <- if ("empirical_keys" %in% names(tbl)) {
    tbl$empirical_keys[[i]]
  } else {
    emp_vals
  }
  val_labels <- tbl$value_labels[[i]]
  is_rng <- tbl$is_range[i]
  na_vals <- tbl$na_values[[i]]
  na_lbls <- tbl$na_labels[[i]]
  n_sys_na <- tbl$n_system_na[i]
  freq_data <- freq_list[[tbl$name[i]]]

  val_lines <- character(0)
  lbl_lines <- character(0)
  freq_lines <- character(0)

  if (is_rng) {
    # Range display (single line)
    val_lines <- paste(emp_vals, collapse = "")
    lbl_lines <- ""
    freq_lines <- ""
  } else if (length(emp_vals) > 0L) {
    # Per-value lines (lookups on raw keys, display on formatted values)
    for (j in seq_along(emp_vals)) {
      v <- emp_vals[j]
      k <- emp_keys[j]
      val_lines <- c(val_lines, v)

      # Value label
      lbl_text <- if (!is.na(k) && !is.null(val_labels) &&
                      k %in% names(val_labels)) {
        unname(val_labels[k])
      } else {
        ""
      }
      lbl_lines <- c(lbl_lines, lbl_text)

      # Frequency
      freq_text <- ""
      if (!is.null(freq_data) && !is.na(k)) {
        freq_row <- freq_data[as.character(freq_data$value) == k, ]
        if (nrow(freq_row) > 0L) {
          freq_text <- as.character(round(freq_row$freq[1]))
        }
      }
      freq_lines <- c(freq_lines, freq_text)
    }
  }

  # Tagged NA section (below separator)
  if (isTRUE(opts$show_na) && length(na_vals) > 0L) {
    sep <- "\u2500\u2500\u2500"  # "───" thin horizontal line
    val_lines <- c(val_lines, sep)
    lbl_lines <- c(lbl_lines, sep)
    freq_lines <- c(freq_lines, sep)

    for (nav in na_vals) {
      val_lines <- c(val_lines, nav)

      # NA label
      na_lbl_text <- if (nav %in% names(na_lbls)) {
        unname(na_lbls[nav])
      } else {
        ""
      }
      lbl_lines <- c(lbl_lines, na_lbl_text)

      # NA frequency
      na_freq_text <- ""
      if (!is.null(freq_data) && "na_display_value" %in% names(freq_data)) {
        na_freq_row <- freq_data[
          !is.na(freq_data$na_display_value) &
            freq_data$na_display_value == nav, ]
        if (nrow(na_freq_row) > 0L) {
          na_freq_text <- as.character(round(na_freq_row$freq[1]))
        }
      }
      freq_lines <- c(freq_lines, na_freq_text)
    }

    # System NA row
    if (n_sys_na > 0L) {
      val_lines <- c(val_lines, "NA")
      lbl_lines <- c(lbl_lines, "(system missing)")

      sys_freq_text <- ""
      if (!is.null(freq_data) && "na_display_value" %in% names(freq_data)) {
        sys_freq_row <- freq_data[
          !is.na(freq_data$na_display_value) &
            freq_data$na_display_value == "NA", ]
        if (nrow(sys_freq_row) > 0L) {
          sys_freq_text <- as.character(round(sys_freq_row$freq[1]))
        } else {
          sys_freq_text <- as.character(n_sys_na)
        }
      } else {
        sys_freq_text <- as.character(n_sys_na)
      }
      freq_lines <- c(freq_lines, sys_freq_text)
    }
  }

  list(
    values = paste(val_lines, collapse = "\n"),
    labels = paste(lbl_lines, collapse = "\n"),
    freqs  = paste(freq_lines, collapse = "\n")
  )
}


#' Write a single cell value to a worksheet
#' @noRd
.write_cell <- function(wb, sheet, row, col, value, wrap = FALSE) {
  dims <- paste0(openxlsx2::int2col(col), row)
  wb$add_data(sheet = sheet, x = value, dims = dims, col_names = FALSE)
  if (wrap) {
    wb$add_cell_style(sheet = sheet, dims = dims, wrap_text = TRUE)
  }
}


# ============================================================================
# Overview Sheet Builder
# ============================================================================

#' Build the Overview sheet from a codebook object
#' @noRd
.build_overview_sheet <- function(cb) {
  info <- cb$data_info

  rows <- list()
  .add_row <- function(field, value) {
    rows[[length(rows) + 1L]] <<- data.frame(
      Field = field, Value = as.character(value), stringsAsFactors = FALSE
    )
  }

  if (!is.null(info$name))        .add_row("Dataset", info$name)
  if (!is.null(info$nrow))        .add_row("Observations", info$nrow)
  if (!is.null(info$ncol))        .add_row("Variables", info$ncol)
  if (!is.null(info$n_selected))  .add_row("Selected Variables", info$n_selected)
  if (!is.null(info$n_numeric))   .add_row("Numeric Variables", info$n_numeric)
  if (!is.null(info$n_factors))   .add_row("Factor Variables", info$n_factors)
  if (!is.null(info$n_character)) .add_row("Character Variables", info$n_character)
  if (!is.null(info$n_labelled))  .add_row("Labelled Variables", info$n_labelled)
  if (!is.null(info$n_missing_any)) .add_row("Variables with Missing", info$n_missing_any)
  if (!is.null(cb$weights))       .add_row("Weights", cb$weights)

  .add_row("Generated", format(Sys.time(), "%Y-%m-%d %H:%M"))

  do.call(rbind, rows)
}


# ============================================================================
# Analysis Result Sheets
# ============================================================================

#' Write one analysis result to a new worksheet
#'
#' crosstab() gets its table layout; every other result class writes the
#' tables of .xp_tables() (R/result-export.R) stacked vertically, each with
#' a bold title row and a styled header.
#' @noRd
.write_result_sheet <- function(wb, sheet, x) {
  sheet <- .sanitize_sheet_name(sheet)
  wb$add_worksheet(sheet)
  if (inherits(x, "crosstab")) {
    .write_crosstab_blocks(wb, sheet, x)
  } else {
    .write_table_blocks(wb, sheet, .xp_tables(x))
  }
  invisible(wb)
}

#' Stack titled tables on one worksheet
#' @noRd
.write_table_blocks <- function(wb, sheet, tables) {
  cur_row <- 1L
  widths <- numeric(0)
  for (k in seq_along(tables)) {
    tbl <- tables[[k]]
    .write_block_title(wb, sheet, cur_row, names(tables)[k])
    cur_row <- cur_row + 1L
    if (ncol(tbl) > 0L) {
      # Factors (group keys, categories) as their labels
      for (j in seq_along(tbl)) {
        if (is.factor(tbl[[j]])) tbl[[j]] <- as.character(tbl[[j]])
      }
      wb$add_data(sheet = sheet, x = tbl, dims = paste0("A", cur_row),
                  na.strings = "")
      .style_header_cells(wb, sheet, cur_row, ncol(tbl))
      w <- .format_result_cells(wb, sheet, cur_row + 1L, tbl)
      length(widths) <- max(length(widths), length(w))
      widths[seq_along(w)] <- pmax(widths[seq_along(w)], w, na.rm = TRUE)
      cur_row <- cur_row + nrow(tbl) + 1L
    }
    cur_row <- cur_row + 2L
  }
  if (length(widths) > 0) {
    wb$set_col_widths(sheet = sheet, cols = seq_along(widths), widths = widths)
  }
  invisible(wb)
}

#' Number formats and column widths of an exported result table
#'
#' The cells keep the exact values; Excel shows three decimals, whole
#' numbers without decimals, p-values below .001 as "<.001" and other values
#' that would show as 0.000 in scientific notation.
#'
#' @param wb Workbook
#' @param sheet Sheet name
#' @param first_row Row of the first data row
#' @param tbl The table
#' @return Column widths that fit the displayed text
#' @noRd
.format_result_cells <- function(wb, sheet, first_row, tbl) {
  vapply(seq_along(tbl), function(j) {
    v <- tbl[[j]]
    shown <- as.character(v)
    if (is.numeric(v) && nrow(tbl) > 0) {
      col <- openxlsx2::int2col(j)
      dims <- paste0(col, first_row, ":", col, first_row + nrow(tbl) - 1L)
      ok <- !is.na(v) & is.finite(v)
      if (grepl("^p$|^p_|_p$|^p\\.|p_value|^Sig", names(tbl)[j])) {
        wb$add_numfmt(sheet = sheet, dims = dims, numfmt = '[<0.001]"<.001";0.000')
        shown <- fmt_p(v, 3)
      } else if (all(v[ok] == round(v[ok]))) {
        wb$add_numfmt(sheet = sheet, dims = dims, numfmt = "0")
        shown <- fmt_int(v)
      } else {
        wb$add_numfmt(sheet = sheet, dims = dims, numfmt = "0.000")
        shown <- fmt_num(v, 3)
        for (i in which(ok & v != 0 & abs(v) < 0.0005)) {
          wb$add_numfmt(sheet = sheet, dims = paste0(col, first_row + i - 1L),
                        numfmt = "0.00E+00")
        }
      }
    }
    shown[is.na(shown)] <- ""
    min(60, max(nchar(c(names(tbl)[j], shown), type = "width"), 6) + 3)
  }, numeric(1))
}

#' Bold title row above a result table
#' @noRd
.write_block_title <- function(wb, sheet, row, text) {
  wb$add_data(sheet = sheet, x = text, dims = paste0("A", row),
              col_names = FALSE)
  wb$add_font(sheet = sheet, dims = paste0("A", row), bold = TRUE, size = 12)
}

#' Header styling for a table header in an arbitrary row
#' @noRd
.style_header_cells <- function(wb, sheet, row, ncol) {
  if (ncol == 0L) return(invisible(NULL))
  dims <- paste0("A", row, ":", openxlsx2::int2col(ncol), row)
  wb$add_font(sheet = sheet, dims = dims, bold = TRUE,
              color = openxlsx2::wb_color("FFFFFF"))
  wb$add_fill(sheet = sheet, dims = dims,
              color = openxlsx2::wb_color("3B3F51"))
}

#' One crosstab as an SPSS-layout data block
#'
#' Rows: every row category with its Count and the requested percentage
#' rows ("% within <row>", "% within <column>", "% of Total"), then the
#' Total block; columns: row category, statistic, column categories,
#' Total. Values stay numeric (percentages unrounded).
#' @noRd
.crosstab_xlsx_block <- function(ct) {
  lab <- function(lv, map) unname(.apply_labels(lv, map, max_width = Inf))
  row_lv <- lab(ct$row_levels, ct$row_label_map)
  col_lv <- lab(ct$col_levels, ct$col_label_map)
  nr <- length(row_lv)
  nc <- length(col_lv)
  total <- ct$total
  within_row <- paste("% within", ct$row_var)
  within_col <- paste("% within", ct$col_var)

  stat_rows <- function(count, row_pct, col_pct, total_pct) {
    out <- list(Count = count)
    if (!is.null(ct$row_pct)) out[[within_row]] <- row_pct
    if (!is.null(ct$col_pct)) out[[within_col]] <- col_pct
    if (!is.null(ct$total_pct)) out[["% of Total"]] <- total_pct
    out
  }
  cells <- function(m, i) if (is.null(m)) rep(NA_real_, nc) else unclass(m)[i, ]

  lines <- vector("list", nr + 1L)
  for (i in seq_len(nr)) {
    share <- ct$row_totals[i] / total * 100
    lines[[i]] <- list(label = row_lv[i], stats = stat_rows(
      count = c(cells(ct$table, i), ct$row_totals[i]),
      row_pct = c(cells(ct$row_pct, i), 100),
      col_pct = c(cells(ct$col_pct, i), share),
      total_pct = c(cells(ct$total_pct, i), share)))
  }
  # Total block as SPSS prints it: % within the row variable and % of
  # total are the column shares, % within the column variable is 100
  col_share <- ct$col_totals / total * 100
  lines[[nr + 1L]] <- list(label = "Total", stats = stat_rows(
    count = c(ct$col_totals, total),
    row_pct = c(col_share, 100),
    col_pct = rep(100, nc + 1L),
    total_pct = c(col_share, 100)))

  block <- do.call(rbind, lapply(lines, function(l) {
    m <- do.call(rbind, lapply(l$stats, function(v) unname(as.numeric(v))))
    out <- data.frame(first = c(l$label, rep("", nrow(m) - 1L)),
                      stat = names(l$stats), stringsAsFactors = FALSE)
    cbind(out, as.data.frame(m))
  }))
  names(block) <- c(ct$row_var, "", col_lv, "Total")
  rownames(block) <- NULL
  block
}

#' crosstab() in the SPSS layout: one block per (group) table
#' @noRd
.write_crosstab_blocks <- function(wb, sheet, x) {
  tables <- if (isTRUE(x$is_grouped)) x$results else list(x)
  cur_row <- 1L
  max_cols <- 1L
  for (ct in tables) {
    block <- .crosstab_xlsx_block(ct)
    last_col <- openxlsx2::int2col(ncol(block))

    title <- paste(ct$row_var, "*", ct$col_var, "Crosstabulation")
    if (!is.null(ct$group_info)) {
      title <- paste0(title, " (", .format_group_label(ct$group_info), ")")
    }
    .write_block_title(wb, sheet, cur_row, title)
    cur_row <- cur_row + 1L
    # Column variable above its categories, as in the SPSS header
    wb$add_data(sheet = sheet, x = ct$col_var, dims = paste0("C", cur_row),
                col_names = FALSE)
    wb$add_font(sheet = sheet, dims = paste0("C", cur_row), bold = TRUE)
    cur_row <- cur_row + 1L

    wb$add_data(sheet = sheet, x = block, dims = paste0("A", cur_row),
                na.strings = "")
    .style_header_cells(wb, sheet, cur_row, ncol(block))
    rows <- cur_row + seq_len(nrow(block))
    # Counts as integers, percentages with one decimal (SPSS display)
    for (k in seq_along(rows)) {
      wb$add_numfmt(sheet = sheet,
                    dims = paste0("C", rows[k], ":", last_col, rows[k]),
                    numfmt = if (block[[2]][k] == "Count") "0" else "0.0")
    }
    # Total block in bold
    total_first <- rows[which(block[[1]] == "Total")[1]]
    wb$add_font(sheet = sheet,
                dims = paste0("A", total_first, ":", last_col,
                              rows[length(rows)]),
                bold = TRUE)
    max_cols <- max(max_cols, ncol(block))
    cur_row <- rows[length(rows)] + 4L
  }
  wb$set_col_widths(sheet = sheet, cols = seq_len(max_cols), widths = "auto")
  invisible(wb)
}
