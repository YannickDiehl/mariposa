# Export Data to Excel with Label Support

Writes data to an Excel (`.xlsx`) file with support for variable labels,
value labels, and tagged NA metadata. When exporting labelled survey
data, a "Labels" reference sheet is automatically included so that
reviewers can look up what each numeric code means – even without R
access.

Four input types are supported:

1.  **Data frame**: Exports the data plus a "Labels" reference sheet
    with variable labels, value labels, and missing value codes.

2.  **Codebook object**: Exports the codebook as it appears in the HTML
    viewer – with values, value labels, and frequencies stacked inside
    each cell, tagged NAs separated by a line, and an overview sheet
    with dataset metadata.

3.  **Analysis results**:
    [`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md)
    and
    [`crosstab()`](https://YannickDiehl.github.io/mariposa/reference/crosstab.md)
    tables in their printed layout; every other result (e.g.
    [`describe()`](https://YannickDiehl.github.io/mariposa/reference/describe.md),
    [`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md),
    [`oneway_anova()`](https://YannickDiehl.github.io/mariposa/reference/oneway_anova.md),
    [`reliability()`](https://YannickDiehl.github.io/mariposa/reference/reliability.md),
    [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md))
    as its result tables.

4.  **Named list**: Each list element becomes a separate sheet. Elements
    can be data frames,
    [`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
    results, or any analysis result – types can be mixed freely. For
    data frame elements, a combined "Labels" sheet is appended.

## Usage

``` r
write_xlsx(x, file, ...)

# S3 method for class 'frequency'
write_xlsx(x, file, overwrite = TRUE, ...)

# Default S3 method
write_xlsx(x, file, overwrite = TRUE, ...)
```

## Arguments

- x:

  Object to export: a data frame, a
  [`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
  result, an analysis result, or a named list of these.

- file:

  Path to the output `.xlsx` file. Must end in `.xlsx`.

- ...:

  Additional arguments passed to methods:

  `labels`

  :   (data.frame and list methods) Include a "Labels" reference sheet?
      Default: `TRUE`

  `frequencies`

  :   (codebook method) Include per-variable frequency sheets? Default:
      `FALSE`

- overwrite:

  Overwrite existing file? Default: `TRUE`.

## Value

Invisibly returns the file path.

## Details

### Data Frame Export

The "Labels" sheet provides a complete lookup table for all variable and
value labels in your data, structured in long format. The "Type" column
distinguishes between regular value labels ("valid") and tagged missing
value labels ("missing"), making it easy to filter in Excel.

Data values are written as their underlying numeric or character codes
(not as label text), preserving the original coding scheme.

Date-times are written as the clock time they show in their own time
zone (Excel has no time zones);
[`read_xlsx()`](https://YannickDiehl.github.io/mariposa/reference/read_xlsx.md)
returns that clock time in UTC. Excel cannot store dates before 1 March
1900 correctly, so a date column with such dates is written as text
(`YYYY-MM-DD`) with a warning;
[`read_xlsx()`](https://YannickDiehl.github.io/mariposa/reference/read_xlsx.md)
turns it back into dates.

### Codebook Export

The codebook export reproduces the HTML codebook layout: each variable
occupies one row, with values, value labels, and frequencies stacked
within their cells using line breaks. Tagged NAs are shown below a
separator line, matching the visual style of
[`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
in the RStudio Viewer.

### When to Use This

Use `write_xlsx()` when you:

- Need to share survey data with non-R users who need label context

- Want to export a codebook for manual review or documentation

- Need to combine multiple tables (data, codebook, frequencies) in one
  Excel file

- Want to hand analysis results (descriptives, crosstabs, test results)
  to colleagues as Excel tables

## Methods (by class)

- `write_xlsx(frequency)`: Export frequency tables to Excel

  Exports one or more frequency tables to a single Excel sheet,
  mirroring the console print output. Each variable gets a header row,
  stats summary, column headers, data rows, and total rows. Multiple
  variables are separated by 3 blank rows.

- `write_xlsx(default)`: Export any other mariposa analysis result (e.g.
  [`describe()`](https://YannickDiehl.github.io/mariposa/reference/describe.md),
  [`crosstab()`](https://YannickDiehl.github.io/mariposa/reference/crosstab.md),
  [`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md),
  [`reliability()`](https://YannickDiehl.github.io/mariposa/reference/reliability.md),
  [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md))
  to one sheet.
  [`crosstab()`](https://YannickDiehl.github.io/mariposa/reference/crosstab.md)
  results are written in the SPSS table layout (counts and the requested
  percentages per row category, with totals); all other results as the
  table
  [as.data.frame()](https://YannickDiehl.github.io/mariposa/reference/as.data.frame.mariposa.md)
  returns, followed by the secondary tables SPSS shows next to it (group
  descriptives, mean ranks, item statistics, model summary, ...).
  Grouped results keep the grouping variables as leading columns
  (crosstabs get one block per group).

## See also

[`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
for generating codebook objects,
[`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md)
for frequency tables,
[as.data.frame()](https://YannickDiehl.github.io/mariposa/reference/as.data.frame.mariposa.md)
for analysis results as data frames,
[`read_spss()`](https://YannickDiehl.github.io/mariposa/reference/read_spss.md),
[`read_por()`](https://YannickDiehl.github.io/mariposa/reference/read_por.md),
[`read_stata()`](https://YannickDiehl.github.io/mariposa/reference/read_stata.md),
[`read_sas()`](https://YannickDiehl.github.io/mariposa/reference/read_sas.md),
[`read_xpt()`](https://YannickDiehl.github.io/mariposa/reference/read_xpt.md),
[`read_xlsx()`](https://YannickDiehl.github.io/mariposa/reference/read_xlsx.md)
for importing labelled data

Other data-export:
[`write_spss()`](https://YannickDiehl.github.io/mariposa/reference/write_spss.md),
[`write_stata()`](https://YannickDiehl.github.io/mariposa/reference/write_stata.md),
[`write_xpt()`](https://YannickDiehl.github.io/mariposa/reference/write_xpt.md)

## Examples

``` r
# \donttest{
if (requireNamespace("openxlsx2", quietly = TRUE)) {
  # Export data with automatic label reference sheet
  tmp <- tempfile(fileext = ".xlsx")
  write_xlsx(survey_data, tmp)

  # Export a codebook (reproduces HTML layout in Excel)
  tmp_cb <- tempfile(fileext = ".xlsx")
  codebook(survey_data) |> write_xlsx(tmp_cb)

  # Export frequency tables
  tmp_freq <- tempfile(fileext = ".xlsx")
  frequency(survey_data, gender) |> write_xlsx(tmp_freq)

  # Multi-sheet export (mixed types: data frames, frequencies, codebooks)
  tmp_multi <- tempfile(fileext = ".xlsx")
  write_xlsx(
    list(
      "Frequencies" = frequency(survey_data, gender, life_satisfaction),
      "Codebook"    = codebook(survey_data),
      "Data"        = survey_data
    ),
    tmp_multi
  )

  unlink(c(tmp, tmp_cb, tmp_freq, tmp_multi))
}
# }

# \donttest{
if (requireNamespace("openxlsx2", quietly = TRUE)) {
  # Single variable
  tmp <- tempfile(fileext = ".xlsx")
  frequency(survey_data, gender) |> write_xlsx(tmp)

  # Multiple variables on one sheet
  tmp2 <- tempfile(fileext = ".xlsx")
  frequency(survey_data, gender, life_satisfaction, region) |>
    write_xlsx(tmp2)

  unlink(c(tmp, tmp2))
}
# }

if (requireNamespace("openxlsx2", quietly = TRUE)) {
  # Analysis results: one sheet each, or several in one workbook
  tmp_res <- tempfile(fileext = ".xlsx")
  t_test(survey_data, age, income, group = gender) |> write_xlsx(tmp_res)

  tmp_list <- tempfile(fileext = ".xlsx")
  write_xlsx(
    list(
      "Descriptives" = describe(survey_data, age, income),
      "Crosstab"     = crosstab(survey_data, gender, region),
      "ANOVA"        = oneway_anova(survey_data, age, group = education)
    ),
    tmp_list
  )

  unlink(c(tmp_res, tmp_list))
}
```
