# Recode Variables Using String Syntax

`rec()` recodes values of a variable using an intuitive string syntax.
It consolidates recoding, reversing, dichotomizing, and missing value
handling in a single function — the R equivalent of SPSS's `RECODE`
command.

## Usage

``` r
rec(
  data,
  ...,
  rules,
  as_factor = FALSE,
  suffix = NULL,
  var_label = NULL,
  val_labels = NULL,
  as.factor = NULL,
  var.label = NULL,
  val.labels = NULL
)
```

## Arguments

- data:

  A data frame or numeric vector. When a data frame is passed, use `...`
  to select variables.

- ...:

  Variables to recode (tidyselect). Only used when `data` is a data
  frame.

- rules:

  A character string defining the recoding rules (see Details).

- as_factor:

  If `TRUE`, return the result as a factor. Default: `FALSE`.

- suffix:

  A character string appended to the column names for the recoded
  variables (e.g., `"_r"`). If `NULL` (default), the original columns
  are overwritten in-place.

- var_label:

  A new variable label. If `NULL`, the existing label is kept with
  `" (recoded)"` appended (once: recoding a recoded variable does not
  stack the suffix).

- val_labels:

  A named character vector of value labels for the new values (e.g.,
  `c("1" = "Low", "2" = "Medium", "3" = "High")`). If `NULL`, labels are
  taken from inline `[Label]` syntax in `rules` (if present). Explicit
  `val_labels` always override inline labels.

- as.factor, var.label, val.labels:

  Defunct dot-case argument names, removed in mariposa 0.6.9. Calling
  the function with any of them is an error; use the snake_case
  equivalents instead. (The formals are retained only so that the old
  names error clearly instead of being swallowed by `...`.)

## Value

If `data` is a vector, a recoded vector is returned. If `data` is a data
frame, the modified data frame is returned (invisibly). A recoded
variable is `haven_labelled` whenever it carries value labels or the
missing-value types of an imported variable, so the labels survive
[`write_spss()`](https://YannickDiehl.github.io/mariposa/reference/write_spss.md)
and
[`write_stata()`](https://YannickDiehl.github.io/mariposa/reference/write_stata.md).
With `as_factor = TRUE` the factor levels are ordered by code and named
by the result's value labels (unlabelled values keep their code as level
name).

## Details

### Recoding Syntax

Rules are specified as a semicolon-separated string of `"old=new"`
pairs:

|  |  |  |
|----|----|----|
| **Syntax** | **Meaning** | **Example** |
| `"old=new"` | Single value | `"1=0; 2=1"` |
| `"lo:hi=new"` | Range of values | `"1:3=1; 4:6=2"` |
| `"a,b=new"` | List of values/ranges | `"1,2=1; 3,4:5=2"` |
| `"old=new [Label]"` | Inline value label | `"1:2=1 [Low]; 3:5=2 [High]"` |
| `"else=new"` | Catch-all for unmatched | `"1=1; else=NA"` |
| `"copy"` | Keep original value | `"1:3=copy; else=NA"` |
| `"min"/"max"` | Dynamic boundaries | `"min:3=1; 4:max=2"` |
| `"rev"` | Reverse scale | `"rev"` |
| `"rev(lo, hi)"` | Reverse a lo-hi scale | `"rev(1, 5)"` |
| `"dicho"` | Median split | `"dicho"` |
| `"dicho(x)"` | Fixed cut-point | `"dicho(3)"` |
| `"mean"` | Mean split | `"mean"` |
| `"quart"` | Quartile split (4 groups) | `"quart"` |
| `"NA=new"` | Replace NA | `"NA=0; else=copy"` |
| `"val=NA"` | Set values to NA | `"-9=NA; -8=NA"` |

Rules are evaluated in order — the first matching rule wins. Keywords
(`else`, `copy`, `NA`, `min`, `max`, `rev`, `dicho`, `mean`, `quart`)
are case-insensitive. A range must be written low to high (`"1:5"`, not
`"5:1"`). Inline labels may contain semicolons (`"1:2=1 [low; poor]"`).

Valid values that match no rule become `NA`, with a warning listing
them: add `"else=copy"` to keep them (what SPSS's in-place `RECODE`
does) or `"else=NA"` to confirm.

### Missing Values of Imported Data

Missing values keep their type (the tagged NAs of
[`read_spss()`](https://YannickDiehl.github.io/mariposa/reference/read_spss.md),
e.g. "no answer" vs. "not applicable") unless an `"NA=..."` or
`"else=..."` rule recodes them, like SPSS's `RECODE` keeps user-missing
codes.
[`na_frequencies()`](https://YannickDiehl.github.io/mariposa/reference/na_frequencies.md),
[`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md)
and
[`write_spss()`](https://YannickDiehl.github.io/mariposa/reference/write_spss.md)
therefore still see them on the result. A `haven_labelled_spss` vector
(from `haven::read_sav(user_na = TRUE)`) is first converted to this
tagged-NA form, so its user-missing codes are neither reversed nor
recoded as valid values.

### Text Variables

`rec()` recodes numbers. Numbers stored as text (`"1"`, `"2"`) are
recoded as numbers; text that is not a number is an error, so a column
is never overwritten with `NA`. Turn text categories into numeric codes
first, for example with
[`to_labelled()`](https://YannickDiehl.github.io/mariposa/reference/to_labelled.md),
which keeps the text as value labels.

### Decimal Values

Both single values and ranges accept decimals (e.g. `"3.6=2"` or
`"2.5:3.5=1"`). Single-value matching compares values as strings
(rounded to 15 significant digits), so decimal codes match reliably even
when stored with floating-point representation error.

### Inline Value Labels

You can attach value labels directly in the rules string using square
brackets after the new value:

`"1:2=1 [Low]; 3=2 [Medium]; 4:5=3 [High]"`

This is equivalent to specifying
`val_labels = c("1" = "Low", "2" = "Medium", "3" = "High")` but more
compact and self-documenting. If both inline labels and `val_labels` are
provided, `val_labels` takes precedence.

### Special Modes

`"rev"` reverses the scale by computing `hi + lo - x`. The scale range
`lo`-`hi` is taken from the value labels of the valid codes (together
with the observed values), so an item answered only with 2-5 on a
labelled 1-5 scale becomes 4-1, not 5-2. Without value labels the
observed minimum and maximum are used and a message says so; set the
range explicitly with `"rev(lo, hi)"`, e.g. `rules = "rev(1, 5)"`. Value
labels are mirrored accordingly; missing values keep their type.

`"dicho"` dichotomizes at the median: values \\\le\\ median become 0,
values \\\>\\ median become 1.

`"dicho(x)"` dichotomizes at a fixed cut-point `x`: values \\\le x\\
become 0, values \\\> x\\ become 1.

`"mean"` dichotomizes at the arithmetic mean: values \\\le\\ mean become
0, values \\\>\\ mean become 1.

`"quart"` splits into four quartile groups using
[`quantile()`](https://rdrr.io/r/stats/quantile.html): values \\\le\\ Q1
become 1, Q1–Q2 become 2, Q2–Q3 become 3, and \\\>\\ Q3 become 4.
Quartile boundaries are computed unweighted.

## See also

[`to_dummy()`](https://YannickDiehl.github.io/mariposa/reference/to_dummy.md)
for creating dummy variables,
[`set_na()`](https://YannickDiehl.github.io/mariposa/reference/set_na.md)
for declaring missing values,
[`to_label()`](https://YannickDiehl.github.io/mariposa/reference/to_label.md)
for converting to factor labels

Other recode:
[`to_dummy()`](https://YannickDiehl.github.io/mariposa/reference/to_dummy.md)

## Examples

``` r
library(dplyr)
data(survey_data)

# Collapse a 5-point scale to 3 categories (inline labels)
data <- rec(survey_data, trust_government,
            rules = "1:2=1 [Low]; 3=2 [Medium]; 4:5=3 [High]")

# Reverse a scale (with suffix to keep original)
data <- rec(survey_data, trust_government, trust_media,
            rules = "rev(1, 5)", suffix = "_r")

# Dichotomize at the median
data <- rec(survey_data, age, rules = "dicho", suffix = "_d")

# Set missing value codes to NA
data <- rec(survey_data, starts_with("trust"),
            rules = "-9=NA; -8=NA; else=copy")

# Replace NA with 0
data <- rec(survey_data, trust_government,
            rules = "NA=0; else=copy")

# Quartile split
data <- rec(survey_data, age, rules = "quart", suffix = "_q")

# Use inside mutate()
survey_data <- survey_data %>%
  mutate(
    trust_gov_3 = rec(trust_government,
                      rules = "1:2=1 [Low]; 3=2 [Medium]; 4:5=3 [High]"),
    age_q = rec(age, rules = "quart")
  )
```
