# Declare Values as Missing

Replaces specific numeric values with `NA` (or tagged NAs) across one or
more variables. This is essential for data cleaning workflows where
missing value codes (e.g., -9, -8, 99) are stored as regular values and
need to be declared as missing after import.

## Usage

``` r
set_na(data, ..., tag = TRUE, verbose = FALSE)
```

## Arguments

- data:

  A data frame, tibble, or a single vector.

- ...:

  Values to set as missing. Can be:

  - **Unnamed numeric values**: Applied to all numeric columns (e.g.,
    `set_na(data, -9, -8)`)

  - **Named pairs**: Applied to specific variables (e.g.,
    `set_na(data, income = c(-9, -8), age = -1)`)

  Name a code to choose its tag, e.g.
  `set_na(data, income = c(a = -9, z = -8))`; see "Choosing the Tags".
  Factors are left unchanged (with a warning when named explicitly):
  `set_na()` works on numeric codes.

- tag:

  If `TRUE` (default), uses tagged NAs to preserve distinct missing
  types. The resulting tagged NAs integrate with
  [`na_frequencies()`](https://YannickDiehl.github.io/mariposa/reference/na_frequencies.md),
  [`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md),
  and
  [`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md).
  If `FALSE`, replaces with regular `NA`.

- verbose:

  If `TRUE`, prints a summary of conversions.

## Value

The modified data (invisibly for data frames, visibly for vectors).

## Details

### Tagged vs. Regular NA

When `tag = TRUE` (default), each missing value code gets a unique tag
character, so you can distinguish between "No answer" (-9) and "Not
applicable" (-8) in downstream analysis. This is the same system used by
[`read_spss()`](https://YannickDiehl.github.io/mariposa/reference/read_spss.md)
with `tag_na = TRUE`.

When `tag = FALSE`, all specified values become regular `NA` and the
distinction between different missing types is lost.

### Choosing the Tags

By default the codes of a variable get the tags `a`, `b`, `c`, ... in
ascending order. If a missing type should have the same tag in every
variable or survey, name each code with its tag:

    wave1 <- set_na(wave1, trust = c(a = 97, b = 98, z = 99))
    wave2 <- set_na(wave2, trust = c(a = -9, b = -8))

After `bind_rows(wave1, wave2)`, `NA(a)` then stands for the same type
in both waves. Codes without a name get one of the remaining tags. A
code that already has a tag, for example from
[`read_spss()`](https://YannickDiehl.github.io/mariposa/reference/read_spss.md),
gets the new one. A tag that the variable uses without a code, for
example after
[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html) of
waves with different codes, takes the code it is given:
`set_na(both, trust = c(a = 97))` gives every `NA(a)` the code 97 for
[`untag_na()`](https://YannickDiehl.github.io/mariposa/reference/untag_na.md)
and the export.

[`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
takes the labels of missing types from the first data frame. If a type
is labelled only in a later one, add its label afterwards with
`val_labels(.add = TRUE)`.

Tags are single characters: the letters a to z (also the only ones that
Stata and SAS files can store) or the digits 0 to 9, without distinction
of upper and lower case. Within a variable each code needs its own tag.
SPSS and Excel files store the codes but not the tags, so choose the
tags again after reading such a file.

### Interaction with Existing Labels

If a value being set to missing has an existing value label, that label
is preserved as a tagged NA label (when `tag = TRUE`), making it visible
in
[`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md)
and
[`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
output.

### Interaction with Existing Missing Types

Missing types that a variable already has, for example from an earlier
`set_na()` call or from a Stata file, are kept. Additional codes get
tags that the variable does not use yet, so the types stay distinct. A
code that was declared missing before keeps its tag unless you choose
another one.

## See also

[`na_frequencies()`](https://YannickDiehl.github.io/mariposa/reference/na_frequencies.md)
for inspecting missing types,
[`strip_tags()`](https://YannickDiehl.github.io/mariposa/reference/strip_tags.md)
for converting tagged NAs to regular NA,
[`untag_na()`](https://YannickDiehl.github.io/mariposa/reference/untag_na.md)
for recovering original codes

Other labels:
[`copy_labels()`](https://YannickDiehl.github.io/mariposa/reference/copy_labels.md),
[`drop_labels()`](https://YannickDiehl.github.io/mariposa/reference/drop_labels.md),
[`find_var()`](https://YannickDiehl.github.io/mariposa/reference/find_var.md),
[`to_character()`](https://YannickDiehl.github.io/mariposa/reference/to_character.md),
[`to_label()`](https://YannickDiehl.github.io/mariposa/reference/to_label.md),
[`to_labelled()`](https://YannickDiehl.github.io/mariposa/reference/to_labelled.md),
[`to_numeric()`](https://YannickDiehl.github.io/mariposa/reference/to_numeric.md),
[`unlabel()`](https://YannickDiehl.github.io/mariposa/reference/unlabel.md),
[`val_labels()`](https://YannickDiehl.github.io/mariposa/reference/val_labels.md),
[`var_label()`](https://YannickDiehl.github.io/mariposa/reference/var_label.md)

## Examples

``` r
# Use regular NA instead of tagged NA (no packages required)
data <- set_na(survey_data, -9, -8, tag = FALSE)

# Tagged NAs preserve the distinction between missing types
# (requires the haven package)
if (requireNamespace("haven", quietly = TRUE)) {
  # Set -9 and -8 as missing across all numeric variables
  data <- set_na(survey_data, -9, -8)

  # Set missing for specific variables only
  data <- set_na(survey_data,
    income = c(-9, -8, -42),
    life_satisfaction = c(-9, -11)
  )

  # Check the result
  na_frequencies(data$income)

  # Choose the tags: 97 becomes NA(a), 99 becomes NA(z)
  x <- set_na(c(1, 2, 97, 99), c(a = 97, z = 99))
  na_frequencies(x)
}
#>   code label n prc tag
#> 1   97  <NA> 1  25   a
#> 2   99  <NA> 1  25   z
```
