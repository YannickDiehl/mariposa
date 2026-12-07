# Effect Sizes for Contingency Tables

How strong is the relationship between two categorical variables?

- `phi()`: sqrt(chi-squared / N). In a 2x2 table signed like SPSS's Phi,
  negative when the first row goes with the second column; bounded by 1
  only in 2x2 tables.

- `cramers_v()`: normalized to 0-1 for any table size.

- `goodman_gamma()`: for two ordinal variables, from -1 to +1.

As in SPSS, Phi and Cramer's V are computed for any table size. For the
full test output (chi-square statistic, frequencies, all effect sizes),
use
[`chi_square`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md).

## Usage

``` r
phi(data, ..., weights = NULL)

cramers_v(data, ..., weights = NULL)

goodman_gamma(data, ..., weights = NULL)

# S3 method for class 'chi_effect_size'
print(x, digits = 3, ...)

# S3 method for class 'chi_effect_size'
summary(object, digits = 3, ...)
```

## Arguments

- data:

  Your survey data (a data frame or tibble)

- ...:

  Exactly two categorical variables, as in
  [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)
  (not used by [`print()`](https://rdrr.io/r/base/print.html) and
  [`summary()`](https://rdrr.io/r/base/summary.html))

- weights:

  Optional survey weights. Give a column name (unquoted or as a string),
  an expression such as `sampling_weight * 2`, or a numeric vector with
  one weight per row.

- x, object:

  An effect size returned by `phi()`, `cramers_v()` or `goodman_gamma()`

- digits:

  Number of decimal places to display (Default: 3)

## Value

The effect size as a number (one named element per group for grouped
data). It prints with its p-value and N,
[`summary()`](https://rdrr.io/r/base/summary.html) shows the details,
and in calculations it is a plain number.

## Details

### Understanding the Results

The absolute value is labelled as negligible (below 0.1), small (below
0.3), medium (below 0.5) or large. Phi gets a label in 2x2 tables only.

The p-value of Phi and Cramer's V is that of the Pearson chi-squared
test; a warning appears when expected counts below 5 make it unreliable.
Gamma has its own test, reported by SPSS as "Approximate Significance".

## See also

[`chi_square`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)

## Examples

``` r
data(survey_data)
phi(survey_data, gender, region)
#> Phi: gender x region
#>   phi = 0.013 (negligible), p = 0.519, N = 2500
#> Use summary() for detailed output.
cramers_v(survey_data, education, region)
#> Cramer's V: education x region
#>   V = 0.020 (negligible), p = 0.810, N = 2500
#> Use summary() for detailed output.

result <- goodman_gamma(survey_data, education, life_satisfaction)
result              # value, p-value and N
#> Goodman-Kruskal Gamma: education x life_satisfaction
#>   gamma = 0.292 (small), p < 0.001 ***, N = 2421
#> Use summary() for detailed output.
summary(result)     # detailed output
#> 
#> Goodman-Kruskal Gamma
#> ---------------------
#> 
#> - Variables: education x life_satisfaction
#> - Significance: asymptotic test of Gamma
#> 
#> --------------------------------------------------
#> Measure  Value  p value          N  Interpretation
#> --------------------------------------------------
#> Gamma    0.292    <.001  ***  2421           Small
#> --------------------------------------------------
#> Table size: 4 x 5
#> 
#> Interpretation (absolute value): below 0.1 negligible, below 0.3 small,
#> below 0.5 medium, from 0.5 large.
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
round(result, 2)    # a plain number in calculations
#> [1] 0.29
```
