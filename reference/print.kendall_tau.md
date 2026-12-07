# Print Kendall's tau results (compact)

Compact print method for objects of class `"kendall_tau"`. Shows tau
coefficient, p-value, and sample size per pair.

For the full detailed output including matrices, use
[`summary()`](https://rdrr.io/r/base/summary.html).

## Usage

``` r
# S3 method for class 'kendall_tau'
print(x, digits = 3, ...)
```

## Arguments

- x:

  An object of class `"kendall_tau"` returned by
  [`kendall_tau`](https://YannickDiehl.github.io/mariposa/reference/kendall_tau.md).

- digits:

  Number of decimal places to display. Default is `3`.

- ...:

  Additional arguments (not used).

## Value

Invisibly returns the input object `x`.

## Examples

``` r
result <- kendall_tau(survey_data[1:300, ], age, life_satisfaction)
result              # compact one-line overview
#> Kendall's Tau: age x life_satisfaction
#>   tau = -0.011, p = 0.806, N = 287
#> Use summary() for detailed output.
summary(result)     # full correlation matrices
#> 
#> Kendall's Tau-b Correlation
#> ---------------------------
#> 
#> - Variables: age, life_satisfaction
#> - Missing data handling: pairwise deletion
#> - Alternative hypothesis: two.sided
#> 
#>   Kendall's tau-b: tau-b = -0.011
#>   p-value (2-tailed): p = 0.806
#>   N = 287
#>   z-score: -0.245
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```
