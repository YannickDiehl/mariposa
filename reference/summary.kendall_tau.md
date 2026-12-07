# Summary method for Kendall's tau correlation results

Creates a summary object that produces detailed output when printed,
including tau matrices, p-value matrices, and sample size matrices.

## Usage

``` r
# S3 method for class 'kendall_tau'
summary(
  object,
  correlation_matrix = TRUE,
  pvalue_matrix = TRUE,
  n_matrix = TRUE,
  digits = 3,
  ...
)
```

## Arguments

- object:

  A `kendall_tau` result object.

- correlation_matrix:

  Logical. Show the tau coefficient matrix? (Default: TRUE)

- pvalue_matrix:

  Logical. Show the p-value matrix? (Default: TRUE)

- n_matrix:

  Logical. Show the sample size matrix? (Default: TRUE)

- digits:

  Number of decimal places for formatting (Default: 3).

- ...:

  Additional arguments (not used).

## Value

A `summary.kendall_tau` object.

## See also

[`kendall_tau`](https://YannickDiehl.github.io/mariposa/reference/kendall_tau.md)
for the main analysis function.

## Examples

``` r
result <- kendall_tau(survey_data[1:300, ], trust_government, trust_media)
summary(result)
#> 
#> Kendall's Tau-b Correlation
#> ---------------------------
#> 
#> - Variables: trust_government, trust_media
#> - Missing data handling: pairwise deletion
#> - Alternative hypothesis: two.sided
#> 
#>   Kendall's tau-b: tau-b = 0.083
#>   p-value (2-tailed): p = 0.098
#>   N = 270
#>   z-score: 1.655
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
summary(result, pvalue_matrix = FALSE)
#> 
#> Kendall's Tau-b Correlation
#> ---------------------------
#> 
#> - Variables: trust_government, trust_media
#> - Missing data handling: pairwise deletion
#> - Alternative hypothesis: two.sided
#> 
#>   Kendall's tau-b: tau-b = 0.083
#>   N = 270
#>   z-score: 1.655
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```
