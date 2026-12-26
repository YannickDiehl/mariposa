# Print summary of multiple response results (detailed output)

Displays the detailed SPSS-style MULT RESPONSE tables for a
[`multiple_response`](https://YannickDiehl.github.io/mariposa/reference/multiple_response.md)
result, per group for grouped data.

## Usage

``` r
# S3 method for class 'summary.multiple_response'
print(x, ...)
```

## Arguments

- x:

  A `summary.multiple_response` object created by
  [`summary.multiple_response`](https://YannickDiehl.github.io/mariposa/reference/summary.multiple_response.md).

- ...:

  Additional arguments (not used).

## Value

Invisibly returns the input object `x`.

## See also

[`multiple_response`](https://YannickDiehl.github.io/mariposa/reference/multiple_response.md)
for the main analysis,
[`summary.multiple_response`](https://YannickDiehl.github.io/mariposa/reference/summary.multiple_response.md)
for summary options.

## Examples

``` r
d <- survey_data
d$gov <- as.integer(d$trust_government >= 4)
d$media <- as.integer(d$trust_media >= 4)
summary(multiple_response(d, gov, media, by = gender))
#> 
#> Multiple Response Results
#> -------------------------
#> - Set: gov, media
#> - Counted value: 1
#> - By: gender
#> 
#> Frequencies
#>   --------------------------------------------
#>   Option  Responses n  Responses %  % of Cases
#>   --------------------------------------------
#>   gov             583         55.4        61.1
#>   media           470         44.6        49.3
#>   --------------------------------------------
#>   Total          1053        100.0       110.4
#>   --------------------------------------------
#>   Valid cases: 954 | Missing: 1546 | Total responses: 1053
#>   Valid cases have at least one mention; % of Cases can sum above 100%.
#> 
#> Crosstab: set BY gender (% of cases per column)
#>   ----------------------------------------------------
#>   Option                Male       Female        Total
#>   ----------------------------------------------------
#>   gov            280 (63.1%)  303 (59.4%)  583 (61.1%)
#>   media          213 (48.0%)  257 (50.4%)  470 (49.3%)
#>   ----------------------------------------------------
#>   Total (cases)          444          510          954
#>   ----------------------------------------------------
#>   Percentages and totals are based on cases (respondents).
```
