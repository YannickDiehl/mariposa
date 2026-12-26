# Kendall's Tau Correlation Analysis

Calculates Kendall's tau-b rank correlation coefficients between
variables with support for weighted correlations, grouped data, and
multiple variable pairs. Provides significance testing and
SPSS-compatible output formatting.

The function computes tau-b, which is adjusted for ties and is
particularly suitable for ordinal data or when the assumptions of
Pearson correlation are not met.

## Usage

``` r
kendall_tau(
  data,
  ...,
  weights = NULL,
  alternative = c("two.sided", "less", "greater"),
  use = c("pairwise", "listwise"),
  na.rm = NULL
)
```

## Arguments

- data:

  Your survey data (a data frame or tibble)

- ...:

  The variables you want to correlate. List two for a single correlation
  or more for a correlation matrix. You can use helpers like
  `starts_with("trust")`. Numeric variables or ordered factors (ranked
  by their level order).

- weights:

  Optional survey weights, rounded to whole numbers as in SPSS (see
  "Weighted analyses"). Give a column name (unquoted or as a string), an
  expression such as `sampling_weight * 2`, or a numeric vector with one
  weight per row.

- alternative:

  Direction of the test:

  - `"two.sided"` (default): Two-tailed test

  - `"less"`: One-tailed test (negative correlation)

  - `"greater"`: One-tailed test (positive correlation)

- use:

  How to handle missing values:

  - `"pairwise"` (default): Pairwise deletion - each correlation uses
    all available cases

  - `"listwise"`: Listwise deletion - only complete cases across all
    variables

- na.rm:

  Accepted as `TRUE` for consistency with the other functions: missing
  values are always excluded, as `use` says. `FALSE` is an error.

## Value

Correlation results showing rank-based relationships between variables,
including the tau-b coefficient, p-value, z-score, and sample size for
each pair. For multiple variables, correlation, significance, and sample
size matrices are also provided. Use
[`summary()`](https://rdrr.io/r/base/summary.html) for the full
SPSS-style output with toggleable sections.

## Details

### Understanding the Results

Kendall's tau measures how often pairs of observations are in the same
order (concordant) versus different order (discordant). It is
particularly useful for ordinal data, data with outliers, small sample
sizes, and non-linear but monotonic relationships.

The tau value ranges from -1 to +1:

- **Strong positive** (0.5 to 1.0): High values of one variable tend to
  go with high values of the other

- **Moderate positive** (0.3 to 0.5): Some tendency for values to
  increase together

- **Weak positive** (0 to 0.3): Slight tendency for values to increase
  together

- **No correlation** (near 0): No relationship between the variables

- **Negative values**: As one variable increases, the other tends to
  decrease

The output also provides:

- **p-value**: Probability of seeing this correlation by chance (smaller
  = stronger evidence)

- **n**: Number of observations used

- **significance stars**: Quick visual indicator of statistical
  significance

### When to Use This

Choose Kendall's tau when:

- Your data is ordinal (ranked categories)

- You have a small sample size (\< 30 observations)

- Your data has outliers that might affect Pearson correlation

- You want a more conservative measure than Spearman's rho

### Weighted analyses

As SPSS `NONPAR CORR` does, `kendall_tau()` rounds each case weight to a
whole number and counts the case that many times. A weight that rounds
to 0 removes the case. Design weights close to 1 often all round to 1;
the result then equals the unweighted correlation, and a warning and the
output say so.

## References

Kendall, M. G. (1938). A new measure of rank correlation. *Biometrika*,
30(1/2), 81–93.

Kendall, M. G. (1945). The treatment of ties in ranking problems.
*Biometrika*, 33(3), 239–251.

Agresti, A. (2010). *Analysis of Ordinal Categorical Data* (2nd ed.).
John Wiley & Sons.

## See also

[`cor`](https://rdrr.io/r/stats/cor.html) with `method = "kendall"` for
the base R implementation.

[`spearman_rho`](https://YannickDiehl.github.io/mariposa/reference/spearman_rho.md)
for Spearman's rank correlation.

[`pearson_cor`](https://YannickDiehl.github.io/mariposa/reference/pearson_cor.md)
for Pearson correlation analysis.

[`summary.kendall_tau`](https://YannickDiehl.github.io/mariposa/reference/summary.kendall_tau.md)
for detailed output with toggleable sections.

Other correlation:
[`partial_cor()`](https://YannickDiehl.github.io/mariposa/reference/partial_cor.md),
[`pearson_cor()`](https://YannickDiehl.github.io/mariposa/reference/pearson_cor.md),
[`spearman_rho()`](https://YannickDiehl.github.io/mariposa/reference/spearman_rho.md)

## Examples

``` r
# Load required packages and data
library(dplyr)
data(survey_data)

# Kendall's tau is O(n^2); the examples run on a subset for speed.
# On your own data, simply drop the subsetting.
mini_survey <- survey_data[1:300, ]

# Basic correlation between two variables
mini_survey %>%
  kendall_tau(life_satisfaction, political_orientation)
#> Kendall's Tau: life_satisfaction x political_orientation
#>   tau = -0.028, p = 0.582, N = 260
#> Use summary() for detailed output.

# Correlation matrix for multiple variables
mini_survey %>%
  kendall_tau(life_satisfaction, political_orientation, trust_media)
#> Kendall's Tau: 3 variables
#>   life_satisfaction x political_orientation: tau = -0.028, p = 0.582
#>   life_satisfaction x trust_media:           tau = 0.026, p = 0.608
#>   political_orientation x trust_media:       tau = -0.037, p = 0.471
#>   0/3 pairs significant (p < .05), N = 257-274
#> Use summary() for detailed output.

# Weights: here the number of respondents per combination of answers
survey_data %>%
  count(life_satisfaction, trust_media) %>%
  kendall_tau(life_satisfaction, trust_media, weights = n)
#> Kendall's Tau: life_satisfaction x trust_media [Weighted]
#>   tau = 0.023, p = 0.176, N = 2291
#> Use summary() for detailed output.

# Listwise deletion for missing data
mini_survey %>%
  kendall_tau(age, income, use = "listwise")
#> Kendall's Tau: age x income
#>   tau = -0.038, p = 0.370, N = 267
#> Use summary() for detailed output.

# One-tailed test
mini_survey %>%
  kendall_tau(age, income, alternative = "greater")
#> Kendall's Tau: age x income [one-sided: greater]
#>   tau = -0.038, p = 0.815, N = 267
#> Use summary() for detailed output.

# \donttest{
# Grouped correlations
mini_survey %>%
  group_by(region) %>%
  kendall_tau(age, income, life_satisfaction)
#> [region = East]
#> Kendall's Tau: 3 variables
#>   age x income:               tau = 0.102, p = 0.265
#>   age x life_satisfaction:    tau = 0.061, p = 0.532
#>   income x life_satisfaction: tau = 0.315, p = 0.002 **
#>   1/3 pairs significant (p < .05), N = 56-61
#> [region = West]
#> Kendall's Tau: 3 variables
#>   age x income:               tau = -0.068, p = 0.149
#>   age x life_satisfaction:    tau = -0.034, p = 0.491
#>   income x life_satisfaction: tau = 0.361, p < 0.001 ***
#>   1/3 pairs significant (p < .05), N = 199-226
#> Use summary() for detailed output.

# Using tidyselect helpers for ordinal variables
mini_survey %>%
  kendall_tau(starts_with("trust"))
#> Kendall's Tau: 3 variables
#>   trust_government x trust_media:   tau = 0.083, p = 0.098
#>   trust_government x trust_science: tau = -0.029, p = 0.576
#>   trust_media x trust_science:      tau = 0.001, p = 0.977
#>   0/3 pairs significant (p < .05), N = 264-270
#> Use summary() for detailed output.

# --- Three-layer output ---
result <- mini_survey %>%
  kendall_tau(life_satisfaction, political_orientation, trust_media)
result              # compact one-line overview
#> Kendall's Tau: 3 variables
#>   life_satisfaction x political_orientation: tau = -0.028, p = 0.582
#>   life_satisfaction x trust_media:           tau = 0.026, p = 0.608
#>   political_orientation x trust_media:       tau = -0.037, p = 0.471
#>   0/3 pairs significant (p < .05), N = 257-274
#> Use summary() for detailed output.
summary(result)     # full correlation, p-value, and N matrices
#> 
#> Kendall's Tau-b Correlation
#> ---------------------------
#> 
#> - Variables: life_satisfaction, political_orientation, trust_media
#> - Missing data handling: pairwise deletion
#> - Alternative hypothesis: two.sided
#> 
#> Kendall's Tau-b Matrix:
#> ----------------------------------------------------------------------------
#>                        life_satisfaction  political_orientation  trust_media
#> life_satisfaction                      1                 -0.028        0.026
#> political_orientation             -0.028                      1       -0.037
#> trust_media                        0.026                 -0.037            1
#> ----------------------------------------------------------------------------
#> 
#> Significance Matrix (p-values, 2-tailed):
#> ----------------------------------------------------------------------------
#>                        life_satisfaction  political_orientation  trust_media
#> life_satisfaction                                          .582         .608
#> political_orientation               .582                                .471
#> trust_media                         .608                   .471             
#> ----------------------------------------------------------------------------
#> 
#> Sample Size Matrix:
#> ----------------------------------------------------------------------------
#>                        life_satisfaction  political_orientation  trust_media
#> life_satisfaction                    287                    260          274
#> political_orientation                260                    270          257
#> trust_media                          274                    257          286
#> ----------------------------------------------------------------------------
#> 
#> Pairwise Results:
#>   -----------------------------------------------------------------------
#>   Pair                                        tau-b       z     p    N   
#>   -----------------------------------------------------------------------
#>   life_satisfaction x political_orientation  -0.028  -0.550  .582  260   
#>   life_satisfaction x trust_media             0.026   0.513  .608  274   
#>   political_orientation x trust_media        -0.037  -0.720  .471  257   
#>   -----------------------------------------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
summary(result, pvalue_matrix = FALSE)  # hide p-values
#> 
#> Kendall's Tau-b Correlation
#> ---------------------------
#> 
#> - Variables: life_satisfaction, political_orientation, trust_media
#> - Missing data handling: pairwise deletion
#> - Alternative hypothesis: two.sided
#> 
#> Kendall's Tau-b Matrix:
#> ----------------------------------------------------------------------------
#>                        life_satisfaction  political_orientation  trust_media
#> life_satisfaction                      1                 -0.028        0.026
#> political_orientation             -0.028                      1       -0.037
#> trust_media                        0.026                 -0.037            1
#> ----------------------------------------------------------------------------
#> 
#> Sample Size Matrix:
#> ----------------------------------------------------------------------------
#>                        life_satisfaction  political_orientation  trust_media
#> life_satisfaction                    287                    260          274
#> political_orientation                260                    270          257
#> trust_media                          274                    257          286
#> ----------------------------------------------------------------------------
#> 
#> Pairwise Results:
#>   -----------------------------------------------------------------------
#>   Pair                                        tau-b       z     p    N   
#>   -----------------------------------------------------------------------
#>   life_satisfaction x political_orientation  -0.028  -0.550  .582  260   
#>   life_satisfaction x trust_media             0.026   0.513  .608  274   
#>   political_orientation x trust_media        -0.037  -0.720  .471  257   
#>   -----------------------------------------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
# }
```
