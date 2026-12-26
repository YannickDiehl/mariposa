# Chi-Square Goodness-of-Fit Test

`chisq_gof()` tests whether observed frequencies of a categorical
variable match expected frequencies. By default, it tests against equal
proportions (uniform distribution). You can also specify custom expected
proportions.

Think of it as:

- Testing whether categories are equally distributed

- Comparing observed distribution to a theoretical distribution

- The one-sample version of the chi-square test

The test tells you:

- Whether observed frequencies differ from expected frequencies

- How strong the deviation is (chi-square statistic)

- A frequency table with observed, expected, and residual counts

## Usage

``` r
chisq_gof(data, ..., expected = NULL, weights = NULL)
```

## Arguments

- data:

  Your survey data (data frame or tibble)

- ...:

  One or more categorical variables to test (tidyselect supported). The
  categories are the observed values. Unused levels of a factor (e.g.
  left over by
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html)) are
  no categories, unless `expected` gives them a value (one value per
  level, or by name): then they count as categories with 0 observations,
  as SPSS counts an empty category of the range in
  `/CHISQUARE=var(1, 4) /EXPECTED=30 30 20 20`.

- expected:

  Optional numeric vector of expected proportions, one per category. If
  NULL (default), equal proportions are assumed (SPSS
  `/EXPECTED=EQUAL`). Applied to every selected variable, so each
  variable must have that many categories. A named vector is matched to
  the categories by name (category label, or the code of a labelled
  variable); an unnamed vector is used in category order. As in SPSS
  `/EXPECTED=50 30 20`, values may also be counts or any relative
  frequencies: they are divided by their sum. Proportions (all values
  below 1) must sum to 1; a sum within 0.01 of 1 (e.g. 0.995 from
  rounding) is rescaled with a message.

- weights:

  Optional survey weights, rounded to whole numbers as in SPSS (see
  "Weighted analyses"). Give a column name (unquoted or as a string), an
  expression such as `sampling_weight * 2`, or a numeric vector with one
  weight per row.

## Value

Test results showing whether observed frequencies match expected,
including:

- Chi-square statistic (`chi_squared`) and p-value for each variable

- Degrees of freedom

- Frequency table with observed, expected, and residual counts
  (`frequencies`; expected counts and residuals unrounded, printed with
  one decimal like SPSS; for grouped data one long table with the group
  columns and `Variable`)

- Sample size (N)

## Details

### Understanding the Results

**P-value**: If p \< 0.05, the distribution differs from expected

- p \< 0.001: Very strong evidence the distribution differs

- p \< 0.01: Strong evidence the distribution differs

- p \< 0.05: Moderate evidence the distribution differs

- p \>= 0.05: No significant deviation from expected distribution

**Residuals**: The difference between observed and expected counts.
Large positive residuals indicate a category has more cases than
expected; large negative residuals indicate fewer cases than expected.

### When to Use This

Use this test when:

- You want to check whether a categorical variable follows a specific
  distribution

- You want to test if categories are equally distributed (uniform)

- You have a single categorical variable and a hypothesised distribution

### The Chi-Square Goodness-of-Fit Statistic

\$\$\chi^2 = \sum \frac{(O_i - E_i)^2}{E_i}\$\$

where O_i = observed frequency, E_i = expected frequency.

Degrees of freedom = number of categories - 1.

### Relationship to Other Tests

- For testing association between two categorical variables: Use
  [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)
  instead

- For testing a single binary proportion: Use
  [`binomial_test()`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md)
  instead

- For small samples where expected frequencies are below 5: Use
  [`fisher_test()`](https://YannickDiehl.github.io/mariposa/reference/fisher_test.md)
  instead

### Weighted analyses

As SPSS `NPAR TESTS` does, `chisq_gof()` rounds each case weight to a
whole number and counts the case that many times. A weight that rounds
to 0 removes the case. Design weights close to 1 often all round to 1;
the result then equals the unweighted test, and a warning and the output
say so.
[`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md)
shows the distribution with unrounded weights.

### SPSS Equivalent

SPSS: `NPAR TESTS /CHISQUARE=variable /EXPECTED=EQUAL` or:
`NPAR TESTS /CHISQUARE=variable /EXPECTED=50 30 20`

## References

Pearson, K. (1900). On the criterion that a given system of deviations
from the probable in the case of a correlated system of variables is
such that it can be reasonably supposed to have arisen from random
sampling. *Philosophical Magazine*, 50(302), 157-175.

## See also

[`chi_square`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)
for chi-square test of independence (two variables).

[`binomial_test`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md)
for testing a single proportion.

Other hypothesis_tests:
[`ancova()`](https://YannickDiehl.github.io/mariposa/reference/ancova.md),
[`binomial_test()`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md),
[`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md),
[`factorial_anova()`](https://YannickDiehl.github.io/mariposa/reference/factorial_anova.md),
[`fisher_test()`](https://YannickDiehl.github.io/mariposa/reference/fisher_test.md),
[`friedman_test()`](https://YannickDiehl.github.io/mariposa/reference/friedman_test.md),
[`kruskal_wallis()`](https://YannickDiehl.github.io/mariposa/reference/kruskal_wallis.md),
[`mann_whitney()`](https://YannickDiehl.github.io/mariposa/reference/mann_whitney.md),
[`mcnemar_test()`](https://YannickDiehl.github.io/mariposa/reference/mcnemar_test.md),
[`oneway_anova()`](https://YannickDiehl.github.io/mariposa/reference/oneway_anova.md),
[`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md),
[`wilcoxon_test()`](https://YannickDiehl.github.io/mariposa/reference/wilcoxon_test.md)

## Examples

``` r
# Load required packages and data
library(dplyr)
data(survey_data)

# Test whether gender is equally distributed
survey_data %>%
  chisq_gof(gender)
#> Chi-Square Goodness-of-Fit Test: gender
#>   chi2(1) = 5.018, p = 0.025 *, N = 2500
#> Use summary() for detailed output.

# Test multiple variables at once
survey_data %>%
  chisq_gof(gender, region, education)
#> Chi-Square Goodness-of-Fit Test: gender
#>   chi2(1) = 5.018, p = 0.025 *, N = 2500
#> Chi-Square Goodness-of-Fit Test: region
#>   chi2(1) = 936.360, p < 0.001 ***, N = 2500
#> Chi-Square Goodness-of-Fit Test: education
#>   chi2(3) = 156.454, p < 0.001 ***, N = 2500
#> Use summary() for detailed output.

# Custom expected proportions
survey_data %>%
  chisq_gof(interview_mode, expected = c(0.5, 0.3, 0.2))
#> Chi-Square Goodness-of-Fit Test: interview_mode
#>   chi2(2) = 95.413, p < 0.001 ***, N = 2500
#> Use summary() for detailed output.

# Weights: here the number of respondents per category
survey_data %>%
  count(education) %>%
  chisq_gof(education, weights = n)
#> Chi-Square Goodness-of-Fit Test: education [Weighted]
#>   chi2(3) = 156.454, p < 0.001 ***, N = 2500
#> Use summary() for detailed output.

# Grouped analysis
survey_data %>%
  group_by(region) %>%
  chisq_gof(education)
#> [region = East]
#> Chi-Square Goodness-of-Fit Test: education
#>   chi2(3) = 34.645, p < 0.001 ***, N = 485
#> [region = West]
#> Chi-Square Goodness-of-Fit Test: education
#>   chi2(3) = 122.888, p < 0.001 ***, N = 2015
#> Use summary() for detailed output.
```
