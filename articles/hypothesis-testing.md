# Comparing Groups and Testing Hypotheses

``` r

library(mariposa)
library(dplyr)
data(survey_data)
```

## Overview

Statistical tests determine whether observed differences between groups
are real or due to random chance. This guide covers all hypothesis tests
in mariposa, organized by the type of data and research question.

### Choosing the Right Test

| Your data | 2 groups | 3+ groups | Paired |
|----|----|----|----|
| **Continuous, normal** | [`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md) | [`oneway_anova()`](https://YannickDiehl.github.io/mariposa/reference/oneway_anova.md) | [`wilcoxon_test()`](https://YannickDiehl.github.io/mariposa/reference/wilcoxon_test.md) |
| **Continuous, non-normal** | [`mann_whitney()`](https://YannickDiehl.github.io/mariposa/reference/mann_whitney.md) | [`kruskal_wallis()`](https://YannickDiehl.github.io/mariposa/reference/kruskal_wallis.md) | [`wilcoxon_test()`](https://YannickDiehl.github.io/mariposa/reference/wilcoxon_test.md) |
| **Categorical** | [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md) | [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md) | [`mcnemar_test()`](https://YannickDiehl.github.io/mariposa/reference/mcnemar_test.md) |
| **Small sample, categorical** | [`fisher_test()`](https://YannickDiehl.github.io/mariposa/reference/fisher_test.md) | — | — |
| **Multiple factors** | — | [`factorial_anova()`](https://YannickDiehl.github.io/mariposa/reference/factorial_anova.md) | [`friedman_test()`](https://YannickDiehl.github.io/mariposa/reference/friedman_test.md) |
| **With covariate** | — | [`ancova()`](https://YannickDiehl.github.io/mariposa/reference/ancova.md) | — |
| **Proportion vs. expected** | [`binomial_test()`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md) | [`chisq_gof()`](https://YannickDiehl.github.io/mariposa/reference/chisq_gof.md) | — |

### Checking Normality First

The parametric tests in the first row assume (approximately) normally
distributed variables.
[`normality_test()`](https://YannickDiehl.github.io/mariposa/reference/normality_test.md)
produces the SPSS EXAMINE “Tests of Normality” table —
Kolmogorov-Smirnov with Lilliefors correction and Shapiro-Wilk:

``` r

survey_data %>%
  group_by(gender) %>%
  normality_test(age, income)
#> Normality Tests: age, income [Grouped: gender]
#> [gender = Male]
#>   age: KS = 0.029, p = 0.034; Shapiro-Wilk W = 0.989, p < 0.001 (n = 1046)
#>   income: KS = 0.080, p < 0.001; Shapiro-Wilk W = 0.960, p < 0.001 (n = 1046)
#> [gender = Female]
#>   age: KS = 0.035, p = 0.003; Shapiro-Wilk W = 0.990, p < 0.001 (n = 1140)
#>   income: KS = 0.081, p < 0.001; Shapiro-Wilk W = 0.965, p < 0.001 (n = 1140)
#> Use summary() for detailed output.
```

Run it grouped (as above) when you are about to compare groups: the
assumption that matters is normality *within* each group. With large
samples these tests flag even trivial deviations, so combine them with
the skewness and kurtosis from
[`describe()`](https://YannickDiehl.github.io/mariposa/reference/describe.md)
before switching to a non-parametric alternative. As in SPSS, all
variables are tested on the cases that are valid on every one of them;
`missing = "pairwise"` tests each variable on all of its own valid
values.

## t-Tests

### Independent Samples

Compare two groups on a continuous variable:

``` r

survey_data %>%
  t_test(life_satisfaction, group = gender, weights = sampling_weight)
#> t-Test: life_satisfaction by gender [Weighted]
#>   t(2391.3) = -1.069, p = 0.285, g = -0.043 (negligible), N = 2436
#> Use summary() for detailed output.
```

The output includes both Student’s t-test (equal variances assumed) and
Welch’s t-test (not assumed). When in doubt, use Welch — it is more
robust.

For the detailed output with group descriptives, Levene’s test, and
confidence intervals:

``` r

survey_data %>%
  t_test(life_satisfaction, group = gender, weights = sampling_weight) %>%
  summary()
#> Weighted t-Test Results
#> -----------------------
#> 
#> - Grouping variable: gender
#> - Groups compared: Male vs. Female
#> - Weights variable: sampling_weight
#> - Confidence level: 95.0%
#> - Alternative hypothesis: two.sided
#> - Null hypothesis (mu): 0.000
#> 
#> --- life_satisfaction ---
#> 
#> Weighted Group Statistics:
#>   ----------------------------------------------------
#>   gender     N   Mean  Std. Deviation  Std. Error Mean
#>   ----------------------------------------------------
#>   Male    1149  3.598           1.165            0.034
#>   Female  1287  3.648           1.141            0.032
#>   ----------------------------------------------------
#> 
#> Weighted Independent Samples Test:
#>   --------------------------------------------------------------------------------------------------------
#>                                     t        df     p  Mean Diff.  SE Diff.  95% CI Lower  95% CI Upper   
#>   --------------------------------------------------------------------------------------------------------
#>   Equal variances assumed      -1.070      2435  .285      -0.050     0.047        -0.142         0.042   
#>   Equal variances not assumed  -1.069  2391.291  .285      -0.050     0.047        -0.142         0.042   
#>   --------------------------------------------------------------------------------------------------------
#> 
#> Effect Sizes:
#>   -----------------------------------------------------------------
#>   Variable           Cohen's d  Hedges' g  Glass' Delta   Magnitude
#>   -----------------------------------------------------------------
#>   life_satisfaction     -0.043     -0.043        -0.044  negligible
#>   -----------------------------------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
#> 
#> Effect Size Interpretation:
#> - Cohen's d: pooled standard deviation (classic)
#> - Hedges' g: bias-corrected Cohen's d (preferred)
#> - Glass' Delta: standard deviation of the second (control) group only
#> - Small effect: |effect| ~ 0.2
#> - Medium effect: |effect| ~ 0.5
#> - Large effect: |effect| ~ 0.8
```

### Multiple Variables at Once

``` r

survey_data %>%
  t_test(trust_government, trust_media, trust_science,
         group = gender, weights = sampling_weight)
#> t-Test: trust_government by gender [Weighted]
#>   t(2322.8) = -0.682, p = 0.496, g = -0.028 (negligible), N = 2371
#> t-Test: trust_media by gender [Weighted]
#>   t(2350.1) = -2.196, p = 0.028 *, g = -0.090 (negligible), N = 2382
#> t-Test: trust_science by gender [Weighted]
#>   t(2360.9) = -1.421, p = 0.156, g = -0.058 (negligible), N = 2414
#> Use summary() for detailed output.
```

### One-Sample t-Test

Test whether a mean differs from a specific value:

``` r

# Is average life satisfaction different from the scale midpoint (3)?
survey_data %>%
  t_test(life_satisfaction, mu = 3, weights = sampling_weight)
#> t-Test: life_satisfaction [Weighted]
#>   t(2435.6) = 26.771, p < 0.001 ***, N = 2437
#> Use summary() for detailed output.
```

### Grouped Analysis

Run separate tests per subgroup:

``` r

survey_data %>%
  group_by(region) %>%
  t_test(income, group = gender, weights = sampling_weight)
#> [region = East]
#> t-Test: income by gender [Weighted]
#>   t(431.2) = 1.674, p = 0.095, g = 0.158 (negligible), N = 450
#> [region = West]
#> t-Test: income by gender [Weighted]
#>   t(1740.2) = 0.009, p = 0.993, g = 0.000 (negligible), N = 1751
#> Use summary() for detailed output.
```

## One-Way ANOVA

Compare means across three or more groups:

``` r

result <- survey_data %>%
  oneway_anova(life_satisfaction, group = education, weights = sampling_weight)
result
#> One-Way ANOVA: life_satisfaction by education [Weighted]
#>   F(3, 2432) = 65.333, p < 0.001 ***, eta2 = 0.075 (medium), N = 2437
#> Use summary() for detailed output.
```

The effect size \eta^2 (eta-squared) indicates how much variance is
explained by group membership:

- **Small**: \eta^2 \approx 0.01
- **Medium**: \eta^2 \approx 0.06
- **Large**: \eta^2 \approx 0.14

### Post-Hoc Tests

A significant ANOVA tells you that groups differ, but not *which*
groups. Use post-hoc tests:

``` r

# Tukey HSD: balanced comparison of all pairs
tukey_test(result)
#> Tukey HSD Post-Hoc Test by education [Weighted]
#>   life_satisfaction: 6 comparisons, 5 significant (p < .05)
#> Use summary() for the full comparison table.
```

``` r

# Scheffe: more conservative (fewer false positives)
scheffe_test(result)
#> Scheffe Post-Hoc Test by education [Weighted]
#>   life_satisfaction: 6 comparisons, 4 significant (p < .05)
#> Use summary() for the full comparison table.
```

### Assumption Check

ANOVA assumes equal variances. Test with Levene’s test:

``` r

levene_test(result)
#> Levene's Test: life_satisfaction by education [Weighted]
#>   F(3, 2432.6) = 31.282, p < 0.001 ***, variances unequal
#> Use summary() for detailed output.
```

If Levene’s test is significant (p \< .05), variances are unequal. Use
the Welch correction included in the ANOVA output.

## Factorial ANOVA

Test the effects of two or more factors and their interactions:

``` r

survey_data %>%
  factorial_anova(dv = income, between = c(gender, education))
#> Factorial ANOVA (2-Way): income by gender, education, N = 2186
#>   gender:           F(1, 2178) = 0.098, p = 0.755, eta2p = 0.000
#>   education:        F(3, 2178) = 463.521, p < 0.001 ***, eta2p = 0.390
#>   gender:education: F(3, 2178) = 0.399, p = 0.754, eta2p = 0.001
#> Use summary() for detailed output.
```

The output uses Type III sums of squares and reports partial \eta^2 for
each effect. With `weights`, each case weight is rounded to a whole
number and counted as a frequency, as SPSS UNIANOVA does under
`WEIGHT BY`. Design weights close to 1 therefore give the unweighted
result (see
[`vignette("survey-weights")`](https://YannickDiehl.github.io/mariposa/articles/survey-weights.md)).

For the full output with descriptive statistics per cell:

``` r

survey_data %>%
  factorial_anova(dv = life_satisfaction, between = c(gender, region)) %>%
  summary()
#> Factorial ANOVA (2-Way ANOVA) Results
#> -------------------------------------
#> 
#> - Dependent variable: life_satisfaction
#> - Factors: gender x region
#> - Sum of squares: Type III
#> - N (complete cases): 2421
#> - Missing: 79
#> 
#> Tests of Between-Subjects Effects
#>   -------------------------------------------------------------------------------------------------------
#>   Source           Type III Sum of Squares    df  Mean Square          F    Sig  Partial Eta Squared     
#>   -------------------------------------------------------------------------------------------------------
#>   Corrected Model                    3.311     3        1.104      0.830   .477                0.001     
#>   Intercept                      19718.320     1    19718.320  14828.083  <.001                0.860  ***
#>   gender                             0.006     1        0.006      0.005   .946                0.000     
#>   region                             0.025     1        0.025      0.019   .891                0.000     
#>   gender * region                    1.893     1        1.893      1.424   .233                0.001     
#>   Error                           3214.116  2417        1.330                                            
#>   Total                          35088.000  2421                                                         
#>   Corrected Total                 3217.428  2420                                                         
#>   -------------------------------------------------------------------------------------------------------
#> R Squared = 0.001 (Adjusted R Squared = 0.000)
#> 
#> Descriptive Statistics
#>   -------------------------------------------
#>   gender  region   Mean  Std. Deviation     N
#>   -------------------------------------------
#>   Male    East    3.654           1.209   228
#>   Male    West    3.591           1.154   921
#>   Female  East    3.586           1.206   237
#>   Female  West    3.666           1.127  1035
#>   -------------------------------------------
#> 
#> Levene's Test of Equality of Error Variances
#>   F(3, 2417) = 1.586, p = 0.191
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```

## ANCOVA

Compare groups while controlling for a covariate:

``` r

survey_data %>%
  ancova(dv = income, between = education, covariate = age)
#> ANCOVA: income by education, covariate: age, N = 2186
#>   age (covariate): F(1, 2181) = 0.030, p = 0.862, eta2p = 0.000
#>   education:       F(3, 2181) = 466.246, p < 0.001 ***, eta2p = 0.391
#> Use summary() for detailed output.
```

The output includes the covariate effect, the adjusted factor effect,
and estimated marginal means (group means adjusted for the covariate).

## Non-Parametric Tests

Use these when data is not normally distributed, ordinal, or based on
small samples.

### Mann-Whitney U Test

The non-parametric alternative to the independent t-test:

``` r

survey_data %>%
  mann_whitney(political_orientation, group = region)
#> Mann-Whitney U Test: political_orientation by region
#>   U = 409007.5, Z = -0.173, p = 0.862, r = 0.004 (negligible), N = 2299
#> Use summary() for detailed output.
```

As in SPSS, the non-parametric tests round case weights to whole
numbers, so design weights close to 1 often have no effect (see
[`vignette("survey-weights")`](https://YannickDiehl.github.io/mariposa/articles/survey-weights.md)).

### Kruskal-Wallis H Test

The non-parametric alternative to one-way ANOVA (3+ groups):

``` r

kw_result <- survey_data %>%
  kruskal_wallis(life_satisfaction, group = education)

kw_result
#> Kruskal-Wallis Test: life_satisfaction by education
#>   H(3) = 171.178, p < 0.001 ***, eps2 = 0.071 (medium), N = 2421
#> Use summary() for detailed output.
```

When significant, use Dunn’s post-hoc test with Bonferroni correction:

``` r

dunn_test(kw_result)
#> Dunn Post-Hoc Test (Bonferroni) by education
#>   life_satisfaction: 6 comparisons, 5 significant (p < .05)
#> Use summary() for the full comparison table.
```

### Wilcoxon Signed-Rank Test

The non-parametric alternative to the paired t-test:

``` r

data(longitudinal_data_wide)

longitudinal_data_wide %>%
  wilcoxon_test(score_T1, score_T2)
#> Wilcoxon Signed-Rank Test: score_T2 - score_T1
#>   Z = -5.427, p < 0.001 ***, r = 0.530 (large), N = 105
#> Use summary() for detailed output.
```

### Friedman Test

The non-parametric alternative to repeated-measures ANOVA (3+
measurements):

``` r

friedman_result <- longitudinal_data_wide %>%
  friedman_test(score_T1, score_T2, score_T3)

friedman_result
#> Friedman Test: score_T1, score_T2, score_T3
#>   chi2(2) = 47.255, p < 0.001 ***, Kendall's W = 0.251 (weak), N = 94
#> Use summary() for detailed output.
```

When significant, use pairwise Wilcoxon post-hoc tests:

``` r

pairwise_wilcoxon(friedman_result)
#> Pairwise Wilcoxon Post-Hoc Test (Bonferroni)
#>   3 comparisons, 3 significant (p < .05)
#> Use summary() for the full comparison table.
```

### Binomial Test

Test whether an observed proportion differs from an expected value:

``` r

survey_data %>%
  binomial_test(gender)
#> Binomial Test: gender
#>   Group 1 (Female): prop = 0.522 vs 0.500, p = 0.026 *, N = 2500
#> Use summary() for detailed output.
```

## Categorical Tests

### Chi-Square Test of Independence

Test whether two categorical variables are related:

``` r

survey_data %>%
  chi_square(education, employment, weights = sampling_weight)
#> Chi-Squared Test: education x employment [Weighted]
#>   chi2(12) = 130.696, p < 0.001 ***, V = 0.132 (small), N = 2518
#> Use summary() for detailed output.
```

A significant result means the variables are not independent — knowing
one tells you something about the other.

### Effect Sizes for Categorical Data

The helpers
[`phi()`](https://YannickDiehl.github.io/mariposa/reference/phi.md),
[`cramers_v()`](https://YannickDiehl.github.io/mariposa/reference/phi.md),
and
[`goodman_gamma()`](https://YannickDiehl.github.io/mariposa/reference/phi.md)
report a single effect size with its p-value and N (per group for
grouped data). The result is a number, so you can also calculate with
it. For the full test output, call
[`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)
directly.

``` r

# Phi coefficient (2x2 tables)
survey_data %>%
  phi(gender, region, weights = sampling_weight)
#> Phi: gender x region [Weighted]
#>   phi = 0.015 (negligible), p = 0.459, N = 2516
#> Use summary() for detailed output.
```

``` r

# Cramer's V (larger tables)
survey_data %>%
  cramers_v(education, employment, weights = sampling_weight)
#> Cramer's V: education x employment [Weighted]
#>   V = 0.132 (small), p < 0.001 ***, N = 2518
#> Use summary() for detailed output.
```

### Fisher’s Exact Test

Use when expected cell frequencies are below 5:

``` r

small_sample <- survey_data %>% slice_head(n = 30)

small_sample %>%
  fisher_test(gender, region)
#> Fisher's Exact Test: gender x region
#>   p = 1.000, OR = 1.067 [0.221, 5.145], N = 30
#> Use summary() for detailed output.
```

### Chi-Square Goodness-of-Fit

Test whether observed frequencies match expected proportions:

``` r

# Equal proportions (default)
survey_data %>%
  chisq_gof(education)
#> Chi-Square Goodness-of-Fit Test: education
#>   chi2(3) = 156.454, p < 0.001 ***, N = 2500
#> Use summary() for detailed output.
```

``` r

# Custom expected proportions
survey_data %>%
  chisq_gof(education, expected = c(0.30, 0.25, 0.25, 0.20))
#> Chi-Square Goodness-of-Fit Test: education
#>   chi2(3) = 31.527, p < 0.001 ***, N = 2500
#> Use summary() for detailed output.
```

### McNemar’s Test

Compare paired proportions (e.g., before/after):

``` r

test_data <- survey_data %>%
  mutate(
    trust_gov_high = ifelse(trust_government > 3, 1, 0),
    trust_media_high = ifelse(trust_media > 3, 1, 0)
  )

test_data %>%
  mcnemar_test(var1 = trust_gov_high, var2 = trust_media_high)
```

## Interpreting Results

### p-Values

- p \< .05: The difference is statistically significant
- p \geq .05: No significant difference detected

“Not significant” does **not** mean “no difference” — it means we cannot
rule out chance given the sample size.

### Effect Sizes

With large samples, even tiny differences can be significant. Always
check effect sizes:

| Test        | Effect size  | Small | Medium | Large |
|-------------|--------------|-------|--------|-------|
| t-test      | Cohen’s *d*  | 0.20  | 0.50   | 0.80  |
| ANOVA       | \eta^2       | 0.01  | 0.06   | 0.14  |
| Chi-square  | Cramer’s *V* | 0.10  | 0.30   | 0.50  |
| Correlation | *r*          | 0.10  | 0.30   | 0.50  |

### Multiple Comparisons

Running many tests inflates false positive rates. Post-hoc tests
([`tukey_test()`](https://YannickDiehl.github.io/mariposa/reference/tukey_test.md),
[`dunn_test()`](https://YannickDiehl.github.io/mariposa/reference/dunn_test.md),
[`pairwise_wilcoxon()`](https://YannickDiehl.github.io/mariposa/reference/pairwise_wilcoxon.md))
handle this automatically with corrections.

## Complete Example

A typical hypothesis testing workflow:

``` r

# 1. Describe the groups
survey_data %>%
  group_by(education) %>%
  describe(life_satisfaction, weights = sampling_weight)
#> 
#> Weighted Descriptive Statistics
#> -------------------------------
#> 
#> Group: education = Basic Secondary
#> ----------------------------------
#> 
#>   -----------------------------------------------------------------------------
#>   Variable            Mean  Median     SD  Range    IQR  Skewness    N  Missing
#>   -----------------------------------------------------------------------------
#>   life_satisfaction  3.208   3.000  1.243  4.000  2.000    -0.056  816       32
#>   -----------------------------------------------------------------------------
#> 
#> Group: education = Intermediate Secondary
#> -----------------------------------------
#> 
#>   -----------------------------------------------------------------------------
#>   Variable            Mean  Median     SD  Range    IQR  Skewness    N  Missing
#>   -----------------------------------------------------------------------------
#>   life_satisfaction  3.698   4.000  1.110  4.000  2.000    -0.592  630       11
#>   -----------------------------------------------------------------------------
#> 
#> Group: education = Academic Secondary
#> -------------------------------------
#> 
#>   -----------------------------------------------------------------------------
#>   Variable            Mean  Median     SD  Range    IQR  Skewness    N  Missing
#>   -----------------------------------------------------------------------------
#>   life_satisfaction  3.851   4.000  0.997  4.000  2.000    -0.581  618       24
#>   -----------------------------------------------------------------------------
#> 
#> Group: education = University
#> -----------------------------
#> 
#>   -----------------------------------------------------------------------------
#>   Variable            Mean  Median     SD  Range    IQR  Skewness    N  Missing
#>   -----------------------------------------------------------------------------
#>   life_satisfaction  4.040   4.000  0.962  4.000  1.000    -0.967  373       12
#>   -----------------------------------------------------------------------------

# 2. Test for overall differences
anova_result <- survey_data %>%
  oneway_anova(life_satisfaction, group = education,
               weights = sampling_weight)
anova_result
#> One-Way ANOVA: life_satisfaction by education [Weighted]
#>   F(3, 2432) = 65.333, p < 0.001 ***, eta2 = 0.075 (medium), N = 2437
#> Use summary() for detailed output.

# 3. Check assumptions
levene_test(anova_result)
#> Levene's Test: life_satisfaction by education [Weighted]
#>   F(3, 2432.6) = 31.282, p < 0.001 ***, variances unequal
#> Use summary() for detailed output.

# 4. Post-hoc: which groups differ?
tukey_test(anova_result)
#> Tukey HSD Post-Hoc Test by education [Weighted]
#>   life_satisfaction: 6 comparisons, 5 significant (p < .05)
#> Use summary() for the full comparison table.
```

## Practical Tips

1.  **Check assumptions first.** Use `describe(show = "all")` to inspect
    skewness. For non-normal data, use non-parametric tests.

2.  **Match the test to the data.** Normal continuous data: t-test /
    ANOVA. Non-normal or ordinal: Mann-Whitney / Kruskal-Wallis.
    Categorical: chi-square / Fisher.

3.  **Always follow up significant omnibus tests.** Use
    [`tukey_test()`](https://YannickDiehl.github.io/mariposa/reference/tukey_test.md)
    for ANOVA,
    [`dunn_test()`](https://YannickDiehl.github.io/mariposa/reference/dunn_test.md)
    for Kruskal-Wallis,
    [`pairwise_wilcoxon()`](https://YannickDiehl.github.io/mariposa/reference/pairwise_wilcoxon.md)
    for Friedman.

4.  **Report effect sizes alongside p-values.** A significant result
    with a negligible effect size may not be practically meaningful.

5.  **Use weights when available.** They ensure results represent the
    population, not just the sample.

## Summary

### Parametric Tests

- **[`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md)**
  compares means between two groups
- **[`oneway_anova()`](https://YannickDiehl.github.io/mariposa/reference/oneway_anova.md)**
  extends to three or more groups, with
  [`tukey_test()`](https://YannickDiehl.github.io/mariposa/reference/tukey_test.md)
  /
  [`scheffe_test()`](https://YannickDiehl.github.io/mariposa/reference/scheffe_test.md)
  post-hoc
- **[`factorial_anova()`](https://YannickDiehl.github.io/mariposa/reference/factorial_anova.md)**
  tests multiple factors and interactions
- **[`ancova()`](https://YannickDiehl.github.io/mariposa/reference/ancova.md)**
  controls for a covariate

### Non-Parametric Tests

- **[`mann_whitney()`](https://YannickDiehl.github.io/mariposa/reference/mann_whitney.md)**,
  **[`kruskal_wallis()`](https://YannickDiehl.github.io/mariposa/reference/kruskal_wallis.md)**
  (with
  [`dunn_test()`](https://YannickDiehl.github.io/mariposa/reference/dunn_test.md)),
  **[`wilcoxon_test()`](https://YannickDiehl.github.io/mariposa/reference/wilcoxon_test.md)**,
  **[`friedman_test()`](https://YannickDiehl.github.io/mariposa/reference/friedman_test.md)**
  (with
  [`pairwise_wilcoxon()`](https://YannickDiehl.github.io/mariposa/reference/pairwise_wilcoxon.md)),
  **[`binomial_test()`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md)**

### Categorical Tests

- **[`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md)**,
  **[`fisher_test()`](https://YannickDiehl.github.io/mariposa/reference/fisher_test.md)**,
  **[`chisq_gof()`](https://YannickDiehl.github.io/mariposa/reference/chisq_gof.md)**,
  **[`mcnemar_test()`](https://YannickDiehl.github.io/mariposa/reference/mcnemar_test.md)**

### Effect Sizes

- **[`phi()`](https://YannickDiehl.github.io/mariposa/reference/phi.md)**,
  **[`cramers_v()`](https://YannickDiehl.github.io/mariposa/reference/phi.md)**,
  **[`goodman_gamma()`](https://YannickDiehl.github.io/mariposa/reference/phi.md)**

## Next Steps

- Measure relationships between continuous variables — see
  [`vignette("correlation-analysis")`](https://YannickDiehl.github.io/mariposa/articles/correlation-analysis.md)
- Build predictive models — see
  [`vignette("regression-analysis")`](https://YannickDiehl.github.io/mariposa/articles/regression-analysis.md)
- Construct reliable scales — see
  [`vignette("scale-analysis")`](https://YannickDiehl.github.io/mariposa/articles/scale-analysis.md)
