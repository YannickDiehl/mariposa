# Regression Analysis

``` r

library(mariposa)
library(dplyr)
data(survey_data)
```

## Overview

Regression analysis predicts an outcome from one or more predictors.
mariposa provides two regression functions with SPSS-compatible output:

| Function | Use when |
|----|----|
| [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md) | Outcome is continuous (e.g., income, satisfaction score) |
| [`logistic_regression()`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md) | Outcome is binary (e.g., yes/no, high/low) |

Both functions support two interface styles:

- **Formula**: `linear_regression(data, y ~ x1 + x2)` — standard R
  syntax
- **SPSS-style**:
  `linear_regression(data, dependent = y, predictors = c(x1, x2))`

## Linear Regression

### Simple Regression

``` r

linear_regression(survey_data, life_satisfaction ~ age)
#> Linear Regression: life_satisfaction ~ age
#>   R2 = 0.001, adj.R2 = 0.000, F(1, 2419) = 2.00, p = 0.158, N = 2421
#> Use summary() for detailed output.
```

### Detailed Output

``` r

result <- linear_regression(survey_data, life_satisfaction ~ age)
summary(result)
#> 
#> Linear Regression Results
#> -------------------------
#> - Formula: life_satisfaction ~ age
#> - Method: ENTER (all predictors)
#> - N: 2421
#> 
#>   Descriptive Statistics
#>   -----------------------------------------------
#>   Variable             Mean  Std. Deviation     N
#>   -----------------------------------------------
#>   life_satisfaction   3.628           1.153  2421
#>   age                50.583          17.000  2421
#>   -----------------------------------------------
#> 
#>   Model Summary
#>   ----------------------------------
#>   R                            0.029
#>   R Square                     0.001
#>   Adjusted R Square            0.000
#>   Std. Error of the Estimate   1.153
#>   ----------------------------------
#> 
#>   ANOVA
#>   -------------------------------------------------------------
#>   Source      Sum of Squares    df  Mean Square      F  Sig.   
#>   -------------------------------------------------------------
#>   Regression           2.653     1        2.653  1.996  .158   
#>   Residual          3214.775  2419        1.329                
#>   Total             3217.428  2420                             
#>   -------------------------------------------------------------
#> 
#>   Coefficients
#>   ---------------------------------------------------------------------------------------
#>   Term              B  Std. Error    Beta       t   Sig.  95% CI Lower  95% CI Upper     
#>   ---------------------------------------------------------------------------------------
#>   (Intercept)   3.727       0.074          50.663  <.001         3.583         3.871  ***
#>   age          -0.002       0.001  -0.029  -1.413   .158        -0.005         0.001     
#>   ---------------------------------------------------------------------------------------
#> 
#>   Collinearity Statistics
#>   ----------------------
#>   Term  Tolerance    VIF
#>   ----------------------
#>   age       1.000  1.000
#>   ----------------------
#>   VIF > 10 (Tolerance < 0.1) indicates problematic collinearity.
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```

The detailed output includes four sections matching SPSS REGRESSION:

- **Model Summary**: R, R-squared, Adjusted R-squared
- **ANOVA Table**: Overall model significance
- **Coefficients**: B (unstandardized), Beta (standardized), t, p,
  confidence intervals
- **Descriptives**: Mean and SD for all variables

### Understanding Coefficients

- **B (unstandardized)**: For each 1-unit increase in the predictor, the
  outcome changes by B units
- **Beta (standardized)**: Allows comparison across predictors on
  different scales. A Beta of 0.30 means a 1-SD increase in the
  predictor is associated with a 0.30-SD change in the outcome
- **p-value**: Below 0.05 indicates statistical significance

### Multiple Regression

``` r

linear_regression(survey_data,
                  life_satisfaction ~ age + income + trust_government)
#> Linear Regression: life_satisfaction ~ age + income + trust_government
#>   R2 = 0.198, adj.R2 = 0.197, F(3, 1991) = 163.89, p < 0.001 ***, N = 1995
#> Use summary() for detailed output.
```

Compare Beta values to identify the strongest predictor.

### SPSS-Style Interface

``` r

linear_regression(survey_data,
                  dependent = life_satisfaction,
                  predictors = c(age, income, trust_government))
#> Linear Regression: life_satisfaction ~ age + income + trust_government
#>   R2 = 0.198, adj.R2 = 0.197, F(3, 1991) = 163.89, p < 0.001 ***, N = 1995
#> Use summary() for detailed output.
```

### With Survey Weights

``` r

linear_regression(survey_data,
                  life_satisfaction ~ age + income,
                  weights = sampling_weight)
#> Linear Regression: life_satisfaction ~ age + income [Weighted]
#>   R2 = 0.203, adj.R2 = 0.202, F(2, 2127) = 270.42, p < 0.001 ***, N = 2130
#> Use summary() for detailed output.
```

Weights are treated as frequency weights, matching SPSS `WEIGHT BY`
behavior.

### Grouped Analysis

Run separate regressions for each subgroup:

``` r

survey_data %>%
  group_by(region) %>%
  linear_regression(life_satisfaction ~ age + income)
#> Linear Regression: life_satisfaction ~ age + income [Grouped: region]
#> [region = East]
#>   R2 = 0.203, adj.R2 = 0.199, F(2, 407) = 51.95, p < 0.001 ***, N = 410
#> [region = West]
#>   R2 = 0.201, adj.R2 = 0.200, F(2, 1702) = 214.58, p < 0.001 ***, N = 1705
#> Use summary() for detailed output.
```

### Interpreting R-squared

R-squared tells you how much variance the predictors explain:

- 0.01 – 0.05: Small effect
- 0.06 – 0.13: Medium effect
- 0.14+: Large effect

These benchmarks follow Cohen (1988). Always check the ANOVA table to
confirm overall model significance.

### Using Transformed Predictors

Combine with data transformation functions for better models:

``` r

# Standardize predictors for comparable coefficients
survey_data_z <- survey_data %>%
  std(age, income, suffix = "_z")

linear_regression(survey_data_z,
                  life_satisfaction ~ age_z + income_z + trust_government,
                  weights = sampling_weight)
#> Linear Regression: life_satisfaction ~ age_z + income_z + trust_government [Weighted]
#>   R2 = 0.200, adj.R2 = 0.199, F(3, 2005) = 167.49, p < 0.001 ***, N = 2009
#> Use summary() for detailed output.
```

## Logistic Regression

### When to Use

Use
[`logistic_regression()`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md)
when your outcome is binary. First, create a binary variable:

``` r

survey_data <- survey_data %>%
  mutate(high_satisfaction = ifelse(life_satisfaction >= 4, 1, 0))
```

### Basic Logistic Regression

``` r

logistic_regression(survey_data, high_satisfaction ~ age + income)
#> Logistic Regression: high_satisfaction ~ age + income [P(high_satisfaction = 1)]
#>   Nagelkerke R2 = 0.209, chi2(2) = 357.43, p < 0.001 ***, Accuracy = 68.4%, N = 2115
#> Use summary() for detailed output.
```

### Detailed Output

``` r

log_result <- logistic_regression(survey_data, high_satisfaction ~ age + income)
summary(log_result)
#> 
#> Logistic Regression Results
#> ---------------------------
#> - Formula: high_satisfaction ~ age + income
#> - Method: ENTER
#> - N: 2115
#> 
#>   Dependent Variable Encoding
#>   ------------------------------
#>   Original Value  Internal Value
#>   ------------------------------
#>   0                            0
#>   1                            1
#>   ------------------------------
#> 
#>   Omnibus Tests of Model Coefficients
#>   ---------------------------------
#>          Chi-square  df   Sig.     
#>   ---------------------------------
#>   Model     357.432   2  <.001  ***
#>   ---------------------------------
#> 
#>   Model Summary
#>   -------------------------------
#>   -2 Log Likelihood      2520.010
#>   Cox & Snell R Square      0.155
#>   Nagelkerke R Square       0.209
#>   McFadden R Square         0.124
#>   -------------------------------
#> 
#>   Hosmer and Lemeshow Test
#>   ------------------------
#>      Chi-square  df   Sig.
#>   ------------------------
#>         153.390   8  <.001
#>   ------------------------
#> 
#>   Contingency Table for Hosmer and Lemeshow Test
#>   ------------------------------------------------------------
#>   Group  0 Observed  0 Expected  1 Observed  1 Expected  Total
#>   ------------------------------------------------------------
#>   1             196     154.405          16      57.595    212
#>   2             164     134.487          48      77.513    212
#>   3              81     121.624         131      90.376    212
#>   4              88     109.642         125     103.358    213
#>   5              91      98.007         122     114.993    213
#>   6              87      85.511         126     127.489    213
#>   7              52      71.908         160     140.092    212
#>   8              49      56.069         163     155.931    212
#>   9              37      39.300         175     172.700    212
#>   10             43      17.048         161     186.952    204
#>   ------------------------------------------------------------
#> 
#>   Classification Table (cutoff = 0.50; rows: observed, columns: predicted)
#>   ---------------------------------------
#>   Observed              0    1  % Correct
#>   ---------------------------------------
#>   0                   508  380       57.2
#>   1                   289  938       76.4
#>   Overall Percentage                 68.4
#>   ---------------------------------------
#> 
#>   Variables in the Equation
#>   ------------------------------------------------------------------------------------------
#>   Term              B      S.E.     Wald  df   Sig.  Exp(B)  95% CI Lower  95% CI Upper     
#>   ------------------------------------------------------------------------------------------
#>   (Intercept)  -2.252     0.212  112.852   1  <.001   0.105                              ***
#>   age           0.001     0.003    0.174   1   .677   1.001         0.996         1.007     
#>   income        0.001  4.26e-05  268.050   1  <.001  1.0007        1.0006        1.0008  ***
#>   ------------------------------------------------------------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```

The detailed output includes five sections matching SPSS LOGISTIC
REGRESSION:

- **Omnibus Test**: Overall model significance
- **Model Summary**: -2 Log Likelihood and pseudo R-squared values
- **Hosmer-Lemeshow Test**: Model fit assessment
- **Classification Table**: Prediction accuracy
- **Coefficients**: B, Wald, Exp(B) (odds ratios), confidence intervals

### Understanding Odds Ratios

Exp(B) is the odds ratio — the key statistic in logistic regression:

- **Exp(B) \> 1**: Each unit increase raises the odds (e.g., 1.50 = 50%
  higher odds)
- **Exp(B) \< 1**: Each unit increase lowers the odds (e.g., 0.80 = 20%
  lower odds)
- **Exp(B) = 1**: No effect

### Multiple Predictors

``` r

logistic_regression(survey_data,
                    high_satisfaction ~ age + income + trust_government + education)
#> Logistic Regression: high_satisfaction ~ age + income + trust_government + education [P(high_satisfaction = 1)]
#>   Nagelkerke R2 = 0.212, chi2(6) = 341.28, p < 0.001 ***, Accuracy = 68.1%, N = 1995
#> Use summary() for detailed output.
```

### SPSS-Style Interface

``` r

logistic_regression(survey_data,
                    dependent = high_satisfaction,
                    predictors = c(age, income, trust_government))
#> Logistic Regression: high_satisfaction ~ age + income + trust_government [P(high_satisfaction = 1)]
#>   Nagelkerke R2 = 0.207, chi2(3) = 333.76, p < 0.001 ***, Accuracy = 68.4%, N = 1995
#> Use summary() for detailed output.
```

### With Survey Weights

``` r

logistic_regression(survey_data,
                    high_satisfaction ~ age + income,
                    weights = sampling_weight)
#> Logistic Regression: high_satisfaction ~ age + income [P(high_satisfaction = 1)] [Weighted]
#>   Nagelkerke R2 = 0.211, chi2(2) = 362.91, p < 0.001 ***, Accuracy = 68.3%, N = 2130
#> Use summary() for detailed output.
```

### Grouped Analysis

``` r

survey_data %>%
  group_by(region) %>%
  logistic_regression(high_satisfaction ~ age + income)
#> Logistic Regression: high_satisfaction ~ age + income [P(high_satisfaction = 1)] [Grouped: region]
#> [region = East]
#>   Nagelkerke R2 = 0.178, chi2(2) = 57.88, p < 0.001 ***, Accuracy = 66.8%, N = 410
#> [region = West]
#>   Nagelkerke R2 = 0.218, chi2(2) = 301.11, p < 0.001 ***, Accuracy = 68.8%, N = 1705
#> Use summary() for detailed output.
```

### Interpreting Model Fit

**Pseudo R-squared** values are not directly comparable to linear
regression R-squared:

- **Nagelkerke R-squared**: Adjusted to reach 1.0, most commonly
  reported
- **Cox & Snell R-squared**: Cannot reach 1.0, always lower
- **McFadden R-squared**: Values above 0.20 indicate good fit

**Hosmer-Lemeshow Test**: Non-significant (p \> .05) means the model
fits well.

**Classification Table**: Compare correct predictions to the base rate —
your model should outperform guessing the most common category.

### Average Marginal Effects

Odds ratios are hard to communicate.
[`marginal_effects()`](https://YannickDiehl.github.io/mariposa/reference/marginal_effects.md)
(Stata’s `margins, dydx(*)`) translates the model onto the probability
scale: the average change in predicted probability per unit of each
predictor, with delta-method standard errors. Factor predictors show the
average discrete change against their reference level:

``` r

model <- survey_data %>%
  logistic_regression(high_satisfaction ~ age + income + education)

marginal_effects(model)
#> Average Marginal Effects: high_satisfaction ~ age + income + education
#>   age: AME = 1.99e-04, p = 0.730
#>   income: AME = 1.43e-04, p < 0.001 ***
#>   education: Intermediate Secondary vs. Basic Secondary: AME = 0.059, p = 0.023 *
#>   education: Academic Secondary vs. Basic Secondary: AME = 0.015, p = 0.600
#>   education: University vs. Basic Secondary: AME = -0.014, p = 0.715
#> AME = average change in predicted probability.
#> Use summary() for detailed output.
summary(marginal_effects(model))
#> 
#> Average Marginal Effects Results
#> --------------------------------
#> - Formula: high_satisfaction ~ age + income + education
#> - Scale: Predicted probability
#> - Std. errors: Delta method
#> - N: 2115
#> 
#>   -------------------------------------------------------------------------------------------------------------------------
#>   Term                                                        AME        SE       z      p  95% CI Lower  95% CI Upper     
#>   -------------------------------------------------------------------------------------------------------------------------
#>   age                                                    1.99e-04     0.001   0.344   .730        -0.001         0.001     
#>   income                                                 1.43e-04  8.48e-06  16.833  <.001      1.26e-04      1.59e-04  ***
#>   education: Intermediate Secondary vs. Basic Secondary     0.059     0.026   2.268   .023         0.008         0.110    *
#>   education: Academic Secondary vs. Basic Secondary         0.015     0.029   0.525   .600        -0.041         0.071     
#>   education: University vs. Basic Secondary                -0.014     0.038  -0.365   .715        -0.088         0.061     
#>   -------------------------------------------------------------------------------------------------------------------------
#> 
#> Factor rows show the average discrete change vs. the reference level.
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```

An AME of 0.03 reads: “one more unit increases the probability of the
outcome by 3 percentage points, averaged over the sample” — usually the
sentence your readers actually need.

## Complete Example

``` r

# 1. Explore relationships first
survey_data %>%
  pearson_cor(life_satisfaction, age, income, trust_government)
#> Pearson Correlation: 4 variables
#>   life_satisfaction x age:              r = -0.029, p = 0.158
#>   life_satisfaction x income:           r = 0.448, p < 0.001 ***
#>   life_satisfaction x trust_government: r = 0.006, p = 0.761
#>   age x income:                         r = -0.007, p = 0.761
#>   age x trust_government:               r = 0.002, p = 0.904
#>   income x trust_government:            r = 0.000, p = 0.991
#>   1/6 pairs significant (p < .05), N = 2061-2421
#> Use summary() for detailed output.

# 2. Run linear regression
lm_result <- linear_regression(survey_data,
                               life_satisfaction ~ age + income + trust_government,
                               weights = sampling_weight)
lm_result
#> Linear Regression: life_satisfaction ~ age + income + trust_government [Weighted]
#>   R2 = 0.200, adj.R2 = 0.199, F(3, 2005) = 167.49, p < 0.001 ***, N = 2009
#> Use summary() for detailed output.
summary(lm_result)
#> 
#> Weighted Linear Regression Results
#> ----------------------------------
#> - Formula: life_satisfaction ~ age + income + trust_government
#> - Method: ENTER (all predictors)
#> - N: 2009
#> - Weights: sampling_weight
#> 
#>   Descriptive Statistics
#>   -------------------------------------------------
#>   Variable               Mean  Std. Deviation     N
#>   -------------------------------------------------
#>   life_satisfaction     3.647           1.147  2009
#>   age                  50.923          17.121  2009
#>   income             3752.258        1424.703  2009
#>   trust_government      2.632           1.157  2009
#>   -------------------------------------------------
#> 
#>   Model Summary
#>   ----------------------------------
#>   R                            0.448
#>   R Square                     0.200
#>   Adjusted R Square            0.199
#>   Std. Error of the Estimate   1.026
#>   ----------------------------------
#> 
#>   ANOVA
#>   ------------------------------------------------------------------
#>   Source      Sum of Squares    df  Mean Square        F   Sig.     
#>   ------------------------------------------------------------------
#>   Regression         529.253     3      176.418  167.491  <.001  ***
#>   Residual          2111.871  2005        1.053                     
#>   Total             2641.124  2008                                  
#>   ------------------------------------------------------------------
#> 
#>   Coefficients
#>   ----------------------------------------------------------------------------------------------
#>   Term                     B  Std. Error    Beta       t   Sig.  95% CI Lower  95% CI Upper     
#>   ----------------------------------------------------------------------------------------------
#>   (Intercept)          2.320       0.108          21.559  <.001         2.109         2.531  ***
#>   age                 -0.001       0.001  -0.009  -0.441   .660        -0.003         0.002     
#>   income            3.60e-04    1.61e-05   0.448  22.409  <.001      3.29e-04      3.92e-04  ***
#>   trust_government     0.002       0.020   0.002   0.113   .910        -0.037         0.041     
#>   ----------------------------------------------------------------------------------------------
#> 
#>   Collinearity Statistics
#>   ----------------------------------
#>   Term              Tolerance    VIF
#>   ----------------------------------
#>   age                   1.000  1.000
#>   income                1.000  1.000
#>   trust_government      1.000  1.000
#>   ----------------------------------
#>   VIF > 10 (Tolerance < 0.1) indicates problematic collinearity.
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05

# 3. Create binary outcome
survey_data <- survey_data %>%
  mutate(high_satisfaction = ifelse(life_satisfaction >= 4, 1, 0))

# 4. Run logistic regression
log_result <- logistic_regression(survey_data,
                                  high_satisfaction ~ age + income + trust_government,
                                  weights = sampling_weight)
log_result
#> Logistic Regression: high_satisfaction ~ age + income + trust_government [P(high_satisfaction = 1)] [Weighted]
#>   Nagelkerke R2 = 0.210, chi2(3) = 340.22, p < 0.001 ***, Accuracy = 68.5%, N = 2009
#> Use summary() for detailed output.
summary(log_result)
#> 
#> Weighted Logistic Regression Results
#> ------------------------------------
#> - Formula: high_satisfaction ~ age + income + trust_government
#> - Method: ENTER
#> - N: 2009
#> - Weights: sampling_weight
#> 
#>   Dependent Variable Encoding
#>   ------------------------------
#>   Original Value  Internal Value
#>   ------------------------------
#>   0                            0
#>   1                            1
#>   ------------------------------
#> 
#>   Omnibus Tests of Model Coefficients
#>   ---------------------------------
#>          Chi-square  df   Sig.     
#>   ---------------------------------
#>   Model     340.224   3  <.001  ***
#>   ---------------------------------
#> 
#>   Model Summary
#>   -------------------------------
#>   -2 Log Likelihood      2392.588
#>   Cox & Snell R Square      0.156
#>   Nagelkerke R Square       0.210
#>   McFadden R Square         0.124
#>   -------------------------------
#> 
#>   Hosmer and Lemeshow Test
#>   ------------------------
#>      Chi-square  df   Sig.
#>   ------------------------
#>         131.007   8  <.001
#>   ------------------------
#> 
#>   Contingency Table for Hosmer and Lemeshow Test
#>   ------------------------------------------------------------
#>   Group  0 Observed  0 Expected  1 Observed  1 Expected  Total
#>   ------------------------------------------------------------
#>   1             185     146.819          17      54.505    201
#>   2             154     127.535          48      73.697    201
#>   3              77     115.180         124      85.864    201
#>   4              86     103.673         116      97.829    202
#>   5              86      92.348         114     108.405    201
#>   6              85      80.912         116     119.943    201
#>   7              48      68.365         153     132.344    201
#>   8              47      53.446         155     148.078    202
#>   9              37      37.671         164     163.202    201
#>   10             39      16.888         160     182.305    199
#>   ------------------------------------------------------------
#> 
#>   Classification Table (cutoff = 0.50; rows: observed, columns: predicted)
#>   ---------------------------------------
#>   Observed              0    1  % Correct
#>   ---------------------------------------
#>   0                   481  361       57.1
#>   1                   272  895       76.7
#>   Overall Percentage                 68.5
#>   ---------------------------------------
#> 
#>   Variables in the Equation
#>   -----------------------------------------------------------------------------------------------
#>   Term                   B      S.E.     Wald  df   Sig.  Exp(B)  95% CI Lower  95% CI Upper     
#>   -----------------------------------------------------------------------------------------------
#>   (Intercept)       -2.289     0.245   87.436   1  <.001   0.101                              ***
#>   age                0.002     0.003    0.524   1   .469   1.002         0.996         1.008     
#>   income             0.001  4.39e-05  254.711   1  <.001  1.0007        1.0006        1.0008  ***
#>   trust_government  -0.007     0.043    0.029   1   .864   0.993         0.913         1.079     
#>   -----------------------------------------------------------------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```

## Practical Tips

1.  **Check correlations first.** Use
    [`pearson_cor()`](https://YannickDiehl.github.io/mariposa/reference/pearson_cor.md)
    to explore bivariate relationships before building a model.

2.  **Center or standardize predictors.** Centering makes the intercept
    interpretable; standardizing (with
    [`std()`](https://YannickDiehl.github.io/mariposa/reference/std.md))
    makes Beta coefficients comparable. Use `std(method = "2sd")` to
    make continuous predictors comparable to binary ones.

3.  **Compare Beta values.** In multiple regression, standardized Beta
    coefficients reveal which predictor has the strongest effect,
    regardless of measurement scale.

4.  **Watch for multicollinearity.** Highly correlated predictors
    produce unstable coefficients. Check bivariate correlations before
    interpreting results.

5.  **Never use
    [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md)
    with a binary outcome.** Predicted values can fall outside 0–1, and
    the statistical tests are invalid. Use
    [`logistic_regression()`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md)
    instead.

6.  **Report completely.** Include R-squared, F-test or Omnibus test,
    individual coefficients, and sample size.

## Summary

1.  [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md)
    predicts continuous outcomes (B, Beta, ANOVA, R-squared)
2.  [`logistic_regression()`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md)
    predicts binary outcomes (odds ratios, classification, pseudo
    R-squared)
3.  Both support formula and SPSS-style interfaces, survey weights, and
    grouped analysis
4.  Use
    [`std()`](https://YannickDiehl.github.io/mariposa/reference/std.md)
    and
    [`center()`](https://YannickDiehl.github.io/mariposa/reference/center.md)
    to prepare predictors for better interpretability
5.  Always explore bivariate relationships before building regression
    models

## Next Steps

- Prepare variables with
  [`std()`](https://YannickDiehl.github.io/mariposa/reference/std.md)
  and
  [`center()`](https://YannickDiehl.github.io/mariposa/reference/center.md)
  — see
  [`vignette("data-transformation")`](https://YannickDiehl.github.io/mariposa/articles/data-transformation.md)
- Construct reliable scale scores — see
  [`vignette("scale-analysis")`](https://YannickDiehl.github.io/mariposa/articles/scale-analysis.md)
- Compare groups directly — see
  [`vignette("hypothesis-testing")`](https://YannickDiehl.github.io/mariposa/articles/hypothesis-testing.md)
- Handle survey weights — see
  [`vignette("survey-weights")`](https://YannickDiehl.github.io/mariposa/articles/survey-weights.md)
