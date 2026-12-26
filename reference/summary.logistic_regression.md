# Summary method for logistic regression results

Creates a summary object that produces detailed output when printed,
including omnibus test, model summary, Hosmer-Lemeshow test,
classification table, and coefficient table.

## Usage

``` r
# S3 method for class 'logistic_regression'
summary(
  object,
  omnibus_test = TRUE,
  model_summary = TRUE,
  hosmer_lemeshow = TRUE,
  classification = TRUE,
  coefficients = TRUE,
  digits = 3,
  ...
)
```

## Arguments

- object:

  A `logistic_regression` result object.

- omnibus_test:

  Logical. Show omnibus test of model coefficients? (Default: TRUE)

- model_summary:

  Logical. Show model summary (pseudo R-squared)? (Default: TRUE)

- hosmer_lemeshow:

  Logical. Show Hosmer-Lemeshow test? (Default: TRUE)

- classification:

  Logical. Show classification table? (Default: TRUE)

- coefficients:

  Logical. Show coefficients table? (Default: TRUE)

- digits:

  Number of decimal places for formatting (Default: 3).

- ...:

  Additional arguments (not used).

## Value

A `summary.logistic_regression` object. For an ungrouped model it also
inherits from `summary.glm` and carries its fields (`coefficients`
matrix, `dispersion`, `df`, `cov.unscaled`, `deviance`, ...), so
packages that read `summary(model)` work with it.

## See also

[`logistic_regression`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md)
for the main analysis function.

## Examples

``` r
survey_data$high_satisfaction <- ifelse(survey_data$life_satisfaction >= 4, 1, 0)
result <- logistic_regression(survey_data, high_satisfaction ~ age + income)
summary(result)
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
#>   --------------------------------------------------------------
#>   Term              B      S.E.     Wald  df   Sig.       Exp(B)
#>   --------------------------------------------------------------
#>   (Intercept)  -2.252     0.212  112.852   1  <.001  ***   0.105
#>   age           0.001     0.003    0.174   1   .677        1.001
#>   income        0.001  4.26e-05  268.050   1  <.001  ***  1.0007
#>   --------------------------------------------------------------
#> 
#>   ---------------------------------------
#>   Term         95% CI Lower  95% CI Upper
#>   ---------------------------------------
#>   (Intercept)                            
#>   age                 0.996         1.007
#>   income             1.0006        1.0008
#>   ---------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
summary(result, classification = FALSE)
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
#>   Variables in the Equation
#>   --------------------------------------------------------------
#>   Term              B      S.E.     Wald  df   Sig.       Exp(B)
#>   --------------------------------------------------------------
#>   (Intercept)  -2.252     0.212  112.852   1  <.001  ***   0.105
#>   age           0.001     0.003    0.174   1   .677        1.001
#>   income        0.001  4.26e-05  268.050   1  <.001  ***  1.0007
#>   --------------------------------------------------------------
#> 
#>   ---------------------------------------
#>   Term         95% CI Lower  95% CI Upper
#>   ---------------------------------------
#>   (Intercept)                            
#>   age                 0.996         1.007
#>   income             1.0006        1.0008
#>   ---------------------------------------
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```
