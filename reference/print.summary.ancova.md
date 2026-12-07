# Print summary of ANCOVA results (detailed output)

Displays the detailed SPSS-style output for an ANCOVA, with sections
controlled by the boolean parameters passed to
[`summary.ancova`](https://YannickDiehl.github.io/mariposa/reference/summary.ancova.md).
Sections include the ANCOVA table with Type III sums of squares, effect
sizes, estimated marginal means, and Levene's test for homogeneity of
variances.

## Usage

``` r
# S3 method for class 'summary.ancova'
print(x, ...)
```

## Arguments

- x:

  A `summary.ancova` object created by
  [`summary.ancova`](https://YannickDiehl.github.io/mariposa/reference/summary.ancova.md).

- ...:

  Additional arguments (not used).

## Value

Invisibly returns the input object `x`.

## See also

[`ancova`](https://YannickDiehl.github.io/mariposa/reference/ancova.md)
for the main analysis,
[`summary.ancova`](https://YannickDiehl.github.io/mariposa/reference/summary.ancova.md)
for summary options.

## Examples

``` r
result <- ancova(survey_data, dv = life_satisfaction, between = gender, covariate = age)
summary(result)                          # all sections
#> ANCOVA (One-Way ANCOVA) Results
#> -------------------------------
#> 
#> - Dependent variable: life_satisfaction
#> - Factor(s): gender
#> - Covariate(s): age
#> - Sum of squares: Type III
#> - N (complete cases): 2421
#> - Missing: 79
#> 
#> Tests of Between-Subjects Effects
#>   ---------------------------------------------------------------------
#>   Source           Type III Sum of Squares    df  Mean Square         F
#>   ---------------------------------------------------------------------
#>   Corrected Model                    4.071     2        2.036     1.532
#>   Intercept                       3410.020     1     3410.020  2565.986
#>   age                                2.691     1        2.691     2.025
#>   gender                             1.418     1        1.418     1.067
#>   Error                           3213.356  2418        1.329          
#>   Total                          35088.000  2421                       
#>   Corrected Total                 3217.428  2420                       
#>   ---------------------------------------------------------------------
#> 
#>   ------------------------------------------------
#>   Source             Sig       Partial Eta Squared
#>   ------------------------------------------------
#>   Corrected Model   .216                     0.001
#>   Intercept        <.001  ***                0.515
#>   age               .155                     0.001
#>   gender            .302                     0.000
#>   Error                                           
#>   Total                                           
#>   Corrected Total                                 
#>   ------------------------------------------------
#> R Squared = 0.001 (Adjusted R Squared = 0.000)
#> 
#> Parameter Estimates
#>   ------------------------------------------------------------------------------
#>   Parameter             B  Std. Error       t    Sig  95% CI Lower  95% CI Upper
#>   ------------------------------------------------------------------------------
#>   Intercept         3.750       0.077  48.670  <.001         3.599         3.902
#>   age              -0.002       0.001  -1.423   .155        -0.005         0.001
#>   [gender=Male]    -0.048       0.047  -1.033   .302        -0.140         0.044
#>   [gender=Female]   0 (a)                                                       
#>   ------------------------------------------------------------------------------
#> 
#>   ------------------------------------
#>   Parameter        Partial Eta Squared
#>   ------------------------------------
#>   Intercept                      0.495
#>   age                            0.001
#>   [gender=Male]                  0.000
#>   [gender=Female]                     
#>   ------------------------------------
#> (a) This parameter is set to zero because it is redundant (SPSS coding: the
#>     last category of each factor is the reference).
#> 
#> Estimated Marginal Means
#> (Evaluated at covariate means)
#>   -----------------------------------------------------
#>   gender   Mean  Std. Error  95% CI Lower  95% CI Upper
#>   -----------------------------------------------------
#>   Male    3.603       0.034         3.536         3.669
#>   Female  3.651       0.032         3.588         3.715
#>   -----------------------------------------------------
#> 
#> Levene's Test of Equality of Error Variances
#>   F(1, 2419) = 1.306, p = 0.253
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
summary(result, marginal_means = FALSE)  # hide marginal means
#> ANCOVA (One-Way ANCOVA) Results
#> -------------------------------
#> 
#> - Dependent variable: life_satisfaction
#> - Factor(s): gender
#> - Covariate(s): age
#> - Sum of squares: Type III
#> - N (complete cases): 2421
#> - Missing: 79
#> 
#> Tests of Between-Subjects Effects
#>   ---------------------------------------------------------------------
#>   Source           Type III Sum of Squares    df  Mean Square         F
#>   ---------------------------------------------------------------------
#>   Corrected Model                    4.071     2        2.036     1.532
#>   Intercept                       3410.020     1     3410.020  2565.986
#>   age                                2.691     1        2.691     2.025
#>   gender                             1.418     1        1.418     1.067
#>   Error                           3213.356  2418        1.329          
#>   Total                          35088.000  2421                       
#>   Corrected Total                 3217.428  2420                       
#>   ---------------------------------------------------------------------
#> 
#>   ------------------------------------------------
#>   Source             Sig       Partial Eta Squared
#>   ------------------------------------------------
#>   Corrected Model   .216                     0.001
#>   Intercept        <.001  ***                0.515
#>   age               .155                     0.001
#>   gender            .302                     0.000
#>   Error                                           
#>   Total                                           
#>   Corrected Total                                 
#>   ------------------------------------------------
#> R Squared = 0.001 (Adjusted R Squared = 0.000)
#> 
#> Parameter Estimates
#>   ------------------------------------------------------------------------------
#>   Parameter             B  Std. Error       t    Sig  95% CI Lower  95% CI Upper
#>   ------------------------------------------------------------------------------
#>   Intercept         3.750       0.077  48.670  <.001         3.599         3.902
#>   age              -0.002       0.001  -1.423   .155        -0.005         0.001
#>   [gender=Male]    -0.048       0.047  -1.033   .302        -0.140         0.044
#>   [gender=Female]   0 (a)                                                       
#>   ------------------------------------------------------------------------------
#> 
#>   ------------------------------------
#>   Parameter        Partial Eta Squared
#>   ------------------------------------
#>   Intercept                      0.495
#>   age                            0.001
#>   [gender=Male]                  0.000
#>   [gender=Female]                     
#>   ------------------------------------
#> (a) This parameter is set to zero because it is redundant (SPSS coding: the
#>     last category of each factor is the reference).
#> 
#> Levene's Test of Equality of Error Variances
#>   F(1, 2419) = 1.306, p = 0.253
#> 
#> Signif. codes: 0 '***' 0.001 '**' 0.01 '*' 0.05
```
