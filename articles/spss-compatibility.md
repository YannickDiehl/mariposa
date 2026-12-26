# SPSS Compatibility

The statistical functions of **mariposa** are checked against reference
output of IBM SPSS Statistics 32. This article lists, for each function,
how many SPSS values its tests compare and which results are not
compared with SPSS.

*mariposa 0.7.6, status of 2026-12-25.*

## Summary

- **42** of 53 statistical functions are compared with SPSS output, with
  **19,956** SPSS values in total.
- **2** documented algorithmic differences (see below).

## How results are compared

Each comparison uses the precision with which SPSS prints the value:

- **Exact**: counts, degrees of freedom, and p-values that SPSS prints
  as `.000` (p \< .001).
- **Printed precision**: all other values agree with SPSS to within half
  a unit of the last decimal SPSS prints (one unit for p-values).
- **Documented difference**: where SPSS and mariposa use different
  algorithms by design, the values agree within the tolerance listed
  under “Documented differences”.

The reference values come from SPSS syntax runs on the `survey_data`
example data. The comparisons run with the package’s test suite on every
change; the SPSS syntax and output are part of the source repository
([tests/spss_reference](https://github.com/YannickDiehl/mariposa/tree/main/tests/spss_reference)).

## Results by function

The `w_*()` functions share one set of SPSS references; each row shows
that total. The last column lists results that are not compared with
SPSS output. They are checked against published formulas or independent
implementations.

The non-parametric tests,
[`chisq_gof()`](https://YannickDiehl.github.io/mariposa/reference/chisq_gof.md),
[`spearman_rho()`](https://YannickDiehl.github.io/mariposa/reference/spearman_rho.md)
and
[`kendall_tau()`](https://YannickDiehl.github.io/mariposa/reference/kendall_tau.md)
round each case weight to a whole number, as SPSS documents it for
`NPAR TESTS` and `NONPAR CORR`. The weights of the SPSS reference runs
all round to 1; other weights are checked against the same analysis of
replicated cases.
[`factorial_anova()`](https://YannickDiehl.github.io/mariposa/reference/factorial_anova.md)
and
[`ancova()`](https://YannickDiehl.github.io/mariposa/reference/ancova.md)
round the case weights as SPSS `UNIANOVA` does under `WEIGHT BY`; their
weighted SPSS references include weights that round to 0, 1, 2 and 3.

| Function | SPSS values | Exact | Printed precision | Documented difference | Not compared with SPSS |
|----|---:|---:|---:|---:|----|
| [`ancova()`](https://YannickDiehl.github.io/mariposa/reference/ancova.md) | 924 | 149 | 775 | 0 | — |
| [`binomial_test()`](https://YannickDiehl.github.io/mariposa/reference/binomial_test.md) | 106 | 42 | 64 | 0 | — |
| [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md) | 414 | 141 | 273 | 0 | — |
| [`chisq_gof()`](https://YannickDiehl.github.io/mariposa/reference/chisq_gof.md) | 220 | 78 | 142 | 0 | — |
| [`crosstab()`](https://YannickDiehl.github.io/mariposa/reference/crosstab.md) | 4,015 | 1,478 | 2,537 | 0 | — |
| [`describe()`](https://YannickDiehl.github.io/mariposa/reference/describe.md) | 310 | 18 | 292 | 0 | — |
| [`dunn_test()`](https://YannickDiehl.github.io/mariposa/reference/dunn_test.md) | 6 | 0 | 6 | 0 | all results (checked against independent implementations) |
| [`efa()`](https://YannickDiehl.github.io/mariposa/reference/efa.md) | 578 | 21 | 473 | 84 | — |
| [`factorial_anova()`](https://YannickDiehl.github.io/mariposa/reference/factorial_anova.md) | 695 | 231 | 464 | 0 | — |
| [`fisher_test()`](https://YannickDiehl.github.io/mariposa/reference/fisher_test.md) | 412 | 100 | 312 | 0 | — |
| [`frequency()`](https://YannickDiehl.github.io/mariposa/reference/frequency.md) | 222 | 24 | 198 | 0 | — |
| [`friedman_test()`](https://YannickDiehl.github.io/mariposa/reference/friedman_test.md) | 87 | 22 | 65 | 0 | — |
| [`kendall_tau()`](https://YannickDiehl.github.io/mariposa/reference/kendall_tau.md) | 406 | 188 | 218 | 0 | — |
| [`kruskal_wallis()`](https://YannickDiehl.github.io/mariposa/reference/kruskal_wallis.md) | 193 | 91 | 102 | 0 | — |
| [`levene_test()`](https://YannickDiehl.github.io/mariposa/reference/levene_test.md) | 152 | 4 | 148 | 0 | — |
| [`linear_regression()`](https://YannickDiehl.github.io/mariposa/reference/linear_regression.md) | 862 | 35 | 827 | 0 | — |
| [`logistic_regression()`](https://YannickDiehl.github.io/mariposa/reference/logistic_regression.md) | 1,728 | 242 | 1,486 | 0 | — |
| [`mann_whitney()`](https://YannickDiehl.github.io/mariposa/reference/mann_whitney.md) | 229 | 43 | 186 | 0 | — |
| [`mcnemar_test()`](https://YannickDiehl.github.io/mariposa/reference/mcnemar_test.md) | 186 | 137 | 49 | 0 | — |
| [`multiple_response()`](https://YannickDiehl.github.io/mariposa/reference/multiple_response.md) | 95 | 6 | 89 | 0 | — |
| [`normality_test()`](https://YannickDiehl.github.io/mariposa/reference/normality_test.md) | 98 | 41 | 57 | 0 | — |
| [`oneway_anova()`](https://YannickDiehl.github.io/mariposa/reference/oneway_anova.md) | 1,640 | 247 | 1,393 | 0 | — |
| [`pairwise_wilcoxon()`](https://YannickDiehl.github.io/mariposa/reference/pairwise_wilcoxon.md) | 285 | 123 | 162 | 0 | — |
| [`partial_cor()`](https://YannickDiehl.github.io/mariposa/reference/partial_cor.md) | 78 | 21 | 57 | 0 | — |
| [`pearson_cor()`](https://YannickDiehl.github.io/mariposa/reference/pearson_cor.md) | 85 | 18 | 67 | 0 | — |
| [`reliability()`](https://YannickDiehl.github.io/mariposa/reference/reliability.md) | 715 | 46 | 669 | 0 | — |
| [`scheffe_test()`](https://YannickDiehl.github.io/mariposa/reference/scheffe_test.md) | 1,422 | 0 | 1,422 | 0 | — |
| [`spearman_rho()`](https://YannickDiehl.github.io/mariposa/reference/spearman_rho.md) | 394 | 188 | 206 | 0 | — |
| [`t_test()`](https://YannickDiehl.github.io/mariposa/reference/t_test.md) | 1,035 | 47 | 988 | 0 | — |
| [`tukey_test()`](https://YannickDiehl.github.io/mariposa/reference/tukey_test.md) | 1,418 | 0 | 1,418 | 0 | — |
| [`w_iqr()`](https://YannickDiehl.github.io/mariposa/reference/w_iqr.md) | 444 | 132 | 312 | 0 | — |
| [`w_kurtosis()`](https://YannickDiehl.github.io/mariposa/reference/w_kurtosis.md) | 444 | 132 | 312 | 0 | — |
| [`w_mean()`](https://YannickDiehl.github.io/mariposa/reference/w_mean.md) | 444 | 132 | 312 | 0 | — |
| [`w_median()`](https://YannickDiehl.github.io/mariposa/reference/w_median.md) | 444 | 132 | 312 | 0 | — |
| [`w_modus()`](https://YannickDiehl.github.io/mariposa/reference/w_modus.md) | 444 | 132 | 312 | 0 | — |
| [`w_quantile()`](https://YannickDiehl.github.io/mariposa/reference/w_quantile.md) | 444 | 132 | 312 | 0 | — |
| [`w_range()`](https://YannickDiehl.github.io/mariposa/reference/w_range.md) | 444 | 132 | 312 | 0 | — |
| [`w_sd()`](https://YannickDiehl.github.io/mariposa/reference/w_sd.md) | 444 | 132 | 312 | 0 | — |
| [`w_se()`](https://YannickDiehl.github.io/mariposa/reference/w_se.md) | 444 | 132 | 312 | 0 | — |
| [`w_skew()`](https://YannickDiehl.github.io/mariposa/reference/w_skew.md) | 444 | 132 | 312 | 0 | — |
| [`w_var()`](https://YannickDiehl.github.io/mariposa/reference/w_var.md) | 444 | 132 | 312 | 0 | — |
| [`wilcoxon_test()`](https://YannickDiehl.github.io/mariposa/reference/wilcoxon_test.md) | 194 | 73 | 121 | 0 | — |

## Documented differences

| Function | Results | Tolerance | Reason |
|----|----|---:|----|
| [`efa()`](https://YannickDiehl.github.io/mariposa/reference/efa.md) | ML loadings, sums of squared loadings, % of variance | 0.002 | SPSS stops the ML iteration at its convergence criterion (.001); mariposa iterates to the optimum. |
| [`efa()`](https://YannickDiehl.github.io/mariposa/reference/efa.md) | ML communalities and sums of squared loadings where SPSS does not converge | 0.05 | The SPSS reference runs end without convergence (3 factors from 6 items, df = 0, Heywood cases). |

A documented difference describes a known difference between the
algorithms, not an error; its tolerance is the agreement the two
algorithms reach.

## Functions without their own SPSS comparison

- Computed by
  [`chi_square()`](https://YannickDiehl.github.io/mariposa/reference/chi_square.md),
  whose results are compared with SPSS:
  [`cramers_v()`](https://YannickDiehl.github.io/mariposa/reference/phi.md),
  [`goodman_gamma()`](https://YannickDiehl.github.io/mariposa/reference/phi.md),
  [`phi()`](https://YannickDiehl.github.io/mariposa/reference/phi.md)
- Data transformations, covered by unit tests:
  [`center()`](https://YannickDiehl.github.io/mariposa/reference/center.md),
  [`pomps()`](https://YannickDiehl.github.io/mariposa/reference/pomps.md),
  [`rec()`](https://YannickDiehl.github.io/mariposa/reference/rec.md),
  [`row_count()`](https://YannickDiehl.github.io/mariposa/reference/row_count.md),
  [`row_means()`](https://YannickDiehl.github.io/mariposa/reference/row_means.md),
  [`row_sums()`](https://YannickDiehl.github.io/mariposa/reference/row_sums.md),
  [`std()`](https://YannickDiehl.github.io/mariposa/reference/std.md)
- Data documentation without an SPSS counterpart:
  [`codebook()`](https://YannickDiehl.github.io/mariposa/reference/codebook.md)
