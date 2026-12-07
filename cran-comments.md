## Update submission

This is an update of mariposa from 0.7.4 to 0.7.5. Details are in NEWS.md.

* The weighted non-parametric tests and rank correlations follow IBM SPSS
  Statistics: each case weight is rounded to a whole number. This corrects
  p-values of the weighted `kendall_tau()` and `dunn_test()`.
* `phi()`, `cramers_v()` and `goodman_gamma()` print a complete result.
* Printed tables fit the console width. This also corrects broken tables in
  the HTML vignettes.

One test is adapted to R-devel, where `wilcox.test()` ranks zero differences
of paired data.

## R CMD check results

0 errors | 0 warnings | 0 notes (win-builder, R-devel: Status OK)

The local check on macOS shows one NOTE that concerns only that machine: the
HTML validation is skipped because of an outdated HTML Tidy. The HTML manual
is checked without remarks on win-builder.

## Test environments

* local macOS (Apple Silicon), R 4.6.2: `R CMD check --as-cran`, including
  the PDF manual and the URL checks
* win-builder, R-devel
* GitHub Actions (`R CMD check --as-cran`): ubuntu-latest (R release,
  devel and oldrel-1), macOS-latest (R release), windows-latest (R release)

## Tests on CRAN

The comparisons with IBM SPSS Statistics reference output are skipped on
CRAN with `skip_on_cran()`, because their tight numeric tolerances could
fail on other BLAS implementations; they run in continuous integration on
every change. The tests of the printed layout are skipped as well. All other
tests run on CRAN and take about one minute locally and three minutes on
win-builder.
Suggested packages are used conditionally in code, examples and tests;
examples write only to `tempfile()`.

## Reverse dependencies

There are no reverse dependencies.
