# SPSS reference outputs

The SPSS-validation tests (`tests/testthat/test-*-spss-validation.R`) compare
mariposa with reference values from **IBM SPSS Statistics 32**. This folder
holds everything needed to regenerate those references:

| Folder / file | Content |
|---|---|
| `syntax/` | SPSS syntax, one file per function (plus `spss32_pending_references.sps` and `audit_checks.sps` for the 2026-12-25 runs) |
| `data/` | Input data (`survey_data.sav`, `longitudinal_data_wide.sav`) |
| `../testthat/fixtures/spss/` | Small check data sets (`omega_check.sav`, `audit/*.csv`), kept with the tests so that their SPSS assertions also run in `R CMD check` |
| `outputs/` | Text output written by the OMS commands in the syntax files; `*_saved_*.sav` hold case values saved by `/SAVE` in full precision |
| `oxml/` | Every table of every syntax file in full precision (OMS OXML, gzip-compressed), written by `run_all_spss32.py --oxml` |
| `run_all_spss32.py` | Runs every syntax file headless and rewrites `outputs/` (and `oxml/`) |

The tests hard-code the SPSS values and cite them as
`<file>_output.txt:<line>`; they do not parse the output files. The folder is
excluded from the package build (`.Rbuildignore`).

## Regenerating the references

Requirements: a licensed IBM SPSS Statistics 32 installation. The script runs
with the Python interpreter that ships with SPSS (it needs the `spss` module):

```sh
"/Applications/IBM SPSS Statistics/Resources/Python3/bin/python3" -I \
    tests/spss_reference/run_all_spss32.py            # all syntax files
"/Applications/IBM SPSS Statistics/Resources/Python3/bin/python3" -I \
    tests/spss_reference/run_all_spss32.py t_test tukey_test   # some files
```

Add `--oxml` to also write every table (all except `Notes`) of each file
as `oxml/<name>.xml.gz`. The numbers there carry full double precision
(`number="0.026399028401096"`) next to the displayed text (`text=".026"`),
so a test can compare more digits than the text output shows. The runner
opens its own OMS for that; it tags the syntax file's untagged OMS command
`mariposa_text` and lets the file's bare `OMSEND` end only that tag.

The script

- prints the SPSS version (`SHOW VERSION`; 32.00.00.00 for the current
  references) and the folder with one log per syntax file,
- runs each syntax file in its own SPSS session, `SET OLANG=ENGLISH
  DECIMAL=DOT` first, with `INSERT ... SYNTAX=BATCH ERROR=CONTINUE`,
- replaces the maintainer's absolute repository path in the syntax files with
  the path of the checkout it lives in (and writes the canonical path back
  into the outputs), so it works from any clone,
- retries a session up to three times when it crashes, hangs or leaves an
  output file unwritten (the SPSS JVM occasionally aborts with
  `JVMDUMP039I ... abort` on a busy machine).

One file at a time; do not start two runs in parallel. A full run takes about
ten minutes. Afterwards check `git diff tests/spss_reference/outputs`: apart
from the `Notes` tables of the 2026-12-25 outputs (time stamps; from another
checkout also the wrapped data path), nothing should change unless the data,
the syntax or SPSS changed. A full run on 2026-12-25 reproduced every other
output byte for byte.

## Conventions of the syntax files

- Every file starts with `SET OLANG=ENGLISH DECIMAL=DOT` (English labels and a
  decimal point whatever the SPSS locale) and opens its own data with
  `GET FILE`.
- Paths are absolute paths of the maintainer's checkout
  (`/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/...`);
  the runner substitutes them. Keep that convention in new files.
- The per-function files from before SPSS 32 use `SET WIDTH=255` (tables are
  not wrapped, one table row per text line) and
  `OMS /EXCEPTIF SUBTYPES=['Notes']` (no time stamps or local paths in the
  outputs). The 2026-12-25 files (`spss32_pending_references.sps`,
  `audit_checks.sps`, `reliability_omega.sps`, `logistic_regression.sps`)
  keep the default 80-column layout their outputs and test citations use.
- OMS subtype names change between SPSS versions (SPSS 32 renamed the
  subtype of the Tukey table). Prefer `/IF COMMANDS=[...]` or no filter;
  if a file filters by `SUBTYPES`, check after a run that every expected
  table is in the output.
- `logistic_regression.sps` and block C of `spss32_pending_references.sps`
  write the same file, `logistic_regression_output.txt`, with the same
  tables.
- `crosstab_validation.sps` writes `crosstab_output.txt`; its Tests 1.5, 2.5
  and 5.2 use `age_group`, which the data do not contain (SPSS skips them
  with a warning).

## References for planned features (`future_*.sps`)

The `future_*.sps` files (Phase 0 of `.claude/STRATEGIE-2027.md`, run with
SPSS 32 on 2026-12-26) record SPSS output for features mariposa does not
have yet: regression blocks and diagnostics, logistic blocks and stepwise
methods, paired t-tests and effect-size intervals, repeated-measures and
mixed ANOVA, every post-hoc test, PLUM and NOMREG, principal axis factoring
and factor scores, further CROSSTABS and NPAR TESTS statistics, reliability
models and ICC, correlation intervals, complex samples, cluster and
discriminant analysis, EXAMINE and RANK, GENLIN, MIXED and CTABLES. They are the specification for the
implementation; no test asserts them yet. Each scenario starts with a
`TITLE` line (`=== ... ===`) in the output; they select all tables except
`Notes` and the command log (`OMS /SELECT ALL EXCEPT=[LOGS CHARTS]`), so
SPSS warnings are in the output too. `make_future_sps.py` in this folder
writes them; edit it rather than the `.sps` files.

## Adding a reference

1. Write `syntax/<function>.sps` following the conventions above.
2. Run `run_all_spss32.py <function>`.
3. Assert every value of the new output in the validation test (see
   `.claude/VALIDATION_CHARTER.md` and `.claude/spss-validation-guide.md`).
