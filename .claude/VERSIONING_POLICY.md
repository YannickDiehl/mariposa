# Versioning Policy for mariposa

## 1. Purpose

This document defines how changes are classified into version increments and
how releases are cut. It exists because release 0.6.4 bundled several themes
(formula fixes, API changes, robustness, cleanup) into one large jump; going
forward, releases stay small and single-themed.

In case of conflict about validation matters, the
[Validation Charter](VALIDATION_CHARTER.md) takes precedence.

## 2. Version scheme

`MAJOR.MINOR.PATCH[.MICRO]` with pre-1.0 semantics:

| Segment | Bumped for | Example |
|---|---|---|
| MICRO (4th) | Invisible changes: docs, comments, internal-only refactors with byte-identical behavior, test-only changes, `.claude/` artifacts | 0.6.4 → 0.6.4.1 |
| PATCH (3rd) | The workhorse: bug fixes (results may change *toward* the correct reference), refactors, output-layer changes, deprecations, and - pre-1.0 only - breaking changes executed with a NEWS "Breaking changes" section and, where feasible, a deprecation bridge (§4) | 0.6.4 → 0.6.5 |
| MINOR (2nd) | Genuinely new capability: new statistical functions or feature sets (the 0.2.0-scale / 0.5.0-scale milestones of the version history) | 0.6.x → 0.7.0 |
| MAJOR | 1.0.0 = API freeze + full SPSS validation coverage per Charter §9. After 1.0, breaking changes require a major bump and the PATCH position reverts to fixes only. | 0.x → 1.0.0 |

### Maintainer rule (2026-12-26, takes precedence over the table below)

Yannick decided how the version numbers move from 0.7.6 on:

- **Revisions of existing functions stay in the version under development**,
  however large: bug fixes, SPSS-parity corrections, breaking corrections of
  wrong results, output and argument changes. All work of the night of
  2026-12-25 (weights, ANOVA, regression, omega, data safety, input checks,
  SPSS 32 references) therefore ships as 0.7.6.
- **New exported functions** go to the next PATCH number (0.7.7, 0.7.8, ...).
- **MINOR (0.8.0, 0.9.0, ...)** only for really large blocks, such as the
  regression and graphics block or repeated measures planned in
  `STRATEGIE-2027.md`.

## 3. Classification table

| Change type | Bump | NEWS.md |
|---|---|---|
| Typo/docs/comment fix | MICRO | optional |
| Internal refactor, zero behavior change (verified by green suite) | MICRO or PATCH* | short bullet |
| Test suite changes only | MICRO | no |
| Bug fix, output changes toward reference implementation | PATCH | required, "Bug fixes" |
| Robustness fix (crash → error/NA) | PATCH | required |
| Dependency added/removed | PATCH | required |
| New statistic or argument within an existing function | PATCH | required, "New features" |
| New exported function(s) / feature set (milestone-scale) | MINOR | required, "New features" |
| New output section (print/summary layout change) | MINOR | required |
| Deprecation warning introduced | MINOR | required, "Deprecations" |
| Deprecated thing removed / rename executed / result-object shape change | MINOR (pre-1.0) | required, "Breaking changes" section at top |
| Validation tier/tolerance change | per Charter, at least PATCH | required + Charter/Exceptions update |

\* PATCH when the refactor spans many files (easier to bisect against a
release than a micro).

## 4. Breaking changes (pre-1.0 rules)

The package has few users; breaking changes are acceptable but never casual:

1. Every breaking change gets its own bullet under a **"Breaking changes"**
   heading at the top of the release's NEWS entry, with a before/after
   example.
2. Renames ship with a soft-deprecation bridge for **one PATCH release**
   where feasible: the old name keeps working and warns once per session
   (`lifecycle`-style), and is removed in the following PATCH.
   Exceptions (no bridge) are allowed when the old behavior was wrong or
   the bridge is disproportionate effort - say so in NEWS.
3. Result-object fields follow the same rule: add the new field first,
   deprecate the old, remove one PATCH release later.

## 5. Release discipline

- **CRAN cadence (since 0.7.3 went live on CRAN, 2026-09):** exactly ONE
  version number sits between the CRAN-live version and development.
  All changes — however many themes accumulate over days or weeks — go
  into that single next version (currently 0.7.4, one increment above
  the live 0.7.3) until it is accepted and live on CRAN. Only then is
  the next number (0.7.5) opened. Never stack multiple unreleased
  version numbers on top of a CRAN release; CRAN's submission rhythm
  (and its ~1-submission-per-1-2-months expectation) is the release
  gate, not the theme. Within the accumulated NEWS entry, themes stay
  separated as their own subsections. This supersedes the
  "small and frequent" cadence below between CRAN releases.
- **One theme per release.** A release is "hygiene", "print-layer
  refactor", "API rename" - not all three. If work naturally splits,
  release twice. (Between CRAN releases this applies to NEWS
  subsections, not version numbers - see CRAN cadence above.)
- **Small and frequent beats large and rare.** A release should be
  reviewable in one sitting from its NEWS entry.
- **Every release**: green `devtools::test()`, clean
  `devtools::check()`, NEWS.md entry, DESCRIPTION bump - in the same
  commit, titled `chore(release): x.y.z - <theme>`.
- Commits between releases carry conventional prefixes (`fix:`, `feat:`,
  `refactor:`, `docs:`, `test:`, `chore:`); the release commit's NEWS
  entry is assembled from them.
- **Every release gets a tag and a GitHub release.** Tag the released
  commit (a CRAN version: the commit in `CRAN-SUBMISSION`, once CRAN has
  accepted it) with an annotated tag and push it on its own:
  `git tag -a vX.Y.Z -m "mariposa X.Y.Z - <Theme In Title Case>"`, then
  `git push origin vX.Y.Z`. `.github/workflows/release-notes.yaml` publishes
  the version's NEWS.md section as the release notes (title
  `vX.Y.Z — <Theme>` from the tag message); it fails while the NEWS heading
  still says "(development)". Push tags one at a time: GitHub runs no
  workflow when more than three tags are pushed at once.
- **Every version that goes to GitHub for testing gets a pre-release.** Raise
  `Version:` in DESCRIPTION and open the NEWS section
  `# mariposa X.Y.Z (development)` with the first change after a CRAN release.
  When the version is ready for testers, push an annotated tag
  `vX.Y.Z-beta.N` (`mariposa X.Y.Z-beta.N - <Theme>`). The same workflow
  publishes it as a pre-release with the current NEWS.md section. Later
  additions get the next number (`beta.2`); pushed tags are never moved. The
  tag `vX.Y.Z` without suffix stays reserved for the version on CRAN.

## 6. Current roadmap mapping (2026-07)

| Planned work | Release | Class |
|---|---|---|
| Package hygiene (pkgdown entries, import pruning, dead test registry, error-chain fixes, mechanical sweeps) | 0.6.5 | PATCH |
| Core output utilities + behavior-neutral convergence (table formatter, group iterator, number formatters, kernels file, tukey/scheffe engine, closure hoisting, roxygen standardization) | 0.6.6 | PATCH |
| Print-layer completion: three-layer migration of the remaining verbose print() classes; correlation engine; w_factory generalization | 0.6.7 | PATCH (visible output changes, declared) |
| API unification: dot → snake_case argument renames (with deprecation bridge), result-column harmonization, CI-alias removal | 0.6.8 | PATCH (breaking, with bridge, declared) |
| Deprecation removals + remaining SPSS validation gaps closed - done | 0.6.9 | PATCH |
| Result-column harmonization (canonical names, old kept as duplicate for one release) - done | 0.6.10 | PATCH (with duplicate bridge, declared) |
| Deprecation cleanup: remove 0.6.9 argument bridges + 0.6.10 duplicate columns - done | 0.6.11 | PATCH (breaking, bridges expired, declared) |
| Weighted-rank correctness (kendall_tau tau-b, kruskal_wallis grand mean rank) + w == 1 invariance suite + accurate claims - done | 0.6.12 | PATCH |
| McDonald's omega in reliability() (one-factor ML, weighted variant, omega-if-deleted; Tier 4 pending SPSS reference run) - done | 0.6.13 | PATCH (new statistic within an existing function) |
| Codebook robustness (attr partial-match label fix, list-column/inline-expression crashes, tagged-NA parity across HTML/xlsx/summary, central value formatting, input validation, view= argument) - done | 0.6.14 | PATCH (bug fixes + one new argument, declared) |
| SPSS reference runs for the Tier-4/order-statistics gaps (weighted quantiles/median/IQR, tied Kendall, weighted regression w/ categorical predictor) — maintainer runs `.claude/spss-syntax-0.7.4-references.sps` (all pending runs in one file), results pasted into the validation tests - done with SPSS 32 (2026-12-25), fixes in 0.7.6 | 0.6.x | PATCH (needs maintainer + SPSS v29) |
| Optional polish: print_stat_table adoption, snapshot-test migration, remaining BACKLOG.md quality items | 0.6.x | PATCH/MICRO |
| API freeze + full SPSS validation coverage per Charter §9 | 1.0.0 | MAJOR |

---

*Owner: Yannick Diehl. Changes to this policy: commit titled
`policy: <change>` + NEWS mention in the next release.*
