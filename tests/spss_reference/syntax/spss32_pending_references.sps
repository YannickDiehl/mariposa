* Encoding: UTF-8.
* =============================================================================.
* mariposa 0.7.4 - THE FORMERLY PENDING REFERENCE RUNS IN ONE FILE
* SPSS Version: IBM SPSS Statistics 32 (outputs generated 2026-12-25)
* =============================================================================.
* Replaces the four separate pending files (spss-syntax-0.6.4-references,
* -0.7.0-references, -omega-references, -0.7.4-weights; now in archive/).
*
* HOW TO RUN (SPSS Statistics 32; headless: tests/spss_reference/run_all_spss32.py):
*   1. File > Open > Syntax... > this file.
*   2. Run > All.  (About a minute. SPSS continues after an error in one
*      command; if red error messages appear in the Viewer, copy them for
*      Claude - the rest of the file still runs.)
*   3. Check that the seven text files below exist in
*      tests/spss_reference/outputs/ and tell Claude.
*   Nothing needs to be saved from the Viewer; OMS writes the text files.
*
* OUTPUT FILES (tests/spss_reference/outputs/):
*   A  weights_parity_output.txt      WEIGHT BY semantics per procedure
*   B  reference_gaps_output.txt      tables the old runs never captured
*   C  logistic_regression_output.txt logistic_regression() (never run before)
*   D  normality_test_output.txt      normality_test() (EXAMINE)
*   E  partial_cor_output.txt         partial_cor() (PARTIAL CORR)
*   F  multiple_response_output.txt   multiple_response() (MULT RESPONSE)
*   G  reliability_omega_output.txt   McDonald's omega in reliability()
*
* The file sets English output and a decimal point, as in all existing
* reference outputs (a German SPSS would otherwise print German labels and
* decimal commas).
* =============================================================================.

SET OLANG=ENGLISH.
SET DECIMAL=DOT.

GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.

* --- Derived variables used below -----------------------------------------.
* gender: 1 = Male, 2 = Female; region: 1 = East, 2 = West.
* w_wide = 0.35 + MOD(id, 10) * 0.30 -> 0.35 ... 3.05 (never x.5). It
* separates "weights ignored" (N = cases), "rounded per case" (N =
* sum(RND(w))) and "frequency weights" (N = sum(w)); sampling_weight
* (0.70-1.40, every case rounds to 1) cannot tell these apart.
* Rebuild in R: survey_data$w_wide <- 0.35 + (survey_data$id %% 10) * 0.30
COMPUTE w_wide = 0.35 + MOD(id, 10) * 0.30.
VARIABLE LABELS w_wide 'Wide-range test weight (0.35-3.05)'.
COMPUTE w_rnd = RND(w_wide).
RECODE gender (2=1)(1=0) INTO female.
VARIABLE LABELS female 'Female (0=Male, 1=Female)'.
RECODE region (1=1)(2=0) INTO east.
RECODE life_satisfaction (1 thru 3=0)(4 thru 5=1) INTO high_satisfaction.
VARIABLE LABELS high_satisfaction 'High Life Satisfaction (0=No, 1=Yes)'.
VALUE LABELS high_satisfaction 0 'Low' 1 'High'.
RECODE trust_government (1 thru 3=0)(4 thru 5=1) INTO trust_gov_high.
RECODE trust_media (1 thru 3=0)(4 thru 5=1) INTO trust_media_high.
RECODE trust_science (1 thru 3=0)(4 thru 5=1) INTO trust_sci_high.
* multiple_response() example set (0/1, missing propagated).
COMPUTE gov = (trust_government >= 4).
COMPUTE media = (trust_media >= 4).
COMPUTE science = (trust_science >= 4).
* Education dummies for REGRESSION (SPSS treats predictors as scale).
RECODE education (2=1)(ELSE=0) INTO edu_d2.
RECODE education (3=1)(ELSE=0) INTO edu_d3.
RECODE education (4=1)(ELSE=0) INTO edu_d4.
COMPUTE original_order = $CASENUM.
EXECUTE.

* =============================================================================.
* PART A: WEIGHT BY semantics per procedure -> Phase 3 (rank tests
* SPSS-exact, UNIANOVA via WEIGHT BY, Hosmer-Lemeshow ties, NONPAR CORR)
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/weights_parity_output.txt'
  /TAG='weights'.

* Control: the three N definitions, computed by SPSS itself.
COMPUTE w_rnd = RND(w_wide).
EXECUTE.
TITLE '=========== CONTROL: sum(w_wide), sum(RND(w_wide)) ==========='.
WEIGHT OFF.
DESCRIPTIVES VARIABLES=w_wide w_rnd /STATISTICS=SUM MEAN.

* =============================================================================.
* SECTION 1: FREQUENCIES / DESCRIPTIVES  -> describe(), frequency(), w_*()
* =============================================================================.
WEIGHT BY w_wide.
TITLE '=========== S1a: FREQUENCIES age (w_wide) ==========='.
FREQUENCIES VARIABLES=age
  /FORMAT=NOTABLE
  /STATISTICS=MEAN STDDEV SEMEAN MEDIAN VARIANCE SKEWNESS KURTOSIS.
TITLE '=========== S1b: FREQUENCIES education (w_wide) ==========='.
FREQUENCIES VARIABLES=education.
TITLE '=========== S1c: DESCRIPTIVES age income (w_wide) ==========='.
DESCRIPTIVES VARIABLES=age income /STATISTICS=MEAN STDDEV MIN MAX.

* =============================================================================.
* SECTION 2: CROSSTABS -> crosstab(), chi_square(), phi(), cramers_v()
* Default /COUNT ROUND CELL vs ASIS; Phi/V with the 2x2 continuity row.
* =============================================================================.
TITLE '=========== S2a: CROSSTABS education BY gender, ROUND CELL (w_wide) ==========='.
CROSSTABS /TABLES=education BY gender
  /CELLS=COUNT ROW COLUMN TOTAL
  /STATISTICS=CHISQ PHI GAMMA
  /COUNT ROUND CELL.
TITLE '=========== S2b: CROSSTABS education BY gender, ASIS (w_wide) ==========='.
CROSSTABS /TABLES=education BY gender
  /CELLS=COUNT ROW COLUMN TOTAL
  /STATISTICS=CHISQ PHI
  /COUNT ASIS.
TITLE '=========== S2c: CROSSTABS gender BY region 2x2 (sampling_weight) ==========='.
WEIGHT BY sampling_weight.
CROSSTABS /TABLES=gender BY region
  /CELLS=COUNT ROW COLUMN TOTAL
  /STATISTICS=CHISQ PHI.
WEIGHT BY w_wide.
TITLE '=========== S2d: CROSSTABS gender BY region 2x2 (w_wide; Fisher exact) ==========='.
CROSSTABS /TABLES=gender BY region
  /CELLS=COUNT
  /STATISTICS=CHISQ PHI.

* =============================================================================.
* SECTION 3: NPAR TESTS -> mann_whitney(), kruskal_wallis(), wilcoxon_test(),
* friedman_test(), binomial_test(), chisq_gof(), mcnemar_test()
* The Ranks / Frequencies tables reveal how SPSS applies the weights.
* =============================================================================.
TITLE '=========== S3a: M-W life_satisfaction BY gender (w_wide) ==========='.
NPAR TESTS /M-W=life_satisfaction BY gender(1 2) /MISSING ANALYSIS.
TITLE '=========== S3b: K-W life_satisfaction BY education (w_wide) ==========='.
NPAR TESTS /K-W=life_satisfaction BY education(1 4) /MISSING ANALYSIS.
TITLE '=========== S3c: WILCOXON trust_government WITH trust_media (w_wide) ==========='.
NPAR TESTS /WILCOXON=trust_government WITH trust_media (PAIRED) /MISSING ANALYSIS.
TITLE '=========== S3d: FRIEDMAN trust items (w_wide) ==========='.
NPAR TESTS /FRIEDMAN=trust_government trust_media trust_science /MISSING LISTWISE.
TITLE '=========== S3e: BINOMIAL female (w_wide) ==========='.
NPAR TESTS /BINOMIAL (0.50)=female /MISSING ANALYSIS.
TITLE '=========== S3f: CHISQUARE education EQUAL (w_wide) ==========='.
NPAR TESTS /CHISQUARE=education /EXPECTED=EQUAL /MISSING ANALYSIS.
TITLE '=========== S3g: MCNEMAR trust_gov_high WITH trust_media_high (w_wide) ==========='.
NPAR TESTS /MCNEMAR=trust_gov_high WITH trust_media_high (PAIRED) /MISSING ANALYSIS.

* =============================================================================.
* SECTION 4: ONEWAY / T-TEST -> oneway_anova(), tukey_test(), t_test(),
* levene_test()   (WELCH df with decimals; POSTHOC sign convention)
* =============================================================================.
TITLE '=========== S4a: ONEWAY life_satisfaction BY education (w_wide) ==========='.
ONEWAY life_satisfaction BY education
  /STATISTICS DESCRIPTIVES HOMOGENEITY WELCH
  /POSTHOC=TUKEY ALPHA(0.05)
  /MISSING ANALYSIS.
TITLE '=========== S4b: T-TEST life_satisfaction BY gender (w_wide) ==========='.
T-TEST GROUPS=gender(1 2) /VARIABLES=life_satisfaction /CRITERIA=CI(.95).

* =============================================================================.
* SECTION 5: UNIANOVA with WEIGHT BY -> factorial_anova(), ancova()
* Same designs as factorial_anova.sps / ancova.sps Test 2 (which used
* /REGWGT), now with a global WEIGHT BY as an SPSS user runs them.
* =============================================================================.
WEIGHT BY sampling_weight.
TITLE '=========== S5a: UNIANOVA life_satisfaction BY gender region (WEIGHT BY sampling_weight) ==========='.
UNIANOVA life_satisfaction BY gender region
  /METHOD=SSTYPE(3)
  /INTERCEPT=INCLUDE
  /PRINT=DESCRIPTIVE ETASQ HOMOGENEITY
  /CRITERIA=ALPHA(.05)
  /DESIGN=gender region gender*region.
TITLE '=========== S5b: UNIANOVA income BY gender education (WEIGHT BY sampling_weight) ==========='.
UNIANOVA income BY gender education
  /METHOD=SSTYPE(3)
  /INTERCEPT=INCLUDE
  /PRINT=DESCRIPTIVE ETASQ HOMOGENEITY
  /CRITERIA=ALPHA(.05)
  /DESIGN=gender education gender*education.
TITLE '=========== S5c: UNIANOVA income BY education WITH age (WEIGHT BY sampling_weight) ==========='.
UNIANOVA income BY education WITH age
  /METHOD=SSTYPE(3)
  /INTERCEPT=INCLUDE
  /PRINT=DESCRIPTIVE ETASQ HOMOGENEITY PARAMETER
  /EMMEANS=TABLES(education) WITH(age=MEAN)
  /CRITERIA=ALPHA(.05)
  /DESIGN=age education.
WEIGHT BY w_wide.
TITLE '=========== S5d: UNIANOVA life_satisfaction BY gender region (w_wide) ==========='.
UNIANOVA life_satisfaction BY gender region
  /METHOD=SSTYPE(3)
  /INTERCEPT=INCLUDE
  /PRINT=DESCRIPTIVE ETASQ HOMOGENEITY
  /CRITERIA=ALPHA(.05)
  /DESIGN=gender region gender*region.
TITLE '=========== S5e: UNIANOVA income BY education WITH age (w_wide) ==========='.
UNIANOVA income BY education WITH age
  /METHOD=SSTYPE(3)
  /INTERCEPT=INCLUDE
  /PRINT=DESCRIPTIVE ETASQ HOMOGENEITY PARAMETER
  /EMMEANS=TABLES(education) WITH(age=MEAN)
  /CRITERIA=ALPHA(.05)
  /DESIGN=age education.

* =============================================================================.
* SECTION 6: REGRESSION / LOGISTIC -> linear_regression(), logistic_regression()
* S6c/S6d: categorical-only model (4 covariate patterns) for the
* Hosmer-Lemeshow grouping with tied probabilities (unweighted and weighted).
* =============================================================================.
TITLE '=========== S6a: REGRESSION life_satisfaction ON age income (w_wide) ==========='.
REGRESSION /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL
  /DEPENDENT life_satisfaction /METHOD=ENTER age income.
TITLE '=========== S6b: LOGISTIC high_satisfaction ON age income (w_wide) ==========='.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age income
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).
WEIGHT OFF.
TITLE '=========== S6c: LOGISTIC high_satisfaction ON female east (unweighted, HL ties) ==========='.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER female east
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).
WEIGHT BY sampling_weight.
TITLE '=========== S6d: LOGISTIC high_satisfaction ON female east (sampling_weight, HL ties) ==========='.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER female east
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).
WEIGHT BY w_wide.

* =============================================================================.
* SECTION 7: CORRELATIONS / NONPAR CORR -> pearson_cor(), spearman_rho(),
* kendall_tau()  (N in the tables; whether NONPAR CORR applies the weights)
* =============================================================================.
TITLE '=========== S7a: CORRELATIONS age income life_satisfaction (w_wide) ==========='.
CORRELATIONS /VARIABLES=age income life_satisfaction
  /PRINT=TWOTAIL NOSIG /MISSING=PAIRWISE.
TITLE '=========== S7b: NONPAR CORR age income life_satisfaction (w_wide) ==========='.
NONPAR CORR /VARIABLES=age income life_satisfaction
  /PRINT=BOTH TWOTAIL NOSIG /MISSING=PAIRWISE.

* =============================================================================.
* SECTION 8: MULT RESPONSE / RELIABILITY -> multiple_response(), reliability()
* =============================================================================.
TITLE '=========== S8a: MULT RESPONSE trust highs (w_wide) ==========='.
MULT RESPONSE GROUPS=$trust 'High trust' (trust_gov_high trust_media_high trust_sci_high (1))
  /FREQUENCIES=$trust.
TITLE '=========== S8b: RELIABILITY trust items (w_wide) ==========='.
RELIABILITY /VARIABLES=trust_government trust_media trust_science
  /SCALE('trust') ALL /MODEL=ALPHA /SUMMARY=TOTAL.

WEIGHT OFF.
OMSEND TAG=['weights'].

* =============================================================================.
* PART B: unweighted reference gaps (audit 2026-09-30, open items of 0.6.4 /
* 0.7.0): Levene k > 2, T-TEST group statistics / effect sizes, REGRESSION
* CI + collinearity, Fisher 1-sided, adjusted residuals, tied Kendall,
* weighted regression with a categorical predictor, small-sample M-W.
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/reference_gaps_output.txt'
  /TAG='gaps'.

WEIGHT OFF.
TITLE '=========== S9a: ONEWAY life_satisfaction BY education (Levene k = 4, Brown-Forsythe) ==========='.
ONEWAY life_satisfaction BY education
  /STATISTICS DESCRIPTIVES HOMOGENEITY BROWNFORSYTHE WELCH
  /MISSING ANALYSIS.
TITLE '=========== S9b: T-TEST life_satisfaction income BY gender (group statistics, Levene, effect sizes) ==========='.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.95).
TITLE '=========== S9c: REGRESSION life_satisfaction ON age income (CI, tolerance/VIF) ==========='.
REGRESSION /DESCRIPTIVES MEAN STDDEV N
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age income.
TITLE '=========== S9d: CROSSTABS gender BY region (Fisher 1-sided, adjusted residuals) ==========='.
CROSSTABS /TABLES=gender BY region
  /CELLS=COUNT EXPECTED ASRESID
  /STATISTICS=CHISQ PHI.
TITLE '=========== S9e: FREQUENCIES education (weighted, Valid/Missing percentages) ==========='.
WEIGHT BY sampling_weight.
FREQUENCIES VARIABLES=education life_satisfaction.

WEIGHT BY sampling_weight.
TITLE '=========== G1: CROSSTABS gender BY region (sampling_weight, ROUND CELL, adjusted residuals) ==========='.
CROSSTABS /TABLES=gender BY region
  /CELLS=COUNT EXPECTED ASRESID
  /COUNT ROUND CELL.
TITLE '=========== G2: REGRESSION life_satisfaction ON age + education dummies (sampling_weight) ==========='.
REGRESSION /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age edu_d2 edu_d3 edu_d4.
WEIGHT OFF.
TITLE '=========== G3: REGRESSION life_satisfaction ON age income trust_government (collinearity) ==========='.
REGRESSION /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age income trust_government.
TITLE '=========== G4: NONPAR CORR Kendall with heavy ties (female education trust_government) ==========='.
NONPAR CORR /VARIABLES=female education trust_government
  /PRINT=KENDALL TWOTAIL SIG
  /MISSING=PAIRWISE.
TITLE '=========== G5: M-W life_satisfaction BY gender, first 16 cases (small sample) ==========='.
TEMPORARY.
SELECT IF (id <= 16).
NPAR TESTS /M-W=life_satisfaction BY gender(1 2)
  /STATISTICS=DESCRIPTIVES.

OMSEND TAG=['gaps'].

* =============================================================================.
* PART C: logistic_regression() - tests/spss_reference/syntax/
* logistic_regression.sps (corrected gender recode; never run before)
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/logistic_regression_output.txt'
  /TAG='logistic'.

TITLE '=========== UNWEIGHTED / UNGROUPED ==========='.

TITLE '=========== Test 1a ==========='.

* Test 1a: Bivariate logistic regression - high_satisfaction ~ age
SUBTITLE 'Logistic Regression: high_satisfaction ~ age (unweighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 1b ==========='.

* Test 1b: Multiple logistic regression - high_satisfaction ~ trust items
SUBTITLE 'Logistic Regression: high_satisfaction ~ trust items (unweighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER trust_government trust_media trust_science
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 1c ==========='.

* Test 1c: Multiple logistic regression - high_satisfaction ~ 4 diverse predictors
SUBTITLE 'Logistic Regression: high_satisfaction ~ 4 predictors (unweighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age income environmental_concern political_orientation
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 1d ==========='.

* Test 1d: Different DV - female ~ age + income + education
SUBTITLE 'Logistic Regression: female ~ age + income + education (unweighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES female
  /METHOD=ENTER age income education
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

* ============================================================================.
* TEST 2: WEIGHTED / UNGROUPED
* ============================================================================.

TITLE '=========== WEIGHTED / UNGROUPED ==========='.

WEIGHT BY sampling_weight.

TITLE '=========== Test 2a ==========='.

* Test 2a: Bivariate logistic regression (weighted)
SUBTITLE 'Logistic Regression: high_satisfaction ~ age (weighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 2b ==========='.

* Test 2b: Multiple logistic regression - trust items (weighted)
SUBTITLE 'Logistic Regression: high_satisfaction ~ trust items (weighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER trust_government trust_media trust_science
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 2c ==========='.

* Test 2c: Multiple logistic regression - 4 predictors (weighted)
SUBTITLE 'Logistic Regression: high_satisfaction ~ 4 predictors (weighted, ungrouped)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age income environmental_concern political_orientation
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

WEIGHT OFF.

* ============================================================================.
* TEST 3: UNWEIGHTED / GROUPED
* ============================================================================.

TITLE '=========== UNWEIGHTED / GROUPED ==========='.

SORT CASES BY region.
SPLIT FILE BY region.

TITLE '=========== Test 3a ==========='.

* Test 3a: Bivariate logistic regression (grouped by region)
SUBTITLE 'Logistic Regression: high_satisfaction ~ age (unweighted, grouped by region)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 3b ==========='.

* Test 3b: Multiple logistic regression - trust items (grouped by region)
SUBTITLE 'Logistic Regression: high_satisfaction ~ trust items (unweighted, grouped by region)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER trust_government trust_media trust_science
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

* ============================================================================.
* TEST 4: WEIGHTED / GROUPED
* ============================================================================.

TITLE '=========== WEIGHTED / GROUPED ==========='.

WEIGHT BY sampling_weight.

TITLE '=========== Test 4a ==========='.

* Test 4a: Bivariate logistic regression (weighted, grouped by region)
SUBTITLE 'Logistic Regression: high_satisfaction ~ age (weighted, grouped by region)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER age
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

TITLE '=========== Test 4b ==========='.

* Test 4b: Multiple logistic regression - trust items (weighted, grouped by region)
SUBTITLE 'Logistic Regression: high_satisfaction ~ trust items (weighted, grouped by region)'.
LOGISTIC REGRESSION VARIABLES high_satisfaction
  /METHOD=ENTER trust_government trust_media trust_science
  /PRINT=GOODFIT CI(95)
  /CRITERIA=PIN(.05) POUT(.10) ITERATE(20) CUT(.5).

WEIGHT OFF.
SPLIT FILE OFF.
SORT CASES BY original_order.

OMSEND TAG=['logistic'].

* =============================================================================.
* PART D: normality_test() - EXAMINE Tests of Normality (K-S Lilliefors, S-W)
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/normality_test_output.txt'
  /TAG='normality'.

WEIGHT OFF.
TITLE '=========== N1: EXAMINE age income life_satisfaction ==========='.
EXAMINE VARIABLES=age income life_satisfaction
  /PLOT NPPLOT
  /STATISTICS NONE
  /NOTOTAL.
TITLE '=========== N2: EXAMINE age income BY gender ==========='.
EXAMINE VARIABLES=age income BY gender
  /PLOT NPPLOT
  /STATISTICS NONE
  /NOTOTAL.

OMSEND TAG=['normality'].

* =============================================================================.
* PART E: partial_cor() - PARTIAL CORR
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/partial_cor_output.txt'
  /TAG='partial'.

WEIGHT OFF.
TITLE '=========== P1: PARTIAL CORR life_satisfaction income BY age ==========='.
PARTIAL CORR /VARIABLES=life_satisfaction income BY age
  /SIGNIFICANCE=TWOTAIL
  /STATISTICS=CORR
  /MISSING=LISTWISE.
TITLE '=========== P2: PARTIAL CORR trust items BY age political_orientation ==========='.
PARTIAL CORR /VARIABLES=trust_government trust_media trust_science BY age political_orientation
  /SIGNIFICANCE=TWOTAIL
  /STATISTICS=CORR
  /MISSING=LISTWISE.
WEIGHT BY sampling_weight.
TITLE '=========== P3: PARTIAL CORR life_satisfaction income BY age (sampling_weight) ==========='.
PARTIAL CORR /VARIABLES=life_satisfaction income BY age
  /SIGNIFICANCE=TWOTAIL
  /MISSING=LISTWISE.
WEIGHT OFF.

OMSEND TAG=['partial'].

* =============================================================================.
* PART F: multiple_response() - MULT RESPONSE (dichotomy set gov media science)
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/multiple_response_output.txt'
  /TAG='mresponse'.

WEIGHT OFF.
TITLE '=========== M1: MULT RESPONSE frequencies ==========='.
MULT RESPONSE GROUPS=$trust 'High trust' (gov media science (1))
  /FREQUENCIES=$trust.
TITLE '=========== M2: MULT RESPONSE BY gender (% of cases) ==========='.
MULT RESPONSE GROUPS=$trust 'High trust' (gov media science (1))
  /VARIABLES=gender(1 2)
  /TABLES=$trust BY gender
  /CELLS=COUNT COLUMN
  /BASE=CASES.
WEIGHT BY sampling_weight.
TITLE '=========== M3: MULT RESPONSE frequencies (sampling_weight) ==========='.
MULT RESPONSE GROUPS=$trust 'High trust' (gov media science (1))
  /FREQUENCIES=$trust.
WEIGHT OFF.

OMSEND TAG=['mresponse'].

* =============================================================================.
* PART G: McDonald's omega - RELIABILITY /MODEL=OMEGA (SPSS 27+).
* If SPSS rejects /MODEL=OMEGA: Analyze > Scale > Reliability Analysis,
* Model "Omega", Paste - and tell Claude the pasted syntax.
* Expected mariposa values (one-factor ML omega): trust3 .0475, trust3_w
* .0526; mixed4/mixed4_w are now NA in mariposa (Heywood case, 0.7.4).
* If SPSS differs, it probably uses another one-factor estimator (not a
* bug to force away).
* NOTE (2026-11-03): these runs cannot tell the omega DENOMINATOR apart
* (3 items = just-identified; mixed4 = Heywood). The decisive run is
* tests/spss_reference/syntax/reliability_omega.sps on omega_check.sav;
* see .claude/BACKLOG.md "Omega denominator".
* =============================================================================.
OMS /DESTINATION FORMAT=TEXT
  OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/reliability_omega_output.txt'
  /TAG='omega'.

WEIGHT OFF.
TITLE '=========== O1: RELIABILITY OMEGA trust items ==========='.
RELIABILITY /VARIABLES=trust_government trust_media trust_science
  /SCALE('trust3') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE CORR
  /SUMMARY=TOTAL.
WEIGHT BY sampling_weight.
TITLE '=========== O2: RELIABILITY OMEGA trust items (sampling_weight) ==========='.
RELIABILITY /VARIABLES=trust_government trust_media trust_science
  /SCALE('trust3_w') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE CORR
  /SUMMARY=TOTAL.
WEIGHT OFF.
TITLE '=========== O3: RELIABILITY OMEGA trust items + life_satisfaction ==========='.
RELIABILITY /VARIABLES=trust_government trust_media trust_science life_satisfaction
  /SCALE('mixed4') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE CORR
  /SUMMARY=TOTAL.
WEIGHT BY sampling_weight.
TITLE '=========== O4: RELIABILITY OMEGA trust items + life_satisfaction (sampling_weight) ==========='.
RELIABILITY /VARIABLES=trust_government trust_media trust_science life_satisfaction
  /SCALE('mixed4_w') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE CORR
  /SUMMARY=TOTAL.
WEIGHT OFF.

OMSEND TAG=['omega'].

* End. Tell Claude that the output files are in tests/spss_reference/outputs/.
