* Encoding: UTF-8.
* Phase-0 reference run: correlations with confidence intervals (CORRELATIONS /CI, NONPAR CORR /CI), one-tailed tests, cross-products and covariances
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_correlations_ci_saved_*.sav in full precision.

SET OLANG=ENGLISH DECIMAL=DOT WIDTH=255 PRINTBACK=NONE.

DEFINE !survey ()
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
* Wide spread of fractional case weights (as in weights_parity.sps).
COMPUTE w_wide = 0.35 + MOD(id, 10) * 0.30.
COMPUTE female = (gender = 2).
COMPUTE east = (region = 1).
COMPUTE edu_basic = (education = 1).
COMPUTE edu_inter = (education = 2).
COMPUTE edu_acad = (education = 3).
COMPUTE zufrieden = (life_satisfaction >= 4).
COMPUTE trust_gov_hi = (trust_government >= 4).
COMPUTE trust_med_hi = (trust_media >= 4).
COMPUTE trust_sci_hi = (trust_science >= 4).
FORMATS w_wide (F8.2) female east edu_basic edu_inter edu_acad zufrieden
  trust_gov_hi trust_med_hi trust_sci_hi (F1.0).
VALUE LABELS female 0 'Male' 1 'Female' /east 0 'West' 1 'East'
  /zufrieden 0 'Not satisfied (1-3)' 1 'Satisfied (4-5)'.
EXECUTE.
!ENDDEFINE.

OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_correlations_ci_output.txt'.

TITLE '=== CORRELATIONS UNWEIGHTED ==='.
!survey.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /STATISTICS DESCRIPTIVES XPROD
  /MISSING=PAIRWISE.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=ONETAIL NOSIG FULL
  /MISSING=LISTWISE.
NONPAR CORR
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=BOTH TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /MISSING=PAIRWISE.
WEIGHT OFF.

TITLE '=== CORRELATIONS WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /STATISTICS DESCRIPTIVES XPROD
  /MISSING=PAIRWISE.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=ONETAIL NOSIG FULL
  /MISSING=LISTWISE.
NONPAR CORR
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=BOTH TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /MISSING=PAIRWISE.
WEIGHT OFF.

TITLE '=== CORRELATIONS WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /STATISTICS DESCRIPTIVES XPROD
  /MISSING=PAIRWISE.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=ONETAIL NOSIG FULL
  /MISSING=LISTWISE.
NONPAR CORR
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=BOTH TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /MISSING=PAIRWISE.
WEIGHT OFF.

TITLE '=== CORRELATIONS GROUPED region UNWEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /STATISTICS DESCRIPTIVES XPROD
  /MISSING=PAIRWISE.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=ONETAIL NOSIG FULL
  /MISSING=LISTWISE.
NONPAR CORR
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=BOTH TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /MISSING=PAIRWISE.
SPLIT FILE OFF.
WEIGHT OFF.


OMSEND.
EXECUTE.
