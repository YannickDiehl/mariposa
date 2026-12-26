* Encoding: UTF-8.
* Phase-0 reference run: non-parametric tests not yet in mariposa (Cochran Q, Kendall's W, sign test, median test, runs, two-sample K-S, Jonckheere-Terpstra, Moses, Wald-Wolfowitz, one-sample K-S) and exact p-values (/METHOD=EXACT)
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_npar_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_npar_output.txt'.

TITLE '=== NPAR TESTS UNWEIGHTED ==='.
!survey.
NPAR TESTS
  /COCHRAN=trust_gov_hi trust_med_hi trust_sci_hi
  /KENDALL=trust_government trust_media trust_science
  /SIGN=trust_government WITH trust_media (PAIRED)
  /MEDIAN=life_satisfaction BY education(1 4)
  /RUNS(MEDIAN)=income
  /RUNS(MEAN)=income
  /K-S=life_satisfaction BY gender(1 2)
  /J-T=life_satisfaction BY education(1 4)
  /MOSES=life_satisfaction BY gender(1 2)
  /W-W=life_satisfaction BY gender(1 2)
  /K-S(NORMAL)=age
  /K-S(UNIFORM)=life_satisfaction
  /STATISTICS DESCRIPTIVES QUARTILES
  /MISSING ANALYSIS.
WEIGHT OFF.

TITLE '=== NPAR TESTS WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
NPAR TESTS
  /COCHRAN=trust_gov_hi trust_med_hi trust_sci_hi
  /KENDALL=trust_government trust_media trust_science
  /SIGN=trust_government WITH trust_media (PAIRED)
  /MEDIAN=life_satisfaction BY education(1 4)
  /RUNS(MEDIAN)=income
  /RUNS(MEAN)=income
  /K-S=life_satisfaction BY gender(1 2)
  /J-T=life_satisfaction BY education(1 4)
  /MOSES=life_satisfaction BY gender(1 2)
  /W-W=life_satisfaction BY gender(1 2)
  /K-S(NORMAL)=age
  /K-S(UNIFORM)=life_satisfaction
  /STATISTICS DESCRIPTIVES QUARTILES
  /MISSING ANALYSIS.
WEIGHT OFF.

TITLE '=== NPAR TESTS exact (small subsample id <= 40) ==='.
!survey.
SELECT IF (id <= 40).
NPAR TESTS
  /M-W=life_satisfaction BY gender(1 2)
  /WILCOXON=trust_government WITH trust_media (PAIRED)
  /SIGN=trust_government WITH trust_media (PAIRED)
  /K-W=life_satisfaction BY education(1 4)
  /FRIEDMAN=trust_government trust_media trust_science
  /COCHRAN=trust_gov_hi trust_med_hi trust_sci_hi
  /MCNEMAR=trust_gov_hi WITH trust_med_hi (PAIRED)
  /J-T=life_satisfaction BY education(1 4)
  /MISSING ANALYSIS
  /METHOD=EXACT TIMER(5).

OMSEND.
EXECUTE.
