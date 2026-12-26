* Encoding: UTF-8.
* Phase-0 reference run: paired t-test (T-TEST PAIRS) and effect sizes with confidence intervals (/ES) for paired, independent and one-sample t-tests
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_paired_ttest_saved_*.sav in full precision.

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

DEFINE !wide ()
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/longitudinal_data_wide.sav'.
* Fractional and whole-number case weights for the repeated-measures runs.
COMPUTE w_frac = 0.5 + MOD(subject_id, 4) * 0.35.
COMPUTE w_int = 1 + MOD(subject_id, 3).
FORMATS w_frac (F8.2) w_int (F2.0).
EXECUTE.
!ENDDEFINE.

OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_paired_ttest_output.txt'.

TITLE '=== T-TEST UNWEIGHTED ==='.
!survey.
T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT OFF.

TITLE '=== T-TEST WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT OFF.

TITLE '=== T-TEST WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT OFF.

TITLE '=== T-TEST GROUPED region UNWEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== T-TEST GROUPED region WEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
WEIGHT BY sampling_weight.
T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== T-TEST PAIRS longitudinal wide (unweighted, weighted, by group) ==='.
!wide.
T-TEST PAIRS=score_T1 score_T1 score_T2 WITH score_T2 score_T4 score_T3 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT BY w_frac.
T-TEST PAIRS=score_T1 WITH score_T4 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT OFF.
SORT CASES BY group.
SPLIT FILE LAYERED BY group.
T-TEST PAIRS=score_T1 WITH score_T4 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
SPLIT FILE OFF.

OMSEND.
EXECUTE.
