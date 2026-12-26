* Encoding: UTF-8.
* Phase-0 reference run: logistic regression: blocks, block 0, score tests, stepwise methods, casewise list, saved values, contrasts, ROC
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_logistic_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_logistic_output.txt'.

TITLE '=== LOGISTIC UNWEIGHTED ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female
  /METHOD=ENTER income education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5)
  /SAVE=PRED PGROUP COOK LEVER DFBETA RESID LRESID SRESID ZRESID DEV.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_logistic_saved_unweighted.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== LOGISTIC WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female
  /METHOD=ENTER income education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5)
  /SAVE=PRED PGROUP COOK LEVER DFBETA RESID LRESID SRESID ZRESID DEV.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_logistic_saved_weighted_sampling_weight.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== LOGISTIC WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female
  /METHOD=ENTER income education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5)
  /SAVE=PRED PGROUP COOK LEVER DFBETA RESID LRESID SRESID ZRESID DEV.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_logistic_saved_weighted_w_wide.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== LOGISTIC GROUPED region UNWEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female
  /METHOD=ENTER income education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== LOGISTIC FSTEP(LR) unweighted ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=FSTEP(LR) age female income education political_orientation trust_science
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
WEIGHT OFF.

TITLE '=== LOGISTIC FSTEP(COND) unweighted ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=FSTEP(COND) age female income education political_orientation trust_science
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
WEIGHT OFF.

TITLE '=== LOGISTIC FSTEP(WALD) unweighted ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=FSTEP(WALD) age female income education political_orientation trust_science
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
WEIGHT OFF.

TITLE '=== LOGISTIC BSTEP(LR) unweighted ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=BSTEP(LR) age female income education political_orientation trust_science
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
WEIGHT OFF.

TITLE '=== LOGISTIC BSTEP(WALD) unweighted ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=BSTEP(WALD) age female income education political_orientation trust_science
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5).
WEIGHT OFF.

TITLE '=== LOGISTIC other contrasts for education (unweighted) ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator(1)
  /PRINT=CI(95).
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age education
  /CATEGORICAL=education
  /CONTRAST (education)=Deviation
  /PRINT=CI(95).
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female income female*income
  /PRINT=CI(95).

TITLE '=== ROC curve of the predicted probability (unweighted) ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female income
  /SAVE=PRED.
ROC PRE_1 BY zufrieden (1)
  /PLOT=CURVE(REFERENCE)
  /PRINT=SE COORDINATES
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.
ROC income BY zufrieden (1)
  /PRINT=SE
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.

OMSEND.
EXECUTE.
