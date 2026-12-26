* Encoding: UTF-8.
* Phase-0 reference run: linear regression: blocks, R-square change, part and partial correlations, collinearity diagnostics, residuals, casewise diagnostics, saved values, stepwise methods, moderation
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_regression_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_regression_output.txt'.

TITLE '=== REGRESSION UNWEIGHTED ==='.
!survey.
REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED)
  /SAVE PRED(pred) ZPRED(zpred) ADJPRED(adjpred) SEPRED(sepred) RESID(res)
    ZRESID(zres) SRESID(sres) DRESID(dres) SDRESID(sdres) MAHAL(mahal) COOK(cook)
    LEVER(lever) DFBETA(dfb) SDBETA(sdb) DFFIT(dffit) SDFIT(sdfit) COVRATIO(covr)
    MCIN ICIN.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_regression_saved_unweighted.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== REGRESSION WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED)
  /SAVE PRED(pred) ZPRED(zpred) ADJPRED(adjpred) SEPRED(sepred) RESID(res)
    ZRESID(zres) SRESID(sres) DRESID(dres) SDRESID(sdres) MAHAL(mahal) COOK(cook)
    LEVER(lever) DFBETA(dfb) SDBETA(sdb) DFFIT(dffit) SDFIT(sdfit) COVRATIO(covr)
    MCIN ICIN.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_regression_saved_weighted_sampling_weight.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== REGRESSION WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED)
  /SAVE PRED(pred) ZPRED(zpred) ADJPRED(adjpred) SEPRED(sepred) RESID(res)
    ZRESID(zres) SRESID(sres) DRESID(dres) SDRESID(sdres) MAHAL(mahal) COOK(cook)
    LEVER(lever) DFBETA(dfb) SDBETA(sdb) DFFIT(dffit) SDFIT(sdfit) COVRATIO(covr)
    MCIN ICIN.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_regression_saved_weighted_w_wide.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== REGRESSION GROUPED region UNWEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED).
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== REGRESSION GROUPED region WEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
WEIGHT BY sampling_weight.
REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED).
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== REGRESSION STEPWISE (unweighted) ==='.
!survey.
REGRESSION
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=STEPWISE age female income edu_basic edu_inter edu_acad political_orientation trust_science.

TITLE '=== REGRESSION FORWARD (unweighted) ==='.
!survey.
REGRESSION
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=FORWARD age female income edu_basic edu_inter edu_acad political_orientation trust_science.

TITLE '=== REGRESSION BACKWARD (unweighted) ==='.
!survey.
REGRESSION
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=BACKWARD age female income edu_basic edu_inter edu_acad political_orientation trust_science.

TITLE '=== REGRESSION REMOVE block and PAIRWISE missing (unweighted) ==='.
!survey.
REGRESSION
  /MISSING PAIRWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female income edu_basic edu_inter edu_acad
  /METHOD=REMOVE edu_basic edu_inter edu_acad.

TITLE '=== REGRESSION MEANSUBSTITUTION (unweighted) ==='.
!survey.
REGRESSION
  /MISSING MEANSUBSTITUTION
  /STATISTICS COEFF R ANOVA
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female income.

TITLE '=== MODERATION: centred interaction income x age (unweighted and weighted) ==='.
!survey.
AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=
  /m_income=MEAN(income) /m_age=MEAN(age).
COMPUTE c_income = income - m_income.
COMPUTE c_age = age - m_age.
COMPUTE c_inc_x_age = c_income * c_age.
COMPUTE inc_x_female = c_income * female.
REGRESSION
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE COLLIN TOL ZPP
  /DEPENDENT life_satisfaction
  /METHOD=ENTER c_income c_age female
  /METHOD=ENTER c_inc_x_age inc_x_female.
WEIGHT BY sampling_weight.
REGRESSION
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE COLLIN TOL ZPP
  /DEPENDENT life_satisfaction
  /METHOD=ENTER c_income c_age female
  /METHOD=ENTER c_inc_x_age inc_x_female.
WEIGHT OFF.

TITLE '=== GLM with categorical predictor and interaction (unweighted) ==='.
!survey.
UNIANOVA life_satisfaction BY education WITH income
  /METHOD=SSTYPE(3)
  /PRINT=PARAMETER ETASQ DESCRIPTIVE
  /EMMEANS=TABLES(education) WITH(income=MEAN) COMPARE ADJ(BONFERRONI)
  /DESIGN=income education income*education.

OMSEND.
EXECUTE.
