* Encoding: UTF-8.
* Phase-0 reference run: generalized linear models (GENLIN: Poisson, negative binomial, gamma, binomial, robust standard errors), linear mixed models (MIXED: random intercept and slope, AR(1) residuals) and custom tables (CTABLES with significance tests)
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_models_extra_saved_*.sav in full precision.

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

DEFINE !long ()
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/longitudinal_data.sav'.
!ENDDEFINE.

OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_models_extra_output.txt'.

TITLE '=== GENLIN Poisson and negative binomial: number of high-trust items ==='.
!survey.
COUNT n_trust_hi = trust_government trust_media trust_science (4 THRU 5).
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=1 COVB=MODEL MAXITERATIONS=100 CILEVEL=95 LIKELIHOOD=FULL
  /PRINT CPS DESCRIPTIVES MODELINFO FIT SUMMARY SOLUTION (EXPONENTIATED)
  /SAVE MEANPRED XBPRED PEARSONRESID DEVIANCERESID.
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=NEGBIN(MLE) LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=1 COVB=MODEL MAXITERATIONS=100 CILEVEL=95 LIKELIHOOD=FULL
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=DEVIANCE COVB=ROBUST CILEVEL=95
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
WEIGHT BY sampling_weight.
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
WEIGHT OFF.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_models_extra_saved_genlin.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.

TITLE '=== GENLIN Gamma (log link) for income and binomial logit for zufrieden ==='.
!survey.
GENLIN income BY female (ORDER=ASCENDING) WITH age
  /MODEL female age INTERCEPT=YES DISTRIBUTION=GAMMA LINK=LOG
  /CRITERIA SCALE=MLE COVB=MODEL CILEVEL=95
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
GENLIN zufrieden (REFERENCE=FIRST) BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=BINOMIAL LINK=LOGIT
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).

TITLE '=== MIXED random intercept and random slope (longitudinal_data, long format) ==='.
!long.
MIXED outcome_score BY group time WITH time_numeric
  /CRITERIA=CIN(95) MXITER(100) MXSTEP(10) SCORING(1) SINGULAR(0.000000000001) HCONVERGE(0, ABSOLUTE) LCONVERGE(0, ABSOLUTE) PCONVERGE(0.000001, ABSOLUTE)
  /FIXED=group time group*time | SSTYPE(3)
  /METHOD=REML
  /PRINT=DESCRIPTIVES G SOLUTION TESTCOV
  /RANDOM=INTERCEPT | SUBJECT(subject_id) COVTYPE(VC)
  /EMMEANS=TABLES(group*time) COMPARE(time) ADJ(BONFERRONI).
MIXED outcome_score BY group WITH time_numeric
  /FIXED=group time_numeric group*time_numeric | SSTYPE(3)
  /METHOD=ML
  /PRINT=G SOLUTION TESTCOV
  /RANDOM=INTERCEPT time_numeric | SUBJECT(subject_id) COVTYPE(UN).
MIXED outcome_score BY group time
  /FIXED=group time group*time | SSTYPE(3)
  /METHOD=REML
  /PRINT=SOLUTION R
  /REPEATED=time | SUBJECT(subject_id) COVTYPE(AR1).

TITLE '=== CTABLES weighted report table (survey) ==='.
!survey.
WEIGHT BY sampling_weight.
CTABLES
  /VLABELS VARIABLES=education gender life_satisfaction DISPLAY=LABEL
  /TABLE education [C][COUNT F40.0, ROWPCT.COUNT PCT40.1] BY gender [C]
  /CATEGORIES VARIABLES=education gender ORDER=A KEY=VALUE EMPTY=INCLUDE TOTAL=YES POSITION=AFTER
  /SIGTEST TYPE=CHISQUARE ALPHA=0.05 INCLUDEMRSETS=YES CATEGORIES=ALLVISIBLE
  /COMPARETEST TYPE=PROP ALPHA=0.05 ADJUST=BONFERRONI ORIGIN=COLUMN INCLUDEMRSETS=YES CATEGORIES=ALLVISIBLE MERGE=NO STYLE=SIMPLE SHOWSIG=NO.
CTABLES
  /TABLE education [C] BY life_satisfaction [S][MEAN F40.3, STDDEV F40.3, VALIDN F40.0, MEDIAN F40.3]
  /CATEGORIES VARIABLES=education ORDER=A KEY=VALUE EMPTY=INCLUDE TOTAL=YES.
WEIGHT OFF.

OMSEND.
EXECUTE.
