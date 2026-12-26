* Encoding: UTF-8.
* Phase-0 reference run: complex samples (CSPLAN, CSDESCRIPTIVES, CSTABULATE with Rao-Scott tests, CSLOGISTIC, CSGLM, CSORDINAL) for a stratified and a stratified cluster design
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_complex_samples_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_output.txt'.

TITLE '=== CSPLAN: stratified design (stratum), weight sampling_weight, WR ==='.
!survey.
COMPUTE psu = MOD(id, 40) + 1.
EXECUTE.
CSPLAN ANALYSIS
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /PLANVARS ANALYSISWEIGHT=sampling_weight
  /PRINT PLAN
  /DESIGN STRATA=stratum
  /ESTIMATOR TYPE=WR.
CSPLAN ANALYSIS
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /PLANVARS ANALYSISWEIGHT=sampling_weight
  /PRINT PLAN
  /DESIGN STRATA=stratum CLUSTER=psu
  /ESTIMATOR TYPE=WR.
TITLE '=== COMPLEX SAMPLES analyses, design: strata ==='.
CSDESCRIPTIVES
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /SUMMARY VARIABLES=age income life_satisfaction
  /MEAN
  /SUM
  /STATISTICS SE CIN(95) COUNT POPSIZE DEFF DEFFSQRT CV
  /SUBPOP TABLE=region
  /MISSING SCOPE=ANALYSIS CLASSMISSING=EXCLUDE.
CSDESCRIPTIVES
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /RATIO NUMERATOR=income DENOMINATOR=age
  /STATISTICS SE CIN(95) DEFF.
CSTABULATE
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /TABLES VARIABLES=education BY gender
  /CELLS POPSIZE ROWPCT COLPCT TABLEPCT
  /STATISTICS SE CIN(95) DEFF COUNT
  /TEST INDEPENDENCE.
CSTABULATE
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /TABLES VARIABLES=education employment
  /CELLS POPSIZE TABLEPCT
  /STATISTICS SE CIN(95) DEFF DEFFSQRT CV COUNT
  /TEST HOMOGENEITY.
CSLOGISTIC zufrieden(HIGH) BY female WITH age income
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /MODEL female age income
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER EXP SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /ODDSRATIOS FACTOR=[female]
  /MISSING CLASSMISSING=EXCLUDE
  /PRINT SUMMARY CLASSTABLE VARIABLEINFO SAMPLEINFO.
CSGLM life_satisfaction BY education WITH age
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /MODEL education age
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /EMMEANS TABLES=education COMPARE CONTRAST=SIMPLE
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.
CSORDINAL life_satisfaction (ASCENDING) BY female WITH age income
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_strata.csaplan'
  /LINK FUNCTION=LOGIT
  /MODEL female age income
  /STATISTICS PARAMETER SE CINTERVAL DEFF TTEST
  /TEST TYPE=F PADJUST=LSD
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.

TITLE '=== COMPLEX SAMPLES analyses, design: strata + clusters ==='.
CSDESCRIPTIVES
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /SUMMARY VARIABLES=age income life_satisfaction
  /MEAN
  /SUM
  /STATISTICS SE CIN(95) COUNT POPSIZE DEFF DEFFSQRT CV
  /SUBPOP TABLE=region
  /MISSING SCOPE=ANALYSIS CLASSMISSING=EXCLUDE.
CSDESCRIPTIVES
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /RATIO NUMERATOR=income DENOMINATOR=age
  /STATISTICS SE CIN(95) DEFF.
CSTABULATE
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /TABLES VARIABLES=education BY gender
  /CELLS POPSIZE ROWPCT COLPCT TABLEPCT
  /STATISTICS SE CIN(95) DEFF COUNT
  /TEST INDEPENDENCE.
CSTABULATE
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /TABLES VARIABLES=education employment
  /CELLS POPSIZE TABLEPCT
  /STATISTICS SE CIN(95) DEFF DEFFSQRT CV COUNT
  /TEST HOMOGENEITY.
CSLOGISTIC zufrieden(HIGH) BY female WITH age income
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /MODEL female age income
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER EXP SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /ODDSRATIOS FACTOR=[female]
  /MISSING CLASSMISSING=EXCLUDE
  /PRINT SUMMARY CLASSTABLE VARIABLEINFO SAMPLEINFO.
CSGLM life_satisfaction BY education WITH age
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /MODEL education age
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /EMMEANS TABLES=education COMPARE CONTRAST=SIMPLE
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.
CSORDINAL life_satisfaction (ASCENDING) BY female WITH age income
  /PLAN FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_complex_samples_cluster.csaplan'
  /LINK FUNCTION=LOGIT
  /MODEL female age income
  /STATISTICS PARAMETER SE CINTERVAL DEFF TTEST
  /TEST TYPE=F PADJUST=LSD
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.


OMSEND.
EXECUTE.
