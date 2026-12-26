* Encoding: UTF-8.
* Phase-0 reference run: reliability models beyond alpha (split-half, Guttman, parallel, strictly parallel), Tukey's nonadditivity, Hotelling's T-square, intraclass correlations (ICC, all models)
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_reliability_saved_*.sav in full precision.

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

DEFINE !omega ()
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/omega_check.sav'.
!ENDDEFINE.

OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_reliability_output.txt'.

TITLE '=== RELIABILITY omega_check items 1-4 ==='.
!omega.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=SPLIT
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=GUTTMAN
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=PARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=STRICTPARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=TUKEY HOTELLING ANOVA FRIEDMAN
  /SUMMARY=TOTAL.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=ANOVA COCHRAN.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(ONEWAY) CIN=95 TESTVAL=0.
WEIGHT OFF.

TITLE '=== RELIABILITY omega_check items 1-4 WEIGHTED w ==='.
!omega.
WEIGHT BY w.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=SPLIT
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=GUTTMAN
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=PARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=STRICTPARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=TUKEY HOTELLING ANOVA FRIEDMAN
  /SUMMARY=TOTAL.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=ANOVA COCHRAN.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(ONEWAY) CIN=95 TESTVAL=0.
WEIGHT OFF.

TITLE '=== RELIABILITY survey trust items ==='.
!survey.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=SPLIT
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=GUTTMAN
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=PARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=STRICTPARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=TUKEY HOTELLING ANOVA FRIEDMAN
  /SUMMARY=TOTAL.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=ANOVA COCHRAN.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(ONEWAY) CIN=95 TESTVAL=0.
WEIGHT OFF.

TITLE '=== RELIABILITY survey trust items WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=SPLIT
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=GUTTMAN
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=PARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=STRICTPARALLEL
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=TUKEY HOTELLING ANOVA FRIEDMAN
  /SUMMARY=TOTAL.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=ANOVA COCHRAN.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(MIXED) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(CONSISTENCY) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(RANDOM) TYPE(ABSOLUTE) CIN=95 TESTVAL=0.
RELIABILITY
  /VARIABLES=trust_government trust_media trust_science
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=MODEL(ONEWAY) CIN=95 TESTVAL=0.
WEIGHT OFF.


OMSEND.
EXECUTE.
