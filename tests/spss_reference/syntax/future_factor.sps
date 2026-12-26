* Encoding: UTF-8.
* Phase-0 reference run: factor analysis: principal axis factoring and the other extractions (ULS, GLS, alpha, image), quartimax and equamax, anti-image matrices, reproduced correlations, factor scores (regression, Bartlett, Anderson-Rubin)
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_factor_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_output.txt'.

TITLE '=== FACTOR omega_check: PAF / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE REG(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE BART(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE AR(ALL).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_saved_omega_check_paf_varimax.sav'
  /ZCOMPRESSED
  /DROP=item1 item2 item3 item4 item5 item6 item7 w.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PAF / OBLIMIN ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION OBLIMIN
  /METHOD=CORRELATION
  /SAVE REG(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION OBLIMIN
  /METHOD=CORRELATION
  /SAVE BART(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION OBLIMIN
  /METHOD=CORRELATION
  /SAVE AR(ALL).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_saved_omega_check_paf_oblimin.sav'
  /ZCOMPRESSED
  /DROP=item1 item2 item3 item4 item5 item6 item7 w.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PAF / PROMAX(4) ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION PROMAX(4)
  /METHOD=CORRELATION
  /SAVE REG(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION PROMAX(4)
  /METHOD=CORRELATION
  /SAVE BART(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION PROMAX(4)
  /METHOD=CORRELATION
  /SAVE AR(ALL).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_saved_omega_check_paf_promax4.sav'
  /ZCOMPRESSED
  /DROP=item1 item2 item3 item4 item5 item6 item7 w.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PAF / NOROTATE ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION NOROTATE
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PC / QUARTIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PC
  /CRITERIA ITERATE(100)
  /ROTATION QUARTIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PC / EQUAMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PC
  /CRITERIA ITERATE(100)
  /ROTATION EQUAMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: ULS / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION ULS
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: GLS / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION GLS
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: ALPHA / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION ALPHA
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: IMAGE / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION IMAGE
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PAF / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=COVARIANCE.
WEIGHT OFF.

TITLE '=== FACTOR omega_check WEIGHTED w: PAF / VARIMAX ==='.
!omega.
WEIGHT BY w.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE REG(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE BART(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE AR(ALL).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_saved_omega_check_weighted_w_paf_varimax.sav'
  /ZCOMPRESSED
  /DROP=item1 item2 item3 item4 item5 item6 item7 w.
WEIGHT OFF.

TITLE '=== FACTOR omega_check WEIGHTED w: PAF / OBLIMIN ==='.
!omega.
WEIGHT BY w.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION OBLIMIN
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR omega_check: PC / VARIMAX ==='.
!omega.
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PC
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE REG(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PC
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE BART(ALL).
FACTOR
  /VARIABLES item1 item2 item3 item4 item5 item6 item7
  /MISSING LISTWISE
  /ANALYSIS item1 item2 item3 item4 item5 item6 item7
  /PRINT EXTRACTION
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PC
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION
  /SAVE AR(ALL).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_factor_saved_omega_check_pc_varimax.sav'
  /ZCOMPRESSED
  /DROP=item1 item2 item3 item4 item5 item6 item7 w.
WEIGHT OFF.

TITLE '=== FACTOR survey: PAF / VARIMAX ==='.
!survey.
FACTOR
  /VARIABLES trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation
  /MISSING LISTWISE
  /ANALYSIS trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.

TITLE '=== FACTOR survey WEIGHTED sampling_weight: PAF / VARIMAX ==='.
!survey.
WEIGHT BY sampling_weight.
FACTOR
  /VARIABLES trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation
  /MISSING LISTWISE
  /ANALYSIS trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(2) ITERATE(100)
  /EXTRACTION PAF
  /CRITERIA ITERATE(100)
  /ROTATION VARIMAX
  /METHOD=CORRELATION.
WEIGHT OFF.


OMSEND.
EXECUTE.
