* Encoding: UTF-8.
* Phase-0 reference run: CROSSTABS statistics not yet in crosstab()/chi_square(): likelihood ratio, linear-by-linear, contingency coefficient, lambda, uncertainty coefficient, eta, Somers' d, tau-b/c, kappa, risk, McNemar-Bowker, Cochran-Mantel-Haenszel, weight-rounding variants
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_crosstabs_stats_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_crosstabs_stats_output.txt'.

TITLE '=== CROSSTABS UNWEIGHTED ==='.
!survey.
CROSSTABS
  /TABLES=education BY gender
  /TABLES=employment BY region
  /TABLES=female BY east
  /TABLES=trust_government BY trust_media
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ CC PHI LAMBDA UC ETA CORR KAPPA RISK MCNEMAR GAMMA D BTAU CTAU
  /CELLS=COUNT EXPECTED ROW COLUMN TOTAL RESID SRESID ASRESID
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=female BY zufrieden BY region
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK CMH(1)
  /CELLS=COUNT ROW
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=trust_gov_hi BY trust_med_hi
  /STATISTICS=CHISQ KAPPA MCNEMAR RISK
  /CELLS=COUNT TOTAL
  /COUNT ROUND CELL.
WEIGHT OFF.

TITLE '=== CROSSTABS WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
CROSSTABS
  /TABLES=education BY gender
  /TABLES=employment BY region
  /TABLES=female BY east
  /TABLES=trust_government BY trust_media
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ CC PHI LAMBDA UC ETA CORR KAPPA RISK MCNEMAR GAMMA D BTAU CTAU
  /CELLS=COUNT EXPECTED ROW COLUMN TOTAL RESID SRESID ASRESID
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=female BY zufrieden BY region
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK CMH(1)
  /CELLS=COUNT ROW
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=trust_gov_hi BY trust_med_hi
  /STATISTICS=CHISQ KAPPA MCNEMAR RISK
  /CELLS=COUNT TOTAL
  /COUNT ROUND CELL.
WEIGHT OFF.

TITLE '=== CROSSTABS WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
CROSSTABS
  /TABLES=education BY gender
  /TABLES=employment BY region
  /TABLES=female BY east
  /TABLES=trust_government BY trust_media
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ CC PHI LAMBDA UC ETA CORR KAPPA RISK MCNEMAR GAMMA D BTAU CTAU
  /CELLS=COUNT EXPECTED ROW COLUMN TOTAL RESID SRESID ASRESID
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=female BY zufrieden BY region
  /FORMAT=AVALUE TABLES
  /STATISTICS=CHISQ RISK CMH(1)
  /CELLS=COUNT ROW
  /COUNT ROUND CELL.
CROSSTABS
  /TABLES=trust_gov_hi BY trust_med_hi
  /STATISTICS=CHISQ KAPPA MCNEMAR RISK
  /CELLS=COUNT TOTAL
  /COUNT ROUND CELL.
WEIGHT OFF.

TITLE '=== CROSSTABS other weight rounding: COUNT ASIS / ROUND CASE / TRUNCATE CELL (w_wide) ==='.
!survey.
WEIGHT BY w_wide.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT ASIS.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT ROUND CASE.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT TRUNCATE CELL.
WEIGHT OFF.

OMSEND.
EXECUTE.
