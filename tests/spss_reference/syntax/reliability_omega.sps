* Encoding: UTF-8.
* SPSS Syntax: which McDonald's omega does RELIABILITY /MODEL=OMEGA compute?
* Dataset: omega_check.sav (built by tests/spss_reference/make_omega_check_data.R)
* Items: item1 - item7; the one-factor model misfits on purpose, so the
*        candidate definitions (ML vs. ULS, model-implied vs. observed
*        denominator) all give different values. Expected mariposa
*        candidates are listed at the end of make_omega_check_data.R.
* Weight: w (0.35 - 3.05) for the weighted run.
* Needs SPSS Statistics 27.0.1 or later.

SET OLANG=ENGLISH.
SET DECIMAL=DOT.

GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/omega_check.sav'.

OMS
  /SELECT TABLES
  /IF COMMANDS=['Reliability']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/omega_check_output.txt'.

WEIGHT OFF.

TITLE '=========== O1: OMEGA, unweighted ==========='.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4 item5 item6 item7
  /SCALE('check7') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE
  /SUMMARY=TOTAL.

TITLE '=========== O2: ALPHA, unweighted (cross-check) ==========='.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4 item5 item6 item7
  /SCALE('check7') ALL
  /MODEL=ALPHA
  /SUMMARY=TOTAL.

WEIGHT BY w.

TITLE '=========== O3: OMEGA, weighted by w ==========='.
RELIABILITY
  /VARIABLES=item1 item2 item3 item4 item5 item6 item7
  /SCALE('check7_w') ALL
  /MODEL=OMEGA
  /STATISTICS=DESCRIPTIVE
  /SUMMARY=TOTAL.

WEIGHT OFF.

OMSEND.
