* Encoding: UTF-8.
* SPSS Syntax for Chi-Square Test Validation
* SPSS Version: IBM SPSS Statistics 32 (reference output regenerated 2026-12-25;
*   run all files with tests/spss_reference/run_all_spss32.py)
* Dataset: survey_data.sav
* Purpose: Validate chi-squared_test() function against SPSS results

* Start Output Management System to save results as text

SET OLANG=ENGLISH DECIMAL=DOT WIDTH=255.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.

OMS
  /EXCEPTIF SUBTYPES=['Notes']
  /IF SUBTYPES=['Crosstabulation' 'Chi-Square Tests', 'Symmetric Measures']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/chi_squared_output.txt'.

COMPUTE original_order = $CASENUM.

* ================================================
* TEST 1: UNWEIGHTED / UNGROUPED
* ================================================

TITLE '=========== UNWEIGHTED / UNGROUPED ==========='.

TITLE '=========== Test 1a ==========='.

* Test 1a: Gender × Region
SUBTITLE 'Gender by Region'.
CROSSTABS
  /TABLES=gender BY region
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 1b ==========='.

* Test 1b: Education × Employment  
SUBTITLE 'Education by Employment'.
CROSSTABS
  /TABLES=education BY employment
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 1c ==========='.

* Test 1c: Gender × Education
SUBTITLE 'Gender by Education'.
CROSSTABS
  /TABLES=gender BY education
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

* ================================================
* TEST 2: WEIGHTED / UNGROUPED
* ================================================

TITLE '=========== WEIGHTED / UNGROUPED ==========='.

WEIGHT BY sampling_weight.

TITLE '=========== Test 2a ==========='.

* Test 2a: Gender × Region (weighted)
SUBTITLE 'Gender by Region (weighted)'.
CROSSTABS
  /TABLES=gender BY region
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 2b ==========='.

* Test 2b: Education × Employment (weighted)
SUBTITLE 'Education by Employment (weighted)'.
CROSSTABS
  /TABLES=education BY employment
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 2c ==========='.

* Test 2c: Gender × Education (weighted)
SUBTITLE 'Gender by Education (weighted)'.
CROSSTABS
  /TABLES=gender BY education
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

WEIGHT OFF.

* ================================================
* TEST 3: UNWEIGHTED / GROUPED
* ================================================

TITLE '=========== UNWEIGHTED / GROUPED ==========='.

SORT CASES BY region.
SPLIT FILE BY region.

TITLE '=========== Test 3a ==========='.

* Test 3a: Gender × Education (grouped by region)
SUBTITLE 'Gender by Education (grouped by region)'.
CROSSTABS
  /TABLES=gender BY education
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 3b ==========='.

* Test 3b: Gender × Employment (grouped by region)
SUBTITLE 'Gender by Employment (grouped by region)'.
CROSSTABS
  /TABLES=gender BY employment
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

* ================================================
* TEST 4: WEIGHTED / GROUPED
* ================================================

TITLE '=========== WEIGHTED / GROUPED ==========='.

WEIGHT BY sampling_weight.

* Test 4a: Gender × Education (weighted, grouped by region)
SUBTITLE 'Gender by Education (weighted, grouped by region)'.

TITLE '=========== Test 4a ==========='.

CROSSTABS
  /TABLES=gender BY education
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

TITLE '=========== Test 4b ==========='.

* Test 4b: Gender × Employment (weighted, grouped by region)
SUBTITLE 'Gender by Employment (weighted, grouped by region)'.
CROSSTABS
  /TABLES=gender BY employment
  /FORMAT= AVALUE TABLES
  /STATISTICS=CHISQ PHI GAMMA
  /CELLS= COUNT.

WEIGHT OFF.
SPLIT FILE OFF.
SORT CASES BY original_order.

OMSEND.

EXECUTE.