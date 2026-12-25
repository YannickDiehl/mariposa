* Encoding: UTF-8.
* SPSS Syntax for Testing
* SPSS Version: IBM SPSS Statistics 32 (reference output regenerated 2026-12-25;
*   run all files with tests/spss_reference/run_all_spss32.py)
* Dataset: survey_data.sav

* Start Output Management System to save results as text

SET OLANG=ENGLISH DECIMAL=DOT WIDTH=255.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.

OMS
  /EXCEPTIF SUBTYPES=['Notes']
  /IF SUBTYPES=['Frequencies']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/frequencies_output.txt'.

COMPUTE original_order = $CASENUM.

TITLE '=========== UNWEIGHTED / UNGROUPED =========== '.

FREQUENCIES
  VARIABLES=life_satisfaction
  /STATISTICS=MEAN STDDEV SKEWNESS
  /ORDER=  ANALYSIS .

TITLE '=========== WEIGHTED / UNGROUPED =========== '.

WEIGHT BY sampling_weight.

FREQUENCIES
  VARIABLES=life_satisfaction
  /STATISTICS=MEAN STDDEV SKEWNESS
  /ORDER=  ANALYSIS .

WEIGHT OFF.

TITLE '=========== UNWEIGHTED / GROUPED =========== '.

SORT CASES BY region.
SPLIT FILE BY region.

FREQUENCIES
  VARIABLES=life_satisfaction
  /STATISTICS=MEAN STDDEV SKEWNESS
  /ORDER=  ANALYSIS .

TITLE '=========== WEIGHTED / GROUPED =========== '.

WEIGHT BY sampling_weight.

FREQUENCIES
  VARIABLES=life_satisfaction
  /STATISTICS=MEAN STDDEV SKEWNESS
  /ORDER=  ANALYSIS .

WEIGHT OFF.

SPLIT FILE OFF.
SORT CASES BY original_order.

OMSEND.

EXECUTE.

