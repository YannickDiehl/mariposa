* Encoding: UTF-8.
* SPSS 32 checks for the findings of the package audit (2026-12-25).
* Data: tests/testthat/fixtures/spss/audit/*.csv. Output: outputs/audit_checks_output.txt.
SET OLANG=ENGLISH DECIMAL=DOT.
OMS /SELECT TABLES /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/audit_checks_output.txt'.

TITLE '=========== X1: FREQUENCIES percentiles, aggregated counts (WEIGHT BY w) ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/pct_agg.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=x F8.2 w F8.2.
WEIGHT BY w.
FREQUENCIES VARIABLES=x /FORMAT=NOTABLE /PERCENTILES=25 50 75 /STATISTICS=MEDIAN.
EXAMINE VARIABLES=x /PERCENTILES(25,50,75)=HAVERAGE /STATISTICS=NONE /PLOT=NONE.
WEIGHT OFF.

TITLE '=========== X2: FREQUENCIES percentiles, x = 1, 2 with w = 1, 2 ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/pct_two.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=x F8.2 w F8.2.
WEIGHT BY w.
FREQUENCIES VARIABLES=x /FORMAT=NOTABLE /PERCENTILES=25 50 75 /STATISTICS=MEDIAN.
WEIGHT OFF.

TITLE '=========== X3: percentiles, integer and fractional weights ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/pct_mix.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=x F8.2 w F8.2 wf F8.2.
WEIGHT BY w.
FREQUENCIES VARIABLES=x /FORMAT=NOTABLE /PERCENTILES=10 25 50 75 90 /STATISTICS=MEDIAN.
WEIGHT BY wf.
FREQUENCIES VARIABLES=x /FORMAT=NOTABLE /PERCENTILES=10 25 50 75 90 /STATISTICS=MEDIAN.
WEIGHT OFF.

TITLE '=========== X4: percentiles survey_data by region and gender (sampling_weight) ==========='.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
WEIGHT BY sampling_weight.
SORT CASES BY region gender.
SPLIT FILE LAYERED BY region gender.
FREQUENCIES VARIABLES=age income /FORMAT=NOTABLE /PERCENTILES=25 50 75 /STATISTICS=MEDIAN.
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=========== X5: UNIANOVA two factors, Tukey (unweighted) ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/tukey2f.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=A F2.0 B F2.0 y F12.6.
UNIANOVA y BY A B /METHOD=SSTYPE(3) /POSTHOC=A B(TUKEY) /DESIGN=A B A*B.

TITLE '=========== X6: UNIANOVA survey_data, Tukey (unweighted) ==========='.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
UNIANOVA life_satisfaction BY education gender /METHOD=SSTYPE(3) /POSTHOC=education(TUKEY) /DESIGN=education gender education*gender.

TITLE '=========== X7: Levene based on median, frequency weights ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/levene_med.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=y F8.2 g F2.0 w F2.0.
WEIGHT BY w.
ONEWAY y BY g /STATISTICS=HOMOGENEITY.
EXAMINE VARIABLES=y BY g /PLOT=SPREADLEVEL(1) /STATISTICS=NONE.
WEIGHT OFF.

TITLE '=========== X8: Mann-Whitney small sample, exact ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/mw_small.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=x F8.2 g F2.0.
NPAR TESTS /M-W=x BY g(1 2) /METHOD=EXACT TIMER(5).

TITLE '=========== X9: Wilcoxon small sample, exact ==========='.
GET DATA /TYPE=TXT /FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/testthat/fixtures/spss/audit/wil_small.csv' /DELIMITERS="," /FIRSTCASE=2 /VARIABLES=a F8.2 b F8.2.
NPAR TESTS /WILCOXON=a WITH b (PAIRED) /METHOD=EXACT TIMER(5).

TITLE '=========== X10: REGRESSION through the origin, weights 1 and sampling_weight ==========='.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
COMPUTE one = 1.
WEIGHT BY one.
REGRESSION /ORIGIN /DEPENDENT=life_satisfaction /METHOD=ENTER age income.
WEIGHT BY sampling_weight.
REGRESSION /ORIGIN /DEPENDENT=life_satisfaction /METHOD=ENTER age income.
WEIGHT OFF.
REGRESSION /ORIGIN /DEPENDENT=life_satisfaction /METHOD=ENTER age income.

TITLE '=========== X11: CHISQUARE with an empty category ==========='.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
SELECT IF (education <> 4).
NPAR TESTS /CHISQUARE=education(1,4) /EXPECTED=30 30 20 20.
NPAR TESTS /CHISQUARE=education /EXPECTED=30 30 20.

TITLE '=========== X12: T-TEST effect sizes with integer weights ==========='.
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/survey_data.sav'.
COMPUTE wi = 1 + MOD(id, 3).
WEIGHT BY wi.
T-TEST GROUPS=gender(1 2) /VARIABLES=life_satisfaction /ES DISPLAY(TRUE) /CRITERIA=CI(.95).
WEIGHT OFF.

TITLE '=========== X13: case weights of exactly .5 in NPAR TESTS ==========='.
DATA LIST FREE / x w.
BEGIN DATA
1 0.5 1 1.5 2 2.5 2 1
END DATA.
WEIGHT BY w.
NPAR TESTS /BINOMIAL(.50)=x.
WEIGHT OFF.

OMSEND.
