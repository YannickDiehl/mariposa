* Encoding: UTF-8.
* Phase-0 reference run: hierarchical cluster analysis, k-means, discriminant analysis, EXAMINE (M-estimators, percentile definitions, extreme values) and RANK
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_classification_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_classification_output.txt'.

TITLE '=== CLUSTER hierarchical Ward on z-scores (id <= 200) ==='.
!survey.
SELECT IF (id <= 200 AND NOT MISSING(income) AND NOT MISSING(life_satisfaction)).
DESCRIPTIVES VARIABLES=age income life_satisfaction /SAVE.
CLUSTER Zage Zincome Zlife_satisfaction
  /METHOD WARD
  /MEASURE=SEUCLID
  /PRINT SCHEDULE CLUSTER(2,4)
  /PLOT NONE
  /SAVE CLUSTER(2,4).
CLUSTER Zage Zincome Zlife_satisfaction
  /METHOD BAVERAGE
  /MEASURE=EUCLID
  /PRINT SCHEDULE CLUSTER(3)
  /PLOT NONE
  /SAVE CLUSTER(3).
CLUSTER Zage Zincome Zlife_satisfaction
  /METHOD COMPLETE
  /MEASURE=EUCLID
  /PRINT CLUSTER(3)
  /PLOT NONE
  /SAVE CLUSTER(3).
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_classification_saved_cluster.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.

TITLE '=== QUICK CLUSTER k-means k=3 (all cases) ==='.
!survey.
DESCRIPTIVES VARIABLES=age income life_satisfaction /SAVE.
QUICK CLUSTER Zage Zincome Zlife_satisfaction
  /MISSING=LISTWISE
  /CRITERIA=CLUSTER(3) MXITER(50) CONVERGE(0)
  /METHOD=KMEANS(NOUPDATE)
  /SAVE CLUSTER DISTANCE
  /PRINT INITIAL ANOVA CLUSTER DISTAN.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_classification_saved_kmeans.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.

TITLE '=== DISCRIMINANT education by age income life_satisfaction ==='.
!survey.
DISCRIMINANT
  /GROUPS=education(1 4)
  /VARIABLES=age income life_satisfaction trust_science
  /ANALYSIS ALL
  /SAVE=CLASS SCORES PROBS
  /PRIORS EQUAL
  /STATISTICS=MEAN STDDEV UNIVF BOXM COEFF RAW CORR TABLE CROSSVALID
  /CLASSIFY=NONMISSING POOLED.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_classification_saved_discriminant.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.

TITLE '=== EXAMINE full descriptives and all percentile definitions ==='.
!survey.
EXAMINE VARIABLES=income life_satisfaction BY gender
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) HAVERAGE
  /STATISTICS DESCRIPTIVES EXTREME(5)
  /MESTIMATORS HUBER(1.339) ANDREW(1.34) HAMPEL(1.7,3.4,8.5) TUKEY(4.685)
  /CINTERVAL 95
  /MISSING LISTWISE
  /NOTOTAL.
EXAMINE VARIABLES=income
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) WAVERAGE
  /STATISTICS NONE.
EXAMINE VARIABLES=income
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) ROUND
  /STATISTICS NONE.
EXAMINE VARIABLES=income
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) EMPIRICAL
  /STATISTICS NONE.
EXAMINE VARIABLES=income
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) AEMPIRICAL
  /STATISTICS NONE.
WEIGHT BY sampling_weight.
EXAMINE VARIABLES=income life_satisfaction
  /PLOT NONE
  /PERCENTILES(5,10,25,50,75,90,95) HAVERAGE
  /STATISTICS DESCRIPTIVES
  /MESTIMATORS HUBER(1.339)
  /CINTERVAL 95.
WEIGHT OFF.

TITLE '=== RANK: ranks, NTILES, fractional ranks, normal scores (TIES=MEAN) ==='.
!survey.
RANK VARIABLES=income life_satisfaction (A)
  /RANK /NTILES(4) /RFRACTION /PERCENT /PROPORTION /NORMAL /SAVAGE /N
  /PRINT=YES
  /TIES=MEAN
  /FRACTION=BLOM.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_classification_saved_rank.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.


OMSEND.
EXECUTE.
