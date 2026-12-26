* Encoding: UTF-8.
* Phase-0 reference run: one-way ANOVA: every post-hoc test, planned contrasts, polynomial trends, Brown-Forsythe, fixed and random effects, effect sizes with confidence intervals
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_oneway_posthoc_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_oneway_posthoc_output.txt'.

TITLE '=== ONEWAY UNWEIGHTED ==='.
!survey.
ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
WEIGHT OFF.

TITLE '=== ONEWAY WEIGHTED sampling_weight ==='.
!survey.
WEIGHT BY sampling_weight.
ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
WEIGHT OFF.

TITLE '=== ONEWAY WEIGHTED w_wide ==='.
!survey.
WEIGHT BY w_wide.
ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
WEIGHT OFF.

TITLE '=== ONEWAY GROUPED region UNWEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== ONEWAY GROUPED region WEIGHTED ==='.
!survey.
SORT CASES BY region.
SPLIT FILE LAYERED BY region.
WEIGHT BY sampling_weight.
ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
SPLIT FILE OFF.
WEIGHT OFF.

TITLE '=== ONEWAY Dunnett variants and other control groups (unweighted) ==='.
!survey.
ONEWAY life_satisfaction BY education
  /POSTHOC=DUNNETT(1) DUNNETTL(4) DUNNETTR(4) ALPHA(0.05).
ONEWAY life_satisfaction BY employment
  /STATISTICS DESCRIPTIVES HOMOGENEITY BROWNFORSYTHE WELCH
  /POSTHOC=TUKEY GH BONFERRONI ALPHA(0.05).

OMSEND.
EXECUTE.
