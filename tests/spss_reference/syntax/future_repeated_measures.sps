* Encoding: UTF-8.
* Phase-0 reference run: repeated-measures and mixed ANOVA (GLM WSFACTOR: Mauchly, Greenhouse-Geisser, Huynh-Feldt, multivariate tests, contrasts, pairwise comparisons), UNIANOVA simple effects, all post-hoc tests, Type I/II sums of squares
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_repeated_measures_saved_*.sav in full precision.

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

DEFINE !wide ()
GET FILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/data/longitudinal_data_wide.sav'.
* Fractional and whole-number case weights for the repeated-measures runs.
COMPUTE w_frac = 0.5 + MOD(subject_id, 4) * 0.35.
COMPUTE w_int = 1 + MOD(subject_id, 3).
FORMATS w_frac (F8.2) w_int (F2.0).
EXECUTE.
!ENDDEFINE.

OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_repeated_measures_output.txt'.

TITLE '=== GLM REPEATED MEASURES ONE-WAY UNWEIGHTED ==='.
!wide.
GLM score_T1 score_T2 score_T3 score_T4
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES ONE-WAY Repeated contrast ==='.
!wide.
GLM score_T1 score_T2 score_T3 score_T4
  /WSFACTOR=time 4 Repeated
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES ONE-WAY Simple contrast ==='.
!wide.
GLM score_T1 score_T2 score_T3 score_T4
  /WSFACTOR=time 4 Simple(1)
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES ONE-WAY WEIGHTED w_frac ==='.
!wide.
WEIGHT BY w_frac.
GLM score_T1 score_T2 score_T3 score_T4
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES ONE-WAY WEIGHTED w_int ==='.
!wide.
WEIGHT BY w_int.
GLM score_T1 score_T2 score_T3 score_T4
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES MIXED group UNWEIGHTED ==='.
!wide.
GLM score_T1 score_T2 score_T3 score_T4 BY group
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /EMMEANS=TABLES(group) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(time) ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(group) ADJ(BONFERRONI)
  /PLOT=PROFILE(time*group) TYPE=LINE ERRORBAR=CI MEANREFERENCE=NO
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time
  /DESIGN=group.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES MIXED group WEIGHTED w_frac ==='.
!wide.
WEIGHT BY w_frac.
GLM score_T1 score_T2 score_T3 score_T4 BY group
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /EMMEANS=TABLES(group) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(time) ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(group) ADJ(BONFERRONI)
  /PLOT=PROFILE(time*group) TYPE=LINE ERRORBAR=CI MEANREFERENCE=NO
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time
  /DESIGN=group.
WEIGHT OFF.

TITLE '=== GLM REPEATED MEASURES MIXED group gender UNWEIGHTED ==='.
!wide.
GLM score_T1 score_T2 score_T3 score_T4 BY group gender
  /WSFACTOR=time 4 Polynomial
  /METHOD=SSTYPE(3)
  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)
  /EMMEANS=TABLES(group) COMPARE ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(time) ADJ(BONFERRONI)
  /EMMEANS=TABLES(group*time) COMPARE(group) ADJ(BONFERRONI)
  /PLOT=PROFILE(time*group) TYPE=LINE ERRORBAR=CI MEANREFERENCE=NO
  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER
  /CRITERIA=ALPHA(.05)
  /WSDESIGN=time
  /DESIGN=group gender group*gender.
WEIGHT OFF.

TITLE '=== UNIANOVA simple effects and all post-hoc tests (survey, unweighted and weighted) ==='.
!survey.
UNIANOVA life_satisfaction BY gender education
  /METHOD=SSTYPE(3)
  /POSTHOC=education(TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT QREGW FREGW GT2 GABRIEL)
  /EMMEANS=TABLES(gender*education) COMPARE(education) ADJ(BONFERRONI)
  /EMMEANS=TABLES(gender*education) COMPARE(gender) ADJ(BONFERRONI)
  /EMMEANS=TABLES(education) COMPARE ADJ(LSD)
  /PLOT=PROFILE(education*gender) TYPE=LINE ERRORBAR=CI
  /PRINT=ETASQ DESCRIPTIVE HOMOGENEITY PARAMETER OPOWER LOF
  /CRITERIA=ALPHA(.05)
  /DESIGN=gender education gender*education.
WEIGHT BY w_wide.
UNIANOVA life_satisfaction BY gender education
  /METHOD=SSTYPE(3)
  /POSTHOC=education(TUKEY BONFERRONI GH SCHEFFE)
  /EMMEANS=TABLES(gender*education) COMPARE(education) ADJ(BONFERRONI)
  /PRINT=ETASQ DESCRIPTIVE HOMOGENEITY
  /DESIGN=gender education gender*education.
WEIGHT OFF.
UNIANOVA life_satisfaction BY gender education
  /METHOD=SSTYPE(2)
  /PRINT=ETASQ
  /DESIGN=gender education gender*education.
UNIANOVA life_satisfaction BY gender education
  /METHOD=SSTYPE(1)
  /PRINT=ETASQ
  /DESIGN=gender education gender*education.

OMSEND.
EXECUTE.
