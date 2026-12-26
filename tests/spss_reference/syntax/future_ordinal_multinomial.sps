* Encoding: UTF-8.
* Phase-0 reference run: ordinal regression (PLUM, five link functions, test of parallel lines) and multinomial logistic regression (NOMREG: likelihood-ratio tests, pseudo R-square, classification)
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/future_ordinal_multinomial_saved_*.sav in full precision.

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
  /DESTINATION FORMAT=TEXT OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_ordinal_multinomial_output.txt'.

TITLE '=== PLUM UNWEIGHTED link=LOGIT ==='.
!survey.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=LOGIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB
  /SAVE=ESTPROB PREDCAT PCPROB ACPROB.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_ordinal_multinomial_saved_plum_unweighted.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== PLUM WEIGHTED sampling_weight link=LOGIT ==='.
!survey.
WEIGHT BY sampling_weight.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=LOGIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB
  /SAVE=ESTPROB PREDCAT PCPROB ACPROB.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_ordinal_multinomial_saved_plum_weighted_sampling_weight.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== PLUM WEIGHTED w_wide link=LOGIT ==='.
!survey.
WEIGHT BY w_wide.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=LOGIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB.
WEIGHT OFF.

TITLE '=== PLUM UNWEIGHTED link=PROBIT ==='.
!survey.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=PROBIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB.
WEIGHT OFF.

TITLE '=== PLUM UNWEIGHTED link=CLOGLOG ==='.
!survey.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=CLOGLOG
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB.
WEIGHT OFF.

TITLE '=== PLUM UNWEIGHTED link=NLOGLOG ==='.
!survey.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=NLOGLOG
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB.
WEIGHT OFF.

TITLE '=== PLUM UNWEIGHTED link=CAUCHIT ==='.
!survey.
PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=CAUCHIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB.
WEIGHT OFF.

TITLE '=== PLUM with a factor of 4 levels (unweighted) ==='.
!survey.
PLUM life_satisfaction BY education
  /LINK=LOGIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL.

TITLE '=== NOMREG UNWEIGHTED dv=employment base=LAST ==='.
!survey.
NOMREG employment (BASE=LAST ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB
  /SAVE ESTPROB PREDCAT PCPROB ACPROB.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_ordinal_multinomial_saved_nomreg_unweighted.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== NOMREG UNWEIGHTED dv=employment base=FIRST ==='.
!survey.
NOMREG employment (BASE=FIRST ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB.
WEIGHT OFF.

TITLE '=== NOMREG WEIGHTED sampling_weight dv=employment base=LAST ==='.
!survey.
WEIGHT BY sampling_weight.
NOMREG employment (BASE=LAST ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB
  /SAVE ESTPROB PREDCAT PCPROB ACPROB.
SAVE OUTFILE='/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa/tests/spss_reference/outputs/future_ordinal_multinomial_saved_nomreg_weighted_sampling_weight.sav'
  /ZCOMPRESSED
  /DROP=age gender region education income employment political_orientation environmental_concern trust_government trust_media trust_science sampling_weight stratum interview_mode.
WEIGHT OFF.

TITLE '=== NOMREG WEIGHTED w_wide dv=employment base=LAST ==='.
!survey.
WEIGHT BY w_wide.
NOMREG employment (BASE=LAST ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB.
WEIGHT OFF.

TITLE '=== NOMREG UNWEIGHTED dv=interview_mode base=LAST ==='.
!survey.
NOMREG interview_mode (BASE=LAST ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB.
WEIGHT OFF.


OMSEND.
EXECUTE.
