"""Writes the Phase-0 reference syntax files (future_*.sps) into
tests/spss_reference/syntax/. Run once; the .sps files are the artefact."""
import os

ROOT = "/Users/yannickdiehl/Documents/SoftwareProjekte/RPakete/mariposa"
REF = ROOT + "/tests/spss_reference"
SURVEY = REF + "/data/survey_data.sav"
WIDE = REF + "/data/longitudinal_data_wide.sav"
LONG = REF + "/data/longitudinal_data.sav"
OMEGA = ROOT + "/tests/testthat/fixtures/spss/omega_check.sav"
OUT = REF + "/outputs"

SURVEY_PREP = """DEFINE !survey ()
GET FILE='%s'.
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
""" % SURVEY

WIDE_PREP = """DEFINE !wide ()
GET FILE='%s'.
* Fractional and whole-number case weights for the repeated-measures runs.
COMPUTE w_frac = 0.5 + MOD(subject_id, 4) * 0.35.
COMPUTE w_int = 1 + MOD(subject_id, 3).
FORMATS w_frac (F8.2) w_int (F2.0).
EXECUTE.
!ENDDEFINE.
""" % WIDE

LONG_PREP = """DEFINE !long ()
GET FILE='%s'.
!ENDDEFINE.
""" % LONG

OMEGA_PREP = """DEFINE !omega ()
GET FILE='%s'.
!ENDDEFINE.
""" % OMEGA


def header(name, topic, preps):
    return """* Encoding: UTF-8.
* Phase-0 reference run: %s
* Specification for a planned mariposa feature (no mariposa function yet).
* See .claude/STRATEGIE-2027.md, section 4, Phase 0.
* SPSS Version: IBM SPSS Statistics 32 (run 2026-12-26 with
*   tests/spss_reference/run_all_spss32.py --oxml).
* Scenarios are marked by TITLE lines in the output. Saved case values
*   (/SAVE) go to outputs/%s_saved_*.sav in full precision.

SET OLANG=ENGLISH DECIMAL=DOT WIDTH=255 PRINTBACK=NONE.

%s
OMS /SELECT ALL EXCEPT=[LOGS CHARTS]
  /EXCEPTIF SUBTYPES=['Notes']
  /DESTINATION FORMAT=TEXT OUTFILE='%s/%s_output.txt'.

""" % (topic, name, "\n".join(preps), OUT, name)


FOOTER = "\nOMSEND.\nEXECUTE.\n"


def save(name, tag, drop=None):
    s = "SAVE OUTFILE='%s/%s_saved_%s.sav'\n  /ZCOMPRESSED" % (OUT, name, tag)
    if drop:
        s += "\n  /DROP=" + drop
    return s + ".\n"


SURVEY_BASE = ("age gender region education income employment political_orientation "
               "environmental_concern trust_government trust_media trust_science "
               "sampling_weight stratum interview_mode")

files = {}

# ---------------------------------------------------------------------------
# 1. Linear regression: blocks, change statistics, ZPP, collinearity,
#    residual diagnostics, casewise, saved values, stepwise, moderation
# ---------------------------------------------------------------------------
def reg_block(tag, weight, split=False, save_it=True):
    s = "TITLE '=== REGRESSION %s ==='.\n!survey.\n" % tag
    if split:
        s += "SORT CASES BY region.\nSPLIT FILE LAYERED BY region.\n"
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """REGRESSION
  /DESCRIPTIVES MEAN STDDEV CORR SIG N
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA COLLIN TOL CHANGE ZPP SELECTION
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female
  /METHOD=ENTER income
  /METHOD=ENTER edu_basic edu_inter edu_acad
  /RESIDUALS DURBIN HISTOGRAM(ZRESID) NORMPROB(ZRESID) OUTLIERS(ZRESID SRESID SDRESID MAHAL COOK LEVER)
  /CASEWISE PLOT(ZRESID) OUTLIERS(2)
  /SCATTERPLOT=(*ZRESID, *ZPRED)
"""
    if save_it:
        s += """  /SAVE PRED(pred) ZPRED(zpred) ADJPRED(adjpred) SEPRED(sepred) RESID(res)
    ZRESID(zres) SRESID(sres) DRESID(dres) SDRESID(sdres) MAHAL(mahal) COOK(cook)
    LEVER(lever) DFBETA(dfb) SDBETA(sdb) DFFIT(dffit) SDFIT(sdfit) COVRATIO(covr)
    MCIN ICIN.
"""
        s = s.rstrip("\n") + "\n"
        s += save("future_regression", tag.lower().replace(" ", "_"), SURVEY_BASE)
    else:
        s = s.rstrip("\n") + ".\n"
    if split:
        s += "SPLIT FILE OFF.\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = ""
body += reg_block("UNWEIGHTED", None)
body += reg_block("WEIGHTED sampling_weight", "sampling_weight")
body += reg_block("WEIGHTED w_wide", "w_wide")
body += reg_block("GROUPED region UNWEIGHTED", None, split=True, save_it=False)
body += reg_block("GROUPED region WEIGHTED", "sampling_weight", split=True, save_it=False)
for method in ["STEPWISE", "FORWARD", "BACKWARD"]:
    body += """TITLE '=== REGRESSION %s (unweighted) ==='.
!survey.
REGRESSION
  /MISSING LISTWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /CRITERIA=PIN(.05) POUT(.10)
  /NOORIGIN
  /DEPENDENT life_satisfaction
  /METHOD=%s age female income edu_basic edu_inter edu_acad political_orientation trust_science.

""" % (method, method)
body += """TITLE '=== REGRESSION REMOVE block and PAIRWISE missing (unweighted) ==='.
!survey.
REGRESSION
  /MISSING PAIRWISE
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female income edu_basic edu_inter edu_acad
  /METHOD=REMOVE edu_basic edu_inter edu_acad.

TITLE '=== REGRESSION MEANSUBSTITUTION (unweighted) ==='.
!survey.
REGRESSION
  /MISSING MEANSUBSTITUTION
  /STATISTICS COEFF R ANOVA
  /DEPENDENT life_satisfaction
  /METHOD=ENTER age female income.

TITLE '=== MODERATION: centred interaction income x age (unweighted and weighted) ==='.
!survey.
AGGREGATE /OUTFILE=* MODE=ADDVARIABLES /BREAK=
  /m_income=MEAN(income) /m_age=MEAN(age).
COMPUTE c_income = income - m_income.
COMPUTE c_age = age - m_age.
COMPUTE c_inc_x_age = c_income * c_age.
COMPUTE inc_x_female = c_income * female.
REGRESSION
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE COLLIN TOL ZPP
  /DEPENDENT life_satisfaction
  /METHOD=ENTER c_income c_age female
  /METHOD=ENTER c_inc_x_age inc_x_female.
WEIGHT BY sampling_weight.
REGRESSION
  /STATISTICS COEFF OUTS CI(95) R ANOVA CHANGE COLLIN TOL ZPP
  /DEPENDENT life_satisfaction
  /METHOD=ENTER c_income c_age female
  /METHOD=ENTER c_inc_x_age inc_x_female.
WEIGHT OFF.

TITLE '=== GLM with categorical predictor and interaction (unweighted) ==='.
!survey.
UNIANOVA life_satisfaction BY education WITH income
  /METHOD=SSTYPE(3)
  /PRINT=PARAMETER ETASQ DESCRIPTIVE
  /EMMEANS=TABLES(education) WITH(income=MEAN) COMPARE ADJ(BONFERRONI)
  /DESIGN=income education income*education.
"""
files["future_regression"] = ("linear regression: blocks, R-square change, part and partial correlations, collinearity diagnostics, residuals, casewise diagnostics, saved values, stepwise methods, moderation", ["survey"], body)

# ---------------------------------------------------------------------------
# 2. Logistic regression: blocks, block 0, score tests, stepwise, casewise
# ---------------------------------------------------------------------------
def logit_block(tag, weight, split=False, method_lines=None, save_it=True):
    s = "TITLE '=== LOGISTIC %s ==='.\n!survey.\n" % tag
    if split:
        s += "SORT CASES BY region.\nSPLIT FILE LAYERED BY region.\n"
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    methods = method_lines or ["/METHOD=ENTER age female", "/METHOD=ENTER income education"]
    s += "LOGISTIC REGRESSION VARIABLES zufrieden\n  " + "\n  ".join(methods) + """
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator
  /CASEWISE OUTLIER(2)
  /PRINT=GOODFIT CORR ITER(1) CI(95) SUMMARY
  /CRITERIA=PIN(0.05) POUT(0.10) ITERATE(20) CUT(0.5)"""
    if save_it:
        s += "\n  /SAVE=PRED PGROUP COOK LEVER DFBETA RESID LRESID SRESID ZRESID DEV.\n"
        s += save("future_logistic", tag.lower().replace(" ", "_").replace("(", "").replace(")", ""), SURVEY_BASE)
    else:
        s += ".\n"
    if split:
        s += "SPLIT FILE OFF.\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = ""
body += logit_block("UNWEIGHTED", None)
body += logit_block("WEIGHTED sampling_weight", "sampling_weight")
body += logit_block("WEIGHTED w_wide", "w_wide")
body += logit_block("GROUPED region UNWEIGHTED", None, split=True, save_it=False)
for m in ["FSTEP(LR)", "FSTEP(COND)", "FSTEP(WALD)", "BSTEP(LR)", "BSTEP(WALD)"]:
    body += logit_block("%s unweighted" % m, None,
                        method_lines=["/METHOD=%s age female income education political_orientation trust_science" % m],
                        save_it=False)
body += """TITLE '=== LOGISTIC other contrasts for education (unweighted) ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age education
  /CATEGORICAL=education
  /CONTRAST (education)=Indicator(1)
  /PRINT=CI(95).
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age education
  /CATEGORICAL=education
  /CONTRAST (education)=Deviation
  /PRINT=CI(95).
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female income female*income
  /PRINT=CI(95).

TITLE '=== ROC curve of the predicted probability (unweighted) ==='.
!survey.
LOGISTIC REGRESSION VARIABLES zufrieden
  /METHOD=ENTER age female income
  /SAVE=PRED.
ROC PRE_1 BY zufrieden (1)
  /PLOT=CURVE(REFERENCE)
  /PRINT=SE COORDINATES
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.
ROC income BY zufrieden (1)
  /PRINT=SE
  /CRITERIA=CUTOFF(INCLUDE) TESTPOS(LARGE) DISTRIBUTION(FREE) CI(95)
  /MISSING=EXCLUDE.
"""
files["future_logistic"] = ("logistic regression: blocks, block 0, score tests, stepwise methods, casewise list, saved values, contrasts, ROC", ["survey"], body)

# ---------------------------------------------------------------------------
# 3. Paired t-test and effect sizes with confidence intervals
# ---------------------------------------------------------------------------
def tt(tag, weight, split=False):
    s = "TITLE '=== T-TEST %s ==='.\n!survey.\n" % tag
    if split:
        s += "SORT CASES BY region.\nSPLIT FILE LAYERED BY region.\n"
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """T-TEST PAIRS=trust_government trust_media trust_science WITH trust_media trust_science life_satisfaction (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(SD)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government WITH trust_media (PAIRED)
  /ES DISPLAY(TRUE) STANDARDIZER(AVERAGE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST PAIRS=trust_government trust_media WITH trust_science life_satisfaction
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=LISTWISE.
T-TEST GROUPS=gender(1 2)
  /VARIABLES=life_satisfaction income trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
T-TEST /TESTVAL=3
  /VARIABLES=life_satisfaction trust_science
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
"""
    if split:
        s += "SPLIT FILE OFF.\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = tt("UNWEIGHTED", None) + tt("WEIGHTED sampling_weight", "sampling_weight") + \
    tt("WEIGHTED w_wide", "w_wide") + tt("GROUPED region UNWEIGHTED", None, True) + \
    tt("GROUPED region WEIGHTED", "sampling_weight", True)
body += """TITLE '=== T-TEST PAIRS longitudinal wide (unweighted, weighted, by group) ==='.
!wide.
T-TEST PAIRS=score_T1 score_T1 score_T2 WITH score_T2 score_T4 score_T3 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT BY w_frac.
T-TEST PAIRS=score_T1 WITH score_T4 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
WEIGHT OFF.
SORT CASES BY group.
SPLIT FILE LAYERED BY group.
T-TEST PAIRS=score_T1 WITH score_T4 (PAIRED)
  /ES DISPLAY(TRUE)
  /CRITERIA=CI(.9500)
  /MISSING=ANALYSIS.
SPLIT FILE OFF.
"""
files["future_paired_ttest"] = ("paired t-test (T-TEST PAIRS) and effect sizes with confidence intervals (/ES) for paired, independent and one-sample t-tests", ["survey", "wide"], body)

# ---------------------------------------------------------------------------
# 4. Repeated-measures and mixed ANOVA (GLM WSFACTOR), simple effects
# ---------------------------------------------------------------------------
def rm(tag, weight, between=None, contrast="Polynomial"):
    s = "TITLE '=== GLM REPEATED MEASURES %s ==='.\n!wide.\n" % tag
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    by = " BY %s" % between if between else ""
    s += "GLM score_T1 score_T2 score_T3 score_T4%s\n" % by
    s += "  /WSFACTOR=time 4 %s\n  /METHOD=SSTYPE(3)\n" % contrast
    s += "  /EMMEANS=TABLES(time) COMPARE ADJ(BONFERRONI)\n"
    s += "  /EMMEANS=TABLES(time) COMPARE ADJ(SIDAK)\n"
    if between:
        first = between.split()[0]
        s += "  /EMMEANS=TABLES(%s) COMPARE ADJ(BONFERRONI)\n" % first
        s += "  /EMMEANS=TABLES(%s*time) COMPARE(time) ADJ(BONFERRONI)\n" % first
        s += "  /EMMEANS=TABLES(%s*time) COMPARE(%s) ADJ(BONFERRONI)\n" % (first, first)
        s += "  /PLOT=PROFILE(time*%s) TYPE=LINE ERRORBAR=CI MEANREFERENCE=NO\n" % first
    s += "  /PRINT=DESCRIPTIVE ETASQ OPOWER HOMOGENEITY PARAMETER\n"
    s += "  /CRITERIA=ALPHA(.05)\n  /WSDESIGN=time"
    if between:
        s += "\n  /DESIGN=%s" % " ".join(between.split()) if len(between.split()) == 1 else \
             "\n  /DESIGN=%s" % " ".join(between.split()) + " " + "*".join(between.split())
    s += ".\nWEIGHT OFF.\n\n"
    return s

body = rm("ONE-WAY UNWEIGHTED", None) + rm("ONE-WAY Repeated contrast", None, contrast="Repeated") + \
    rm("ONE-WAY Simple contrast", None, contrast="Simple(1)") + \
    rm("ONE-WAY WEIGHTED w_frac", "w_frac") + rm("ONE-WAY WEIGHTED w_int", "w_int") + \
    rm("MIXED group UNWEIGHTED", None, "group") + rm("MIXED group WEIGHTED w_frac", "w_frac", "group") + \
    rm("MIXED group gender UNWEIGHTED", None, "group gender")
body += """TITLE '=== UNIANOVA simple effects and all post-hoc tests (survey, unweighted and weighted) ==='.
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
"""
files["future_repeated_measures"] = ("repeated-measures and mixed ANOVA (GLM WSFACTOR: Mauchly, Greenhouse-Geisser, Huynh-Feldt, multivariate tests, contrasts, pairwise comparisons), UNIANOVA simple effects, all post-hoc tests, Type I/II sums of squares", ["survey", "wide"], body)

# ---------------------------------------------------------------------------
# 5. ONEWAY: every post-hoc test, contrasts, trends, Brown-Forsythe
# ---------------------------------------------------------------------------
def ow(tag, weight, split=False):
    s = "TITLE '=== ONEWAY %s ==='.\n!survey.\n" % tag
    if split:
        s += "SORT CASES BY region.\nSPLIT FILE LAYERED BY region.\n"
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """ONEWAY life_satisfaction income BY education
  /ES=OVERALL
  /STATISTICS DESCRIPTIVES EFFECTS HOMOGENEITY BROWNFORSYTHE WELCH
  /PLOT MEANS
  /MISSING ANALYSIS
  /CRITERIA=CILEVEL(0.95)
  /POLYNOMIAL=3
  /CONTRAST=-1 -1 1 1
  /CONTRAST=-3 1 1 1
  /POSTHOC=TUKEY BTUKEY SNK DUNCAN SCHEFFE LSD BONFERRONI SIDAK GH T2 T3 C DUNNETT(4) QREGW FREGW GT2 GABRIEL WALLER(100) ALPHA(0.05).
"""
    if split:
        s += "SPLIT FILE OFF.\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = ow("UNWEIGHTED", None) + ow("WEIGHTED sampling_weight", "sampling_weight") + \
    ow("WEIGHTED w_wide", "w_wide") + ow("GROUPED region UNWEIGHTED", None, True) + \
    ow("GROUPED region WEIGHTED", "sampling_weight", True)
body += """TITLE '=== ONEWAY Dunnett variants and other control groups (unweighted) ==='.
!survey.
ONEWAY life_satisfaction BY education
  /POSTHOC=DUNNETT(1) DUNNETTL(4) DUNNETTR(4) ALPHA(0.05).
ONEWAY life_satisfaction BY employment
  /STATISTICS DESCRIPTIVES HOMOGENEITY BROWNFORSYTHE WELCH
  /POSTHOC=TUKEY GH BONFERRONI ALPHA(0.05).
"""
files["future_oneway_posthoc"] = ("one-way ANOVA: every post-hoc test, planned contrasts, polynomial trends, Brown-Forsythe, fixed and random effects, effect sizes with confidence intervals", ["survey"], body)

# ---------------------------------------------------------------------------
# 6. Ordinal (PLUM) and multinomial (NOMREG) regression
# ---------------------------------------------------------------------------
def plum(tag, weight, link="LOGIT", save_it=False):
    s = "TITLE '=== PLUM %s link=%s ==='.\n!survey.\n" % (tag, link)
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """PLUM life_satisfaction BY female WITH age income
  /CRITERIA=CIN(95) DELTA(0) LCONVERGE(0) MXITER(100) MXSTEP(5) PCONVERGE(1.0E-6) SINGULAR(1.0E-8)
  /LINK=%s
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL CORB COVB""" % link
    if save_it:
        s += "\n  /SAVE=ESTPROB PREDCAT PCPROB ACPROB.\n"
        s += save("future_ordinal_multinomial", "plum_" + tag.lower().replace(" ", "_"), SURVEY_BASE)
    else:
        s += ".\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = plum("UNWEIGHTED", None, save_it=True) + plum("WEIGHTED sampling_weight", "sampling_weight", save_it=True) + \
    plum("WEIGHTED w_wide", "w_wide") + plum("UNWEIGHTED", None, "PROBIT") + \
    plum("UNWEIGHTED", None, "CLOGLOG") + plum("UNWEIGHTED", None, "NLOGLOG") + plum("UNWEIGHTED", None, "CAUCHIT")
body += """TITLE '=== PLUM with a factor of 4 levels (unweighted) ==='.
!survey.
PLUM life_satisfaction BY education
  /LINK=LOGIT
  /PRINT=FIT PARAMETER SUMMARY TPARALLEL.

"""
def nom(tag, weight, dv="employment", base="LAST", save_it=False):
    s = "TITLE '=== NOMREG %s dv=%s base=%s ==='.\n!survey.\n" % (tag, dv, base)
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """NOMREG %s (BASE=%s ORDER=ASCENDING) BY female WITH age income
  /CRITERIA CIN(95) DELTA(0) MXITER(100) MXSTEP(5) CHKSEP(20) LCONVERGE(0) PCONVERGE(0.000001) SINGULAR(0.00000001)
  /MODEL
  /STEPWISE=PIN(.05) POUT(0.1) MINEFFECT(0) RULE(SINGLE) ENTRYMETHOD(LR) REMOVALMETHOD(LR)
  /INTERCEPT=INCLUDE
  /PRINT=PARAMETER SUMMARY LRT CPS STEP MFI FIT CLASSTABLE CORB COVB""" % (dv, base)
    if save_it:
        s += "\n  /SAVE ESTPROB PREDCAT PCPROB ACPROB.\n"
        s += save("future_ordinal_multinomial", "nomreg_" + tag.lower().replace(" ", "_"), SURVEY_BASE)
    else:
        s += ".\n"
    s += "WEIGHT OFF.\n\n"
    return s

body += nom("UNWEIGHTED", None, save_it=True) + nom("UNWEIGHTED", None, base="FIRST") + \
    nom("WEIGHTED sampling_weight", "sampling_weight", save_it=True) + nom("WEIGHTED w_wide", "w_wide") + \
    nom("UNWEIGHTED", None, dv="interview_mode")
files["future_ordinal_multinomial"] = ("ordinal regression (PLUM, five link functions, test of parallel lines) and multinomial logistic regression (NOMREG: likelihood-ratio tests, pseudo R-square, classification)", ["survey"], body)

# ---------------------------------------------------------------------------
# 7. FACTOR: PAF and the other extractions, rotations, factor scores
# ---------------------------------------------------------------------------
ITEMS = "item1 item2 item3 item4 item5 item6 item7"
def fac(tag, extraction, rotation, data="!omega", items=ITEMS, weight=None, nfac=2, save_it=False, method="CORRELATION"):
    s = "TITLE '=== FACTOR %s: %s / %s ==='.\n%s.\n" % (tag, extraction, rotation, data)
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """FACTOR
  /VARIABLES %s
  /MISSING LISTWISE
  /ANALYSIS %s
  /PRINT UNIVARIATE INITIAL CORRELATION SIG DET KMO INV REPR AIC EXTRACTION ROTATION FSCORE
  /FORMAT SORT
  /CRITERIA FACTORS(%d) ITERATE(100)
  /EXTRACTION %s
  /CRITERIA ITERATE(100)
  /ROTATION %s
  /METHOD=%s""" % (items, items, nfac, extraction, rotation, method)
    if save_it:
        # FACTOR honours only the last /SAVE: one call per score method,
        # in the order REG, BART, AR (saved as FACn_1, FACn_2, FACn_3).
        s += "\n  /SAVE REG(ALL).\n"
        for score in ["BART", "AR"]:
            s += """FACTOR
  /VARIABLES %s
  /MISSING LISTWISE
  /ANALYSIS %s
  /PRINT EXTRACTION
  /CRITERIA FACTORS(%d) ITERATE(100)
  /EXTRACTION %s
  /CRITERIA ITERATE(100)
  /ROTATION %s
  /METHOD=%s
  /SAVE %s(ALL).
""" % (items, items, nfac, extraction, rotation, method, score)
        s += save("future_factor", (tag + "_" + extraction + "_" + rotation).lower().replace(" ", "_").replace("(", "").replace(")", ""), "item1 item2 item3 item4 item5 item6 item7 w")
    else:
        s += ".\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = fac("omega_check", "PAF", "VARIMAX", save_it=True) + fac("omega_check", "PAF", "OBLIMIN", save_it=True) + \
    fac("omega_check", "PAF", "PROMAX(4)", save_it=True) + fac("omega_check", "PAF", "NOROTATE") + \
    fac("omega_check", "PC", "QUARTIMAX") + fac("omega_check", "PC", "EQUAMAX") + \
    fac("omega_check", "ULS", "VARIMAX") + fac("omega_check", "GLS", "VARIMAX") + \
    fac("omega_check", "ALPHA", "VARIMAX") + fac("omega_check", "IMAGE", "VARIMAX") + \
    fac("omega_check", "PAF", "VARIMAX", method="COVARIANCE") + \
    fac("omega_check WEIGHTED w", "PAF", "VARIMAX", weight="w", save_it=True) + \
    fac("omega_check WEIGHTED w", "PAF", "OBLIMIN", weight="w") + \
    fac("omega_check", "PC", "VARIMAX", save_it=True)
body += fac("survey", "PAF", "VARIMAX", data="!survey",
            items="trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation")
body += fac("survey WEIGHTED sampling_weight", "PAF", "VARIMAX", data="!survey", weight="sampling_weight",
            items="trust_government trust_media trust_science life_satisfaction environmental_concern political_orientation")
files["future_factor"] = ("factor analysis: principal axis factoring and the other extractions (ULS, GLS, alpha, image), quartimax and equamax, anti-image matrices, reproduced correlations, factor scores (regression, Bartlett, Anderson-Rubin)", ["survey", "omega"], body)

# ---------------------------------------------------------------------------
# 8. CROSSTABS: every statistic
# ---------------------------------------------------------------------------
def ct(tag, weight):
    s = "TITLE '=== CROSSTABS %s ==='.\n!survey.\n" % tag
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """CROSSTABS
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
"""
    s += "WEIGHT OFF.\n\n"
    return s

body = ct("UNWEIGHTED", None) + ct("WEIGHTED sampling_weight", "sampling_weight") + ct("WEIGHTED w_wide", "w_wide")
body += """TITLE '=== CROSSTABS other weight rounding: COUNT ASIS / ROUND CASE / TRUNCATE CELL (w_wide) ==='.
!survey.
WEIGHT BY w_wide.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT ASIS.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT ROUND CASE.
CROSSTABS /TABLES=education BY gender /STATISTICS=CHISQ PHI /CELLS=COUNT /COUNT TRUNCATE CELL.
WEIGHT OFF.
"""
files["future_crosstabs_stats"] = ("CROSSTABS statistics not yet in crosstab()/chi_square(): likelihood ratio, linear-by-linear, contingency coefficient, lambda, uncertainty coefficient, eta, Somers' d, tau-b/c, kappa, risk, McNemar-Bowker, Cochran-Mantel-Haenszel, weight-rounding variants", ["survey"], body)

# ---------------------------------------------------------------------------
# 9. NPAR TESTS not yet in mariposa
# ---------------------------------------------------------------------------
def npar(tag, weight):
    s = "TITLE '=== NPAR TESTS %s ==='.\n!survey.\n" % tag
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """NPAR TESTS
  /COCHRAN=trust_gov_hi trust_med_hi trust_sci_hi
  /KENDALL=trust_government trust_media trust_science
  /SIGN=trust_government WITH trust_media (PAIRED)
  /MEDIAN=life_satisfaction BY education(1 4)
  /RUNS(MEDIAN)=income
  /RUNS(MEAN)=income
  /K-S=life_satisfaction BY gender(1 2)
  /J-T=life_satisfaction BY education(1 4)
  /MOSES=life_satisfaction BY gender(1 2)
  /W-W=life_satisfaction BY gender(1 2)
  /K-S(NORMAL)=age
  /K-S(UNIFORM)=life_satisfaction
  /STATISTICS DESCRIPTIVES QUARTILES
  /MISSING ANALYSIS.
"""
    s += "WEIGHT OFF.\n\n"
    return s

body = npar("UNWEIGHTED", None) + npar("WEIGHTED w_wide", "w_wide")
body += """TITLE '=== NPAR TESTS exact (small subsample id <= 40) ==='.
!survey.
SELECT IF (id <= 40).
NPAR TESTS
  /M-W=life_satisfaction BY gender(1 2)
  /WILCOXON=trust_government WITH trust_media (PAIRED)
  /SIGN=trust_government WITH trust_media (PAIRED)
  /K-W=life_satisfaction BY education(1 4)
  /FRIEDMAN=trust_government trust_media trust_science
  /COCHRAN=trust_gov_hi trust_med_hi trust_sci_hi
  /MCNEMAR=trust_gov_hi WITH trust_med_hi (PAIRED)
  /J-T=life_satisfaction BY education(1 4)
  /MISSING ANALYSIS
  /METHOD=EXACT TIMER(5).
"""
files["future_npar"] = ("non-parametric tests not yet in mariposa (Cochran Q, Kendall's W, sign test, median test, runs, two-sample K-S, Jonckheere-Terpstra, Moses, Wald-Wolfowitz, one-sample K-S) and exact p-values (/METHOD=EXACT)", ["survey"], body)

# ---------------------------------------------------------------------------
# 10. RELIABILITY models and ICC
# ---------------------------------------------------------------------------
def rel(tag, data, items, weight=None):
    s = "TITLE '=== RELIABILITY %s ==='.\n%s.\n" % (tag, data)
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    for model in ["ALPHA", "SPLIT", "GUTTMAN", "PARALLEL", "STRICTPARALLEL"]:
        s += """RELIABILITY
  /VARIABLES=%s
  /SCALE('scale') ALL
  /MODEL=%s
  /STATISTICS=DESCRIPTIVE SCALE CORR COV ANOVA
  /SUMMARY=TOTAL MEANS VARIANCE COV CORR.
""" % (items, model)
    s += """RELIABILITY
  /VARIABLES=%s
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=TUKEY HOTELLING ANOVA FRIEDMAN
  /SUMMARY=TOTAL.
RELIABILITY
  /VARIABLES=%s
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /STATISTICS=ANOVA COCHRAN.
""" % (items, items)
    for icc in ["MODEL(MIXED) TYPE(CONSISTENCY)", "MODEL(MIXED) TYPE(ABSOLUTE)",
                "MODEL(RANDOM) TYPE(CONSISTENCY)", "MODEL(RANDOM) TYPE(ABSOLUTE)", "MODEL(ONEWAY)"]:
        s += """RELIABILITY
  /VARIABLES=%s
  /SCALE('scale') ALL
  /MODEL=ALPHA
  /ICC=%s CIN=95 TESTVAL=0.
""" % (items, icc)
    s += "WEIGHT OFF.\n\n"
    return s

body = rel("omega_check items 1-4", "!omega", "item1 item2 item3 item4") + \
    rel("omega_check items 1-4 WEIGHTED w", "!omega", "item1 item2 item3 item4", "w") + \
    rel("survey trust items", "!survey", "trust_government trust_media trust_science") + \
    rel("survey trust items WEIGHTED sampling_weight", "!survey", "trust_government trust_media trust_science", "sampling_weight")
files["future_reliability"] = ("reliability models beyond alpha (split-half, Guttman, parallel, strictly parallel), Tukey's nonadditivity, Hotelling's T-square, intraclass correlations (ICC, all models)", ["survey", "omega"], body)

# ---------------------------------------------------------------------------
# 11. Correlations with confidence intervals
# ---------------------------------------------------------------------------
def cor(tag, weight, split=False):
    s = "TITLE '=== CORRELATIONS %s ==='.\n!survey.\n" % tag
    if split:
        s += "SORT CASES BY region.\nSPLIT FILE LAYERED BY region.\n"
    if weight:
        s += "WEIGHT BY %s.\n" % weight
    s += """CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /STATISTICS DESCRIPTIVES XPROD
  /MISSING=PAIRWISE.
CORRELATIONS
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=ONETAIL NOSIG FULL
  /MISSING=LISTWISE.
NONPAR CORR
  /VARIABLES=age income life_satisfaction trust_science
  /PRINT=BOTH TWOTAIL NOSIG FULL
  /CI CILEVEL(95)
  /MISSING=PAIRWISE.
"""
    if split:
        s += "SPLIT FILE OFF.\n"
    s += "WEIGHT OFF.\n\n"
    return s

body = cor("UNWEIGHTED", None) + cor("WEIGHTED sampling_weight", "sampling_weight") + \
    cor("WEIGHTED w_wide", "w_wide") + cor("GROUPED region UNWEIGHTED", None, True)
files["future_correlations_ci"] = ("correlations with confidence intervals (CORRELATIONS /CI, NONPAR CORR /CI), one-tailed tests, cross-products and covariances", ["survey"], body)

# ---------------------------------------------------------------------------
# 12. Complex samples
# ---------------------------------------------------------------------------
PLAN1 = OUT + "/future_complex_samples_strata.csaplan"
PLAN2 = OUT + "/future_complex_samples_cluster.csaplan"
body = """TITLE '=== CSPLAN: stratified design (stratum), weight sampling_weight, WR ==='.
!survey.
COMPUTE psu = MOD(id, 40) + 1.
EXECUTE.
CSPLAN ANALYSIS
  /PLAN FILE='%s'
  /PLANVARS ANALYSISWEIGHT=sampling_weight
  /PRINT PLAN
  /DESIGN STRATA=stratum
  /ESTIMATOR TYPE=WR.
CSPLAN ANALYSIS
  /PLAN FILE='%s'
  /PLANVARS ANALYSISWEIGHT=sampling_weight
  /PRINT PLAN
  /DESIGN STRATA=stratum CLUSTER=psu
  /ESTIMATOR TYPE=WR.
""" % (PLAN1, PLAN2)
for tag, plan in [("strata", PLAN1), ("strata + clusters", PLAN2)]:
    body += """TITLE '=== COMPLEX SAMPLES analyses, design: %s ==='.
CSDESCRIPTIVES
  /PLAN FILE='%s'
  /SUMMARY VARIABLES=age income life_satisfaction
  /MEAN
  /SUM
  /STATISTICS SE CIN(95) COUNT POPSIZE DEFF DEFFSQRT CV
  /SUBPOP TABLE=region
  /MISSING SCOPE=ANALYSIS CLASSMISSING=EXCLUDE.
CSDESCRIPTIVES
  /PLAN FILE='%s'
  /RATIO NUMERATOR=income DENOMINATOR=age
  /STATISTICS SE CIN(95) DEFF.
CSTABULATE
  /PLAN FILE='%s'
  /TABLES VARIABLES=education BY gender
  /CELLS POPSIZE ROWPCT COLPCT TABLEPCT
  /STATISTICS SE CIN(95) DEFF COUNT
  /TEST INDEPENDENCE.
CSTABULATE
  /PLAN FILE='%s'
  /TABLES VARIABLES=education employment
  /CELLS POPSIZE TABLEPCT
  /STATISTICS SE CIN(95) DEFF DEFFSQRT CV COUNT
  /TEST HOMOGENEITY.
CSLOGISTIC zufrieden(HIGH) BY female WITH age income
  /PLAN FILE='%s'
  /MODEL female age income
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER EXP SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /ODDSRATIOS FACTOR=[female]
  /MISSING CLASSMISSING=EXCLUDE
  /PRINT SUMMARY CLASSTABLE VARIABLEINFO SAMPLEINFO.
CSGLM life_satisfaction BY education WITH age
  /PLAN FILE='%s'
  /MODEL education age
  /INTERCEPT INCLUDE=YES SHOW=YES
  /STATISTICS PARAMETER SE CINTERVAL DEFF DEFFSQRT TTEST
  /TEST TYPE=F PADJUST=LSD
  /EMMEANS TABLES=education COMPARE CONTRAST=SIMPLE
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.
CSORDINAL life_satisfaction (ASCENDING) BY female WITH age income
  /PLAN FILE='%s'
  /LINK FUNCTION=LOGIT
  /MODEL female age income
  /STATISTICS PARAMETER SE CINTERVAL DEFF TTEST
  /TEST TYPE=F PADJUST=LSD
  /PRINT SUMMARY VARIABLEINFO SAMPLEINFO.

""" % (tag, plan, plan, plan, plan, plan, plan, plan)
files["future_complex_samples"] = ("complex samples (CSPLAN, CSDESCRIPTIVES, CSTABULATE with Rao-Scott tests, CSLOGISTIC, CSGLM, CSORDINAL) for a stratified and a stratified cluster design", ["survey"], body)

# ---------------------------------------------------------------------------
# 13. Classification: CLUSTER, QUICK CLUSTER, DISCRIMINANT; EXAMINE; RANK
# ---------------------------------------------------------------------------
body = """TITLE '=== CLUSTER hierarchical Ward on z-scores (id <= 200) ==='.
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
%s
TITLE '=== QUICK CLUSTER k-means k=3 (all cases) ==='.
!survey.
DESCRIPTIVES VARIABLES=age income life_satisfaction /SAVE.
QUICK CLUSTER Zage Zincome Zlife_satisfaction
  /MISSING=LISTWISE
  /CRITERIA=CLUSTER(3) MXITER(50) CONVERGE(0)
  /METHOD=KMEANS(NOUPDATE)
  /SAVE CLUSTER DISTANCE
  /PRINT INITIAL ANOVA CLUSTER DISTAN.
%s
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
%s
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
%s
""" % (save("future_classification", "cluster", SURVEY_BASE),
       save("future_classification", "kmeans", SURVEY_BASE),
       save("future_classification", "discriminant", SURVEY_BASE),
       save("future_classification", "rank", SURVEY_BASE))
files["future_classification"] = ("hierarchical cluster analysis, k-means, discriminant analysis, EXAMINE (M-estimators, percentile definitions, extreme values) and RANK", ["survey"], body)


# ---------------------------------------------------------------------------
# 14. Generalized linear models, linear mixed models, custom tables
# ---------------------------------------------------------------------------
body = """TITLE '=== GENLIN Poisson and negative binomial: number of high-trust items ==='.
!survey.
COUNT n_trust_hi = trust_government trust_media trust_science (4 THRU 5).
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=1 COVB=MODEL MAXITERATIONS=100 CILEVEL=95 LIKELIHOOD=FULL
  /PRINT CPS DESCRIPTIVES MODELINFO FIT SUMMARY SOLUTION (EXPONENTIATED)
  /SAVE MEANPRED XBPRED PEARSONRESID DEVIANCERESID.
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=NEGBIN(MLE) LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=1 COVB=MODEL MAXITERATIONS=100 CILEVEL=95 LIKELIHOOD=FULL
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /CRITERIA METHOD=FISHER(1) SCALE=DEVIANCE COVB=ROBUST CILEVEL=95
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
WEIGHT BY sampling_weight.
GENLIN n_trust_hi BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=POISSON LINK=LOG
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
WEIGHT OFF.
%s
TITLE '=== GENLIN Gamma (log link) for income and binomial logit for zufrieden ==='.
!survey.
GENLIN income BY female (ORDER=ASCENDING) WITH age
  /MODEL female age INTERCEPT=YES DISTRIBUTION=GAMMA LINK=LOG
  /CRITERIA SCALE=MLE COVB=MODEL CILEVEL=95
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).
GENLIN zufrieden (REFERENCE=FIRST) BY female (ORDER=ASCENDING) WITH age income
  /MODEL female age income INTERCEPT=YES DISTRIBUTION=BINOMIAL LINK=LOGIT
  /PRINT FIT SUMMARY SOLUTION (EXPONENTIATED).

TITLE '=== MIXED random intercept and random slope (longitudinal_data, long format) ==='.
!long.
MIXED outcome_score BY group time WITH time_numeric
  /CRITERIA=CIN(95) MXITER(100) MXSTEP(10) SCORING(1) SINGULAR(0.000000000001) HCONVERGE(0, ABSOLUTE) LCONVERGE(0, ABSOLUTE) PCONVERGE(0.000001, ABSOLUTE)
  /FIXED=group time group*time | SSTYPE(3)
  /METHOD=REML
  /PRINT=DESCRIPTIVES G SOLUTION TESTCOV
  /RANDOM=INTERCEPT | SUBJECT(subject_id) COVTYPE(VC)
  /EMMEANS=TABLES(group*time) COMPARE(time) ADJ(BONFERRONI).
MIXED outcome_score BY group WITH time_numeric
  /FIXED=group time_numeric group*time_numeric | SSTYPE(3)
  /METHOD=ML
  /PRINT=G SOLUTION TESTCOV
  /RANDOM=INTERCEPT time_numeric | SUBJECT(subject_id) COVTYPE(UN).
MIXED outcome_score BY group time
  /FIXED=group time group*time | SSTYPE(3)
  /METHOD=REML
  /PRINT=SOLUTION R
  /REPEATED=time | SUBJECT(subject_id) COVTYPE(AR1).

TITLE '=== CTABLES weighted report table (survey) ==='.
!survey.
WEIGHT BY sampling_weight.
CTABLES
  /VLABELS VARIABLES=education gender life_satisfaction DISPLAY=LABEL
  /TABLE education [C][COUNT F40.0, ROWPCT.COUNT PCT40.1] BY gender [C]
  /CATEGORIES VARIABLES=education gender ORDER=A KEY=VALUE EMPTY=INCLUDE TOTAL=YES POSITION=AFTER
  /SIGTEST TYPE=CHISQUARE ALPHA=0.05 INCLUDEMRSETS=YES CATEGORIES=ALLVISIBLE
  /COMPARETEST TYPE=PROP ALPHA=0.05 ADJUST=BONFERRONI ORIGIN=COLUMN INCLUDEMRSETS=YES CATEGORIES=ALLVISIBLE MERGE=NO STYLE=SIMPLE SHOWSIG=NO.
CTABLES
  /TABLE education [C] BY life_satisfaction [S][MEAN F40.3, STDDEV F40.3, VALIDN F40.0, MEDIAN F40.3]
  /CATEGORIES VARIABLES=education ORDER=A KEY=VALUE EMPTY=INCLUDE TOTAL=YES.
WEIGHT OFF.
""" % save("future_models_extra", "genlin", SURVEY_BASE)
files["future_models_extra"] = ("generalized linear models (GENLIN: Poisson, negative binomial, gamma, binomial, robust standard errors), linear mixed models (MIXED: random intercept and slope, AR(1) residuals) and custom tables (CTABLES with significance tests)", ["survey", "long"], body)

# ---------------------------------------------------------------------------
PREPS = {"survey": SURVEY_PREP, "wide": WIDE_PREP, "long": LONG_PREP, "omega": OMEGA_PREP}
syntax_dir = REF + "/syntax"
for name, (topic, preps, body) in files.items():
    text = header(name, topic, [PREPS[p] for p in preps]) + body + FOOTER
    with open(os.path.join(syntax_dir, name + ".sps"), "w", encoding="utf-8") as f:
        f.write(text)
    print("wrote", name, len(text))
