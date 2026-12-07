# =============================================================================
# OUTPUT FORMAT META-TEST
# =============================================================================
# Prints every result class - print() and summary(), ungrouped, grouped and
# weighted, with short names and with long names and labels containing
# umlauts - at three console widths and checks the rules of the print style
# guide:
#
#   - no line is wider than the console (it would break in the middle of a
#     number): tables split into blocks or wrap their labels, text wraps
#   - no two blank lines in a row, no blank line at the end
#   - no NA, NaN, NULL or Inf where a value belongs, no "-0.000"
#   - the rows of a table are not wider than its border
#   - printing gives no warning
#
# The last test fails when a class with a print() method has no case here.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)

data(survey_data, envir = environment())

short <- survey_data[1:600, ] %>%
  mutate(w = 1 + row_number() %% 3,
         high = as.integer(life_satisfaction >= 4),
         gov = as.integer(trust_government >= 4),
         media = as.integer(trust_media >= 4),
         sci = as.integer(trust_science >= 4))
by_region <- group_by(short, region)

make_long <- function() {
  short %>%
    transmute(
      region, w, high,
      Zufriedenheit_mit_dem_Leben_insgesamt = life_satisfaction,
      Alter_in_Jahren = age,
      Monatliches_Haushaltsnettoeinkommen = income,
      Vertrauen_in_die_Bundesregierung = trust_government,
      `Vertrauen_in_öffentliche_Medien` = trust_media,
      Vertrauen_in_die_Wissenschaft = trust_science,
      Geschlecht_der_befragten_Person = factor(gender, labels = c("Männlich", "Weiblich")),
      `Größe_des_Wohnorts` = factor(education, labels = c(
        "Überwiegend ländliche Gegend", "Kleinstadt (bis 20.000 Einwohner:innen)",
        "Großstädtischer Raum", "Äußerst große Metropole"))
    )
}
if (identical(Sys.getenv("NOT_CRAN"), "true")) long <- make_long()

cases <- rlang::exprs(
  describe(short, age, income, show = "all", weights = w),
  describe(by_region, age, income),
  describe(long, Zufriedenheit_mit_dem_Leben_insgesamt),
  frequency(short, education, gender, weights = w),
  frequency(by_region, education),
  frequency(long, `Größe_des_Wohnorts`),
  crosstab(short, gender, education, percentages = "all"),
  crosstab(by_region, gender, education, weights = w),
  crosstab(long, `Größe_des_Wohnorts`, Geschlecht_der_befragten_Person),
  crosstab(mutate(short, decade = age %/% 5 * 5), education, decade),
  frequency(mutate(short, text = paste("Eine sehr lange Antwort auf eine offene",
                                       "Frage von Person", id %% 3)), text),
  t_test(short, age, income, group = gender),
  t_test(by_region, age, income, group = gender, weights = w),
  t_test(short, age, mu = 45),
  t_test(long, Zufriedenheit_mit_dem_Leben_insgesamt,
         group = Geschlecht_der_befragten_Person),
  oneway_anova(short, age, income, group = education),
  oneway_anova(by_region, income, group = education, weights = w),
  oneway_anova(long, Zufriedenheit_mit_dem_Leben_insgesamt,
               group = `Größe_des_Wohnorts`),
  tukey_test(oneway_anova(short, age, income, group = education)),
  tukey_test(oneway_anova(long, Zufriedenheit_mit_dem_Leben_insgesamt,
                          group = `Größe_des_Wohnorts`)),
  tukey_test(factorial_anova(short, dv = income, between = c(gender, education))),
  scheffe_test(oneway_anova(by_region, income, group = education, weights = w)),
  levene_test(short, age, income, group = education),
  levene_test(by_region, income, group = education, weights = w),
  levene_test(long, Zufriedenheit_mit_dem_Leben_insgesamt,
              group = `Größe_des_Wohnorts`),
  factorial_anova(short, dv = income, between = c(gender, region, education)),
  factorial_anova(by_region, dv = income, between = c(gender, education), weights = w),
  factorial_anova(long, dv = Zufriedenheit_mit_dem_Leben_insgesamt,
                  between = c(Geschlecht_der_befragten_Person, `Größe_des_Wohnorts`)),
  ancova(short, dv = income, between = c(gender, education),
         covariate = c(age, life_satisfaction), weights = w),
  ancova(by_region, dv = income, between = c(education), covariate = c(age)),
  ancova(long, dv = Zufriedenheit_mit_dem_Leben_insgesamt,
         between = c(`Größe_des_Wohnorts`), covariate = c(Alter_in_Jahren)),
  mann_whitney(short, age, income, group = gender),
  mann_whitney(by_region, age, group = gender, weights = w),
  mann_whitney(long, Zufriedenheit_mit_dem_Leben_insgesamt,
               group = Geschlecht_der_befragten_Person),
  kruskal_wallis(short, age, income, group = education),
  kruskal_wallis(by_region, age, group = education, weights = w),
  kruskal_wallis(long, Zufriedenheit_mit_dem_Leben_insgesamt,
                 group = `Größe_des_Wohnorts`),
  dunn_test(kruskal_wallis(by_region, age, income, group = education, weights = w)),
  dunn_test(kruskal_wallis(long, Zufriedenheit_mit_dem_Leben_insgesamt,
                           group = `Größe_des_Wohnorts`)),
  wilcoxon_test(by_region, trust_government, trust_media, weights = w),
  wilcoxon_test(long, Vertrauen_in_die_Bundesregierung,
                `Vertrauen_in_öffentliche_Medien`),
  friedman_test(by_region, trust_government, trust_media, trust_science, weights = w),
  friedman_test(long, Vertrauen_in_die_Bundesregierung,
                `Vertrauen_in_öffentliche_Medien`, Vertrauen_in_die_Wissenschaft),
  pairwise_wilcoxon(friedman_test(by_region, trust_government, trust_media,
                                  trust_science)),
  pairwise_wilcoxon(friedman_test(long, Vertrauen_in_die_Bundesregierung,
                                  `Vertrauen_in_öffentliche_Medien`,
                                  Vertrauen_in_die_Wissenschaft)),
  binomial_test(short, gender, region),
  binomial_test(by_region, gender, p = 0.4, weights = w),
  chi_square(short, gender, region, correct = TRUE),
  chi_square(by_region, education, employment, weights = w),
  chi_square(long, `Größe_des_Wohnorts`, Geschlecht_der_befragten_Person),
  goodman_gamma(by_region, education, life_satisfaction, weights = w),
  cramers_v(long, `Größe_des_Wohnorts`, Geschlecht_der_befragten_Person),
  fisher_test(short, gender, region),
  fisher_test(by_region, gender, interview_mode, weights = w),
  chisq_gof(short, gender, education),
  chisq_gof(by_region, interview_mode, expected = c(5, 3, 2), weights = w),
  mcnemar_test(short, gov, media),
  mcnemar_test(by_region, gov, media, weights = w),
  pearson_cor(short, age, income),
  pearson_cor(by_region, age, income, life_satisfaction, trust_media, weights = w),
  pearson_cor(long, Zufriedenheit_mit_dem_Leben_insgesamt, Alter_in_Jahren,
              Monatliches_Haushaltsnettoeinkommen),
  spearman_rho(by_region, age, income, life_satisfaction, weights = w),
  kendall_tau(short, life_satisfaction, trust_media, alternative = "greater"),
  partial_cor(short, income, life_satisfaction, trust_media,
              controls = c(age, trust_science), weights = w),
  partial_cor(by_region, age, income, controls = life_satisfaction),
  normality_test(short, age, income),
  normality_test(by_region, age, income),
  normality_test(long, Zufriedenheit_mit_dem_Leben_insgesamt),
  linear_regression(short, income ~ age + education * gender, weights = w),
  linear_regression(by_region, life_satisfaction ~ age + income),
  linear_regression(long, Zufriedenheit_mit_dem_Leben_insgesamt ~
                      `Größe_des_Wohnorts` + Alter_in_Jahren),
  logistic_regression(short, high ~ age + income + gender, weights = w),
  logistic_regression(by_region, high ~ age + income),
  logistic_regression(long, high ~ `Größe_des_Wohnorts` + Alter_in_Jahren),
  marginal_effects(logistic_regression(short, high ~ age + income + education)),
  marginal_effects(logistic_regression(by_region, high ~ age + income)),
  reliability(short, trust_government, trust_media, trust_science, weights = w),
  reliability(by_region, trust_government, trust_media, trust_science),
  reliability(long, Vertrauen_in_die_Bundesregierung,
              `Vertrauen_in_öffentliche_Medien`, Vertrauen_in_die_Wissenschaft),
  efa(short, trust_government, trust_media, trust_science, political_orientation,
      environmental_concern, life_satisfaction),
  efa(by_region, trust_government, trust_media, trust_science,
      political_orientation, environmental_concern, life_satisfaction, weights = w),
  multiple_response(short, gov, media, sci, by = education, weights = w),
  multiple_response(by_region, gov, media, sci),
  codebook(short, age, education, gender, view = FALSE),
  w_mean(by_region, age, income, weights = w),
  w_median(short, age, weights = w), w_sd(short, age, weights = w),
  w_var(short, age, weights = w), w_se(short, age, weights = w),
  w_iqr(short, age, weights = w), w_range(short, age, weights = w),
  w_skew(short, age, weights = w), w_kurtosis(short, age, weights = w),
  w_modus(short, education, weights = w),
  w_quantile(by_region, age, income, weights = w),
  w_mean(long, Zufriedenheit_mit_dem_Leben_insgesamt, weights = w)
)

# Not on CRAN: the cases take time and use umlauts in names, which some of
# CRAN's check machines (Latin-1 locale) cannot represent
if (!identical(Sys.getenv("NOT_CRAN"), "true")) cases <- list()
results <- lapply(cases, function(e) {
  suppressWarnings(suppressMessages(eval(e)))
})
names(results) <- vapply(cases, function(e) {
  substr(gsub("\\s+", " ", paste(deparse(e), collapse = " ")), 1, 90)
}, character(1))

width_of <- function(x) nchar(x, type = "width")

# Problems of one printed output as "rule: line"
format_problems <- function(out, width) {
  blank <- !nzchar(trimws(out))
  n <- length(out)
  found <- character(0)
  note <- function(rule, lines) {
    if (length(lines) > 0) found <<- c(found, paste0(rule, ": ", lines[1]))
  }
  # A single word (variable name) may be wider than a narrow console
  too_wide <- width_of(out) > width &
    grepl("\\S\\s+\\S", sub("^\\s*(- )?", "", out))
  note("wider than the console", out[too_wide])
  if (n > 1) {
    note("double blank line after", out[-c(n, n + 1)][which(blank[-1] & blank[-n]) - 1])
    if (blank[n]) note("blank line at the end", "")
  }
  note("missing value", grep("\\b(NA|NaN|NULL|Inf)\\b", out, value = TRUE))
  note("negative zero", grep("-0\\.0+([^0-9]|$)", out, value = TRUE))
  border <- grep("^\\s*-{12,}$", out)
  for (i in seq_len(max(length(border) - 1L, 0L))) {
    rows <- setdiff(seq(border[i], border[i + 1]), border)
    if (length(rows) == 0 || any(blank[rows]) ||
        width_of(out[border[i]]) != width_of(out[border[i + 1]])) next
    over <- width_of(sub("\\s+$", "", out[rows])) > width_of(out[border[i]])
    note("row wider than the border", out[rows][over])
  }
  found
}

for (console in c(80, 100, 130)) {
  test_that(paste("all outputs are well formatted at a console width of", console), {
    skip_on_cran()
    withr::local_options(width = console)
    for (nm in names(results)) {
      for (layer in c("print", "summary")) {
        x <- results[[nm]]
        expect_no_warning(
          out <- capture.output(print(if (layer == "print") x else summary(x))))
        expect_identical(format_problems(out, console), character(0),
                         label = sprintf("%s of %s", layer, nm))
      }
    }
  })
}

test_that("summaries are well formatted with each section switched off", {
  skip_on_cran()
  withr::local_options(width = 80)
  for (nm in names(results)) {
    x <- results[[nm]]
    method <- utils::getS3method("summary", class(x)[1], optional = TRUE)
    toggles <- names(Filter(is.logical, as.list(formals(method))))
    for (tg in toggles) {
      args <- stats::setNames(list(x, !formals(method)[[tg]]), c("", tg))
      out <- capture.output(print(do.call(summary, args)))
      expect_identical(format_problems(out, 80), character(0),
                       label = sprintf("%s switched for %s", tg, nm))
    }
  }
})

test_that("every class with a print() method is covered", {
  skip_on_cran()
  s3 <- getNamespaceInfo(asNamespace("mariposa"), "S3methods")
  classes <- unique(s3[s3[, 1] == "print" & !startsWith(s3[, 2], "summary."), 2])
  covered <- unique(unlist(lapply(results, class)))
  expect_identical(setdiff(classes, covered), character(0))
})
