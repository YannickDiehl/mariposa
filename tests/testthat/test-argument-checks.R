# =============================================================================
# ARGUMENT CHECKS
# =============================================================================
# Options of the exported functions give a clear English error that names
# the argument, the allowed values and the given value, attributed to the
# user's function, instead of base R's localized errors ("'arg' sollte
# eines von ... sein", "Fehlender Wert, wo TRUE/FALSE nötig ist") or a
# silently wrong result.

# --- character options (formerly match.arg()) --------------------------------

test_that("character options give a clear error naming the choices", {
  expect_error(std(survey_data, age, method = "z"),
               '`method` must be one of "sd", "2sd", "mad" or "gmd"')
  expect_error(to_dummy(survey_data, gender, suffix = "num"),
               '`suffix` must be one of "val" or "label"')
  expect_error(find_var(survey_data, "trust", search = "labels"),
               'Did you mean "label"')
  expect_error(write_spss(survey_data, tempfile(fileext = ".sav"),
                          compress = "gzip"),
               '`compress` must be one of "byte", "none" or "zsav"')
  expect_error(frequency(survey_data, gender, sort_frq = "up"),
               "`sort_frq` must be one of")
  expect_error(t_test(survey_data, age, group = gender, alternative = "both"),
               "`alternative` must be one of")
  expect_error(mann_whitney(survey_data, age, group = gender,
                            alternative = "x"),
               "`alternative` must be one of")
  expect_error(pearson_cor(survey_data, age, income, use = "complete"),
               '`use` must be one of "pairwise" or "listwise"')
  expect_error(linear_regression(survey_data, income ~ age, factors = "x"),
               "`factors` must be one of")
  err <- expect_error(std(survey_data, age, method = "z"))
  expect_equal(rlang::call_name(err$call), "std")
})

test_that("character options keep match.arg()'s matching", {
  # default vector -> first choice; unambiguous abbreviations still work
  expect_equal(
    mariposa:::.match_choice(c("a", "b"), c("a", "b")), "a")
  expect_equal(mariposa:::.match_choice("pair", c("pairwise", "listwise")),
               "pairwise")
  expect_error(mariposa:::.match_choice(c("a", "b"), c("a", "b", "c")),
               "Give a single value")
  r1 <- t_test(survey_data, age, group = gender, alternative = "less")
  r2 <- t_test(survey_data, age, group = gender, alternative = "l")
  expect_equal(as.data.frame(r1), as.data.frame(r2))
})

# --- crosstab(percentages = c(...)) -----------------------------------------

test_that("crosstab() combines several kinds of percentages", {
  rc <- crosstab(survey_data, gender, region, percentages = c("row", "col"))
  expect_false(is.null(rc$row_pct))
  expect_false(is.null(rc$col_pct))
  expect_null(rc$total_pct)
  all <- crosstab(survey_data, gender, region, percentages = "all")
  expect_equal(rc$row_pct, all$row_pct)
  expect_equal(rc$col_pct, all$col_pct)
  expect_output(print(summary(rc)), "Row and Column percentages")
  three <- crosstab(survey_data, gender, region,
                    percentages = c("total", "row", "col"))
  expect_equal(three$percentages, "all")
  g <- crosstab(dplyr::group_by(survey_data, region), gender, education,
                percentages = c("col", "total"))
  expect_false(is.null(g$results[[1]]$total_pct))
  expect_error(crosstab(survey_data, gender, region,
                        percentages = c("row", "none")),
               "cannot combine")
  expect_error(crosstab(survey_data, gender, region,
                        percentages = c("row", "xx")),
               "must be one or more of")
})

test_that("crosstab() checks na.rm and digits", {
  expect_error(crosstab(survey_data, gender, region, digits = -1),
               "`digits` must be a whole number of 0 or more")
  expect_error(crosstab(survey_data, gender, region, na.rm = NA),
               "`na.rm` must be TRUE or FALSE")
})

# --- TRUE/FALSE flags ---------------------------------------------------------

test_that("TRUE/FALSE arguments are checked", {
  d <- survey_data
  wide <- data.frame(a = c(1, 0, 1, 1, 0), b = c(1, 1, 0, 1, 0))
  flag_calls <- list(
    "na.rm" = quote(std(d, age, na.rm = "yes")),
    "na.rm" = quote(center(d, age, na.rm = NA)),
    "correct" = quote(chi_square(d, gender, region, correct = "yes")),
    "show_id" = quote(codebook(d, show_id = NA, view = FALSE)),
    "sort_by_name" = quote(codebook(d, sort_by_name = "x", view = FALSE)),
    "na.rm" = quote(describe(d, age, na.rm = NA)),
    "excess" = quote(describe(d, age, excess = "no")),
    "drop_na" = quote(drop_labels(d, drop_na = NA)),
    "sort" = quote(efa(d, trust_government, trust_media, trust_science, sort = NA)),
    "simulate.p.value" = quote(fisher_test(d, gender, region, simulate.p.value = NA)),
    "show_na" = quote(frequency(d, gender, show_na = "no")),
    "show_prc" = quote(frequency(d, gender, show_prc = NA)),
    "standardized" = quote(linear_regression(d, income ~ age, standardized = NA)),
    "exact" = quote(mann_whitney(d, age, group = gender, exact = NA)),
    "correct" = quote(mcnemar_test(wide, a, b, correct = NA)),
    "var.equal" = quote(oneway_anova(d, age, group = education, var.equal = "yes")),
    "var.equal" = quote(t_test(d, age, group = gender, var.equal = "yes")),
    "as_factor" = quote(rec(d, gender, rules = "1=2", as_factor = NA)),
    "na.rm" = quote(reliability(d, trust_government, trust_media, na.rm = NA)),
    "na.rm" = quote(row_means(d, trust_government, trust_media, na.rm = NA)),
    "na.rm" = quote(row_sums(d, trust_government, trust_media, na.rm = NA)),
    "na.rm" = quote(row_count(d, trust_government, trust_media, count = 1, na.rm = NA)),
    "drop_na" = quote(to_character(d$gender, drop_na = NA)),
    "ordered" = quote(to_label(d$gender, ordered = NA)),
    "use_labels" = quote(to_numeric(d$gender, use_labels = NA)),
    "append" = quote(to_dummy(d, gender, append = NA)),
    "na.rm" = quote(w_mean(d, age, na.rm = NA)),
    "na.rm" = quote(w_sd(d$age, na.rm = "yes")),
    "excess" = quote(w_kurtosis(d, age, excess = NA))
  )
  for (i in seq_along(flag_calls)) {
    err <- expect_error(eval(flag_calls[[i]]), class = "rlang_error")
    expect_match(conditionMessage(err),
                 paste0("`", names(flag_calls)[i], "` must be TRUE or FALSE"),
                 fixed = TRUE, info = deparse(flag_calls[[i]]))
  }
  # the error names the user's function
  err <- expect_error(describe(d, age, na.rm = NA))
  expect_equal(rlang::call_name(err$call), "describe")
})

test_that("the read functions check their TRUE/FALSE arguments", {
  skip_if_not_installed("haven")
  sav <- tempfile(fileext = ".sav")
  write_spss(survey_data[1:5, 1:3], sav)
  expect_error(read_spss(sav, tag_na = NA), "`tag_na` must be TRUE or FALSE")
  expect_error(read_spss(sav, verbose = "x"), "`verbose` must be TRUE or FALSE")
})

# --- numbers -------------------------------------------------------------------

test_that("conf.level must be a single number between 0 and 1", {
  d <- survey_data
  wide <- data.frame(t1 = c(1, 3, 2, 5, 4, 6), t2 = c(2, 2, 4, 3, 6, 5),
                     t3 = c(3, 1, 5, 6, 2, 4))
  calls <- list(
    quote(binomial_test(d, gender, conf.level = 2)),
    quote(mann_whitney(d, age, group = gender, conf.level = 1.5)),
    quote(kruskal_wallis(d, age, group = education, conf.level = 95)),
    quote(friedman_test(wide, t1, t2, t3, conf.level = 95)),
    quote(wilcoxon_test(wide, t1, t2, conf.level = 95)),
    quote(oneway_anova(d, age, group = education, conf.level = "0.95")),
    quote(t_test(d, age, group = gender, conf.level = NA)),
    quote(pearson_cor(d, age, income, conf.level = 95)),
    quote(tukey_test(oneway_anova(d, age, group = education), conf.level = 95)),
    quote(scheffe_test(oneway_anova(d, age, group = education), conf.level = 0))
  )
  for (cl in calls) {
    expect_error(eval(cl), "`conf.level` must be a single number between 0 and 1",
                 info = deparse(cl))
  }
  # attributed to the user's function, not to an internal helper
  err <- expect_error(tukey_test(oneway_anova(d, age, group = education),
                                 conf.level = 95))
  expect_equal(rlang::call_name(err$call), "tukey_test")
  expect_error(binomial_test(d, gender, p = c(0.2, 0.3)),
               "`p` must be a single number between 0 and 1")
})

test_that("tidy() checks its arguments", {
  skip_if_not_installed("broom")
  fit <- linear_regression(survey_data, income ~ age)
  expect_error(broom::tidy(fit, conf.int = NA), "`conf.int` must be TRUE or FALSE")
  expect_error(broom::tidy(fit, conf.int = TRUE, conf.level = 2),
               "`conf.level` must be a single number")
})

test_that("probs must be numbers between 0 and 1", {
  expect_error(describe(survey_data, age, probs = 1.5),
               "`probs` must be numbers between 0 and 1")
  expect_error(w_quantile(survey_data, age, probs = 2),
               "`probs` must be numbers between 0 and 1")
  expect_error(w_quantile(survey_data$age, probs = c(0.5, NA)),
               "`probs` must be numbers between 0 and 1")
})

test_that("mu must be a single finite number", {
  expect_error(t_test(survey_data, age, mu = NA),
               "`mu` must be a single finite number")
  expect_error(t_test(survey_data, age, mu = c(1, 2)),
               "`mu` must be a single finite number")
  err <- expect_error(t_test(survey_data, age, mu = "a"))
  expect_equal(rlang::call_name(err$call), "t_test")
})

test_that("fisher_test() needs a positive whole number of replicates", {
  expect_error(fisher_test(survey_data, gender, region, B = 0,
                           simulate.p.value = TRUE),
               "`B` must be a positive whole number")
  expect_error(fisher_test(survey_data, gender, region, B = 2.5),
               "`B` must be a positive whole number")
})

# --- summary() arguments -------------------------------------------------------

test_that("summary() refuses misspelled or unknown arguments", {
  tt <- t_test(survey_data, age, group = gender)
  err <- expect_error(summary(tt, resuts = FALSE), "Unknown argument `resuts`")
  expect_match(conditionMessage(err), "Did you mean `results`", fixed = TRUE)
  expect_error(summary(tt, foo = 1), "The arguments of this `summary\\(\\)` are")
  expect_error(summary(tt, results = NA), "`results` must be TRUE or FALSE")
  expect_error(summary(tt, digits = -1), "`digits` must be a whole number")
  expect_error(summary(w_mean(survey_data, age), effectiv_n = FALSE),
               "Did you mean `effective_n`")
  expect_error(summary(w_quantile(survey_data, age), digts = 2),
               "Did you mean `digits`")
  # valid calls still work
  expect_s3_class(summary(tt, results = FALSE, digits = 2), "summary.t_test")
})

test_that("regression summaries accept the summary.lm()/summary.glm() arguments", {
  lin <- linear_regression(survey_data, income ~ age)
  expect_no_error(summary(lin, correlation = FALSE))
  expect_error(summary(lin, coeficients = FALSE), "Did you mean `coefficients`")
  survey_data$high <- as.integer(survey_data$life_satisfaction >= 4)
  logi <- logistic_regression(survey_data, high ~ age)
  expect_no_error(summary(logi, dispersion = 1))
  # predict.glm() calls summary(object, dispersion = NULL)
  expect_no_error(predict(logi, newdata = survey_data[1:3, ], se.fit = TRUE))
})

# --- post-hoc generics and write_xlsx(): unknown arguments ----------------------

test_that("post-hoc tests refuse misspelled arguments", {
  kw <- kruskal_wallis(survey_data, age, group = education)
  err <- expect_error(dunn_test(kw, p.adjust = "none"),
                      "Unknown argument `p.adjust` of `dunn_test\\(\\)`")
  expect_match(conditionMessage(err), "Did you mean `p_adjust`", fixed = TRUE)
  aov1 <- oneway_anova(survey_data, age, group = education)
  expect_error(tukey_test(aov1, foo = 1), "Unknown argument `foo`")
  expect_error(scheffe_test(aov1, foo = 1), "Unknown argument `foo`")
  expect_error(levene_test(aov1, cneter = "median"), "Did you mean `center`")
  tt <- t_test(survey_data, age, group = gender)
  expect_error(levene_test(tt, cneter = "median"), "Did you mean `center`")
  fr <- friedman_test(data.frame(a = 1:9, b = c(2:9, 1), c = 9:1), a, b, c)
  expect_error(pairwise_wilcoxon(fr, padjust = "holm"), "Did you mean `p_adjust`")
  # the documented arguments keep working
  expect_s3_class(dunn_test(kw, p_adjust = "none"), "dunn_test")
})

test_that("write_xlsx() refuses unknown arguments and checks its flags", {
  skip_if_not_installed("openxlsx2")
  f <- tempfile(fileext = ".xlsx")
  expect_error(write_xlsx(t_test(survey_data, age, group = gender), f,
                          sheet_name = "x"),
               "Unknown argument `sheet_name` of `write_xlsx\\(\\)`")
  expect_error(write_xlsx(survey_data[1:3, 1:2], f, lables = FALSE),
               "Did you mean `labels`")
  expect_error(write_xlsx(survey_data[1:3, 1:2], f, labels = NA),
               "`labels` must be TRUE or FALSE")
  expect_error(write_xlsx(survey_data[1:3, 1:2], f, overwrite = NA),
               "`overwrite` must be TRUE or FALSE")
  expect_error(write_xlsx(list(a = survey_data[1:3, 1:2]), f, foo = 1),
               "Unknown argument `foo`")
})

# --- correlations: na.rm --------------------------------------------------------

test_that("correlations accept na.rm = TRUE and explain na.rm = FALSE", {
  for (fn in list(pearson_cor, spearman_rho, kendall_tau)) {
    a <- fn(survey_data, age, income, na.rm = TRUE)
    b <- fn(survey_data, age, income)
    expect_equal(a$correlations, b$correlations)
    expect_error(fn(survey_data, age, income, na.rm = FALSE),
                 "always exclude missing values")
  }
  lw <- pearson_cor(survey_data, age, income, life_satisfaction,
                    use = "listwise", na.rm = TRUE)
  expect_equal(lw$correlations,
               pearson_cor(survey_data, age, income, life_satisfaction,
                           use = "listwise")$correlations)
  expect_warning(pearson_cor(survey_data, age, income, na.rm = "listwise"),
                 "deprecated")
})

# --- data = for post-hoc generics -----------------------------------------------

test_that("levene_test(data = ...) works like levene_test(data, ...)", {
  a <- levene_test(data = survey_data, age, group = education)
  b <- levene_test(survey_data, age, group = education)
  expect_equal(as.data.frame(a), as.data.frame(b))
  f <- function(dd) levene_test(data = dd, age, group = education,
                                weights = sampling_weight)
  expect_equal(as.data.frame(f(survey_data)),
               as.data.frame(levene_test(survey_data, age, group = education,
                                         weights = sampling_weight)))
})

test_that("post-hoc tests on data = show the test to run first", {
  err <- expect_error(dunn_test(data = survey_data, age, group = education),
                      "takes the result of `kruskal_wallis\\(\\)`")
  expect_match(conditionMessage(err), "kruskal_wallis(survey_data, age, group = education)",
               fixed = TRUE)
  expect_equal(rlang::call_name(err$call), "dunn_test")
  expect_error(tukey_test(data = survey_data, age, group = education),
               "takes the result of `oneway_anova\\(\\)`")
  expect_error(scheffe_test(data = survey_data, age, group = education),
               "takes the result of `oneway_anova\\(\\)`")
  expect_error(pairwise_wilcoxon(data = survey_data, a, b),
               "takes the result of `friedman_test\\(\\)`")
})

# --- errors name the user's function, not an internal helper --------------------

test_that("errors from internal helpers name the function the user called", {
  d <- survey_data
  calls <- list(
    rec = quote(rec(d, gender, rules = "1=2;; = 3")),
    rec = quote(rec(d$age, rules = "1=x")),
    row_means = quote(row_means(d, trust_government, min_valid = "a")),
    row_count = quote(row_count(d, gender, region, count = 1)),
    std = quote(std(d, age, method = "mad", weights = sampling_weight)),
    to_dummy = quote(to_dummy(d, gender, ref = "zzz")),
    logistic_regression = quote(logistic_regression(d, education ~ age)),
    read_xlsx = quote(read_xlsx(tempfile(fileext = ".csv")))
  )
  for (i in seq_along(calls)) {
    err <- expect_error(eval(calls[[i]]), class = "rlang_error")
    expect_equal(rlang::call_name(err$call), names(calls)[i],
                 info = deparse(calls[[i]]))
  }
})

test_that("internal helpers do not raise cli errors without a user call", {
  r_dir <- r_source_dir()
  skip_if(is.null(r_dir), "R/ source files not available")
  bad <- character(0)
  walk <- function(e, fn, file) {
    if (!is.call(e)) return()
    h <- e[[1]]
    nm <- if (is.name(h)) as.character(h) else
      if (rlang::is_call(h, "::")) as.character(h[[3]]) else ""
    if (nm == "cli_abort" && !"call" %in% names(e)) {
      bad <<- c(bad, paste0(basename(file), ": ", fn, "()"))
    }
    for (a in as.list(e)[-1]) if (!missing(a)) walk(a, fn, file)
  }
  for (f in list.files(r_dir, pattern = "\\.R$", full.names = TRUE)) {
    for (e in parse(f, keep.source = FALSE)) {
      if (rlang::is_call(e, c("<-", "=")) && is.name(e[[2]]) &&
          startsWith(as.character(e[[2]]), ".") &&
          rlang::is_call(e[[3]], "function")) {
        walk(e[[3]][[3]], as.character(e[[2]]), f)
      }
    }
  }
  expect_equal(unique(bad), character(0),
               info = "Use cli_abort(..., call = .user_env()) in internal helpers")
})
