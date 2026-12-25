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
