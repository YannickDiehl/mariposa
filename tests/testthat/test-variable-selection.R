# Every argument that takes variables uses tidyselect (.process_variables()
# for `...`, .select_vars() for named arguments), so the forms of dplyr work
# everywhere: a name, a string, all_of() and !! for names stored in a
# variable, selection helpers (#26).

d <- survey_data
d$q1 <- as.numeric(d$life_satisfaction)
d$q2 <- as.numeric(d$trust_government)
d$bin <- as.numeric(d$gender == "Female")
d$bin2 <- as.numeric(d$region == "East")

same_result <- function(a, b) {
  strip <- function(x) if (is.list(x)) x[setdiff(names(x), "call")] else x
  expect_equal(strip(a), strip(b), ignore_attr = TRUE)
}

# Each call with the variables as names, then as strings
calls <- list(
  frequency = list(quote(frequency(d, gender)),
                   quote(frequency(d, all_of(v1)))),
  t_test = list(quote(t_test(d, q1, group = gender)),
                quote(t_test(d, all_of("q1"), group = all_of(v1)))),
  crosstab = list(quote(crosstab(d, gender, region)),
                  quote(crosstab(d, all_of(v1), all_of(v2)))),
  fisher_test = list(quote(fisher_test(d[1:60, ], gender, region)),
                     quote(fisher_test(d[1:60, ], all_of(v1), !!v2))),
  mcnemar_test = list(quote(mcnemar_test(d, bin, bin2)),
                      quote(mcnemar_test(d, all_of("bin"), "bin2"))),
  ancova = list(quote(ancova(d, dv = q1, between = gender, covariate = age)),
                quote(ancova(d, dv = all_of("q1"), between = all_of(v1),
                             covariate = "age"))),
  factorial_anova = list(
    quote(factorial_anova(d, dv = q1, between = c(gender, region))),
    quote(factorial_anova(d, dv = !!"q1", between = all_of(c(v1, v2))))
  ),
  multiple_response = list(quote(multiple_response(d, bin, bin2, by = region)),
                           quote(multiple_response(d, bin, bin2, by = all_of(v2)))),
  linear_regression = list(
    quote(linear_regression(d, dependent = q1, predictors = c(age, income))),
    quote(linear_regression(d, dependent = all_of("q1"),
                            predictors = all_of(c("age", "income"))))
  ),
  logistic_regression = list(
    quote(logistic_regression(d, dependent = bin, predictors = age)),
    quote(logistic_regression(d, dependent = !!"bin", predictors = "age"))
  )
)

test_that("variables can be given as strings and with all_of() (#26)", {
  v1 <- "gender"
  v2 <- "region"
  for (fn in names(calls)) {
    expect_no_warning(by_name <- suppressMessages(eval(calls[[fn]][[1]])))
    expect_no_warning(by_string <- suppressMessages(eval(calls[[fn]][[2]])))
    same_result(by_string, by_name)
  }
})

test_that("all_of() works in a loop and in grouped data", {
  for (v in c("gender", "region")) {
    expect_no_warning(frequency(d, all_of(v)))
    expect_no_warning(crosstab(dplyr::group_by(d, education), all_of(v), interview_mode))
  }
})

test_that("a column has priority over an object of the same name", {
  gender <- "region"
  out <- suppressMessages(ancova(d, dv = q1, between = gender, covariate = age))
  expect_identical(names(out$descriptives)[1], "gender")
})

test_that("named arguments explain what they cannot use", {
  expect_error(crosstab(d, region == "East", gender), "is an expression")
  expect_error(crosstab(d, c(gender, education), region),
               "`row` must select exactly one variable")
  expect_error(ancova(d, dv = log(income), between = gender, covariate = age),
               "`dv` must name one variable")
  expect_error(linear_regression(d, dependent = log(income), predictors = age),
               "formula interface")
  expect_error(crosstab(d, gibtsnicht, region), "doesn't exist")
})
