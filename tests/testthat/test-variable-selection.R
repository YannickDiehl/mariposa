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


# ---- found by independent testing ---------------------------------------------

test_that("wilcoxon_test() takes exactly one variable for x and y", {
  expect_error(wilcoxon_test(d, x = c(q1, q2), y = trust_science),
               "`x` must select exactly one variable")
  expect_error(wilcoxon_test(d, x = any_of("nope"), y = q2), "selects none")
  expect_error(wilcoxon_test(d, x = q1 * 2, y = q2), "is an expression")
})

test_that("controls and predictors explain expressions", {
  expect_error(partial_cor(d, q1, q2, controls = log(age)), "is an expression")
  expect_error(linear_regression(d, dependent = q1, predictors = log(income)),
               "formula interface")
})

test_that("selection errors name the user's function", {
  call_of <- function(expr) {
    cnd <- tryCatch(expr, error = function(e) e)
    rlang::call_name(cnd$call)
  }
  expect_identical(call_of(t_test(d, q1, group = gendr)), "t_test")
  expect_identical(call_of(describe(d, agee)), "describe")
  expect_identical(call_of(crosstab(d, gendr, region)), "crosstab")
  expect_identical(call_of(levene_test(d, q1x, group = gender)), "levene_test")
})

test_that("weights = NULL from a variable means unweighted", {
  wrapper <- function(df, w = NULL) describe(df, age, weights = w)
  expect_equal(wrapper(d)$results, describe(d, age)$results)
  no_weights <- NULL
  expect_equal(describe(d, age, weights = no_weights)$results,
               describe(d, age)$results)
  expect_error(describe(d, age, weights = where(is.double)),
               "must be one column")
})

test_that("a user column named like an internal helper column is kept", {
  d2 <- d
  d2$.wt <- d2$age
  d2$age2 <- d2$age
  coef_of <- function(f) {
    tab <- as.data.frame(suppressMessages(
      linear_regression(d2, f, weights = sampling_weight)))
    tab[2, "B"]
  }
  expect_equal(coef_of(q1 ~ .wt), coef_of(q1 ~ age2))

  lg <- d
  lg$hi <- as.numeric(lg$q1 >= 4)
  lg$.mu0 <- lg$income
  out <- as.data.frame(suppressMessages(
    logistic_regression(lg, hi ~ .mu0 + age, weights = sampling_weight)))
  expect_true(".mu0" %in% out$Term)
})

test_that("ANOVA functions explain unusual variable names", {
  ds <- data.frame(`my var` = d$q1, `grp x` = d$gender, region = d$region,
                   check.names = FALSE)
  expect_error(factorial_anova(ds, dv = "my var", between = c("grp x", "region")),
               "without spaces or special characters")
  expect_error(factorial_anova(d, dv = q1, between = c(q1, gender)),
               "both the dependent variable and a factor")
  expect_error(ancova(d, dv = q1, between = gender, covariate = q1),
               "both a covariate")
})

test_that("the group variable is not tested against itself", {
  d3 <- d
  d3$edu <- as.numeric(d3$education)
  d3$sex <- as.numeric(d3$gender)
  expect_message(both <- oneway_anova(d3, age, edu, group = edu),
                 "is the `group` variable")
  expect_equal(both$results, oneway_anova(d3, age, group = edu)$results)
  expect_equal(suppressMessages(kruskal_wallis(d3, age, edu, group = edu))$results,
               kruskal_wallis(d3, age, group = edu)$results)
  expect_equal(suppressMessages(mann_whitney(d3, age, sex, group = sex))$results,
               mann_whitney(d3, age, group = sex)$results)
  expect_error(suppressMessages(t_test(d3, sex, group = sex)),
               "No variables left")
})

test_that("label functions work when called through a wrapper", {
  set_label <- function(df, ...) var_label(df, ...)
  set_values <- function(df, ...) val_labels(df, ...)
  run <- function() {
    lab <- "Alter"
    codes <- c(Young = 18)
    list(set_label(d, age = lab), set_values(d, age = codes))
  }
  out <- run()
  expect_identical(attr(out[[1]]$age, "label"), "Alter")
  expect_identical(attr(out[[2]]$age, "labels"), c(Young = 18))

  sn <- data.frame(x1 = c(-9, 1, 2))
  nm <- "x1"
  expect_true(is.na(set_na(sn, !!nm := -9)$x1[1]))
  expect_true(is.na(set_na(sn, !!!list(x1 = -9))$x1[1]))
})

test_that("effect sizes and grouped models explain wrong input", {
  expect_error(cramers_v(d, gender, region, education),
               "`cramers_v\\(\\)` needs exactly two variables")
  expect_error(goodman_gamma(d, all_of("education")), "needs exactly two")
  expect_error(dplyr::group_by(d, gender) |> linear_regression(age ~ gender + income),
               "grouping variable and cannot be in the model")
})

test_that("a factor group variable in the selection is left out too", {
  expect_message(out <- t_test(d, q1, gender, group = gender),
                 "is the `group` variable")
  expect_equal(out$results, t_test(d, q1, group = gender)$results)
  expect_equal(suppressMessages(mann_whitney(d, q1, gender, group = gender))$results,
               mann_whitney(d, q1, group = gender)$results)
})

test_that("a column named like a TRUE/FALSE argument gets a hint", {
  d4 <- data.frame(tag = c(-9, 1), drop_na = c(1, 2))
  expect_error(set_na(d4, tag = -9), "To use the column `tag`")
  expect_error(val_labels(d4, drop_na = c(a = 1)), "To use the column `drop_na`")
  expect_true(is.na(set_na(d4, !!"tag" := -9)$tag[1]))
})

test_that("weights accept a column name given as an expression", {
  expect_equal(describe(d, age, weights = c("sampling_weight"))$results,
               describe(d, age, weights = sampling_weight)$results)
  expect_error(describe(d, age, weights = starts_with("samp")),
               "must be one column")
})

test_that("regressions explain predictors with a single category", {
  expect_error(linear_regression(dplyr::filter(d, gender == "Male"), age ~ income + gender),
               "only one category")
})
