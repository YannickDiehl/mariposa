# =============================================================================
# Output of phi(), cramers_v() and goodman_gamma()
# =============================================================================
# The three helpers return a number that prints like the other results
# (title, variables, p, N) and behaves like a plain number everywhere else:
# in calculations, in summarise() and when results are combined.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)

data(survey_data, envir = environment())

out_of <- function(x) capture.output(print(x))

test_that("the effect sizes print title, value, p and N", {
  full <- chi_square(survey_data, education, life_satisfaction)$results
  expect_identical(
    out_of(goodman_gamma(survey_data, education, life_satisfaction)),
    c("Goodman-Kruskal Gamma: education x life_satisfaction",
      "  gamma = 0.292 (small), p < 0.001 ***, N = 2421",
      "Use summary() for detailed output.")
  )
  expect_identical(
    out_of(cramers_v(survey_data, education, life_satisfaction))[1:2],
    c("Cramer's V: education x life_satisfaction",
      sprintf("  V = %.3f (small), p < 0.001 ***, N = 2421", full$cramers_v))
  )
  # Phi can exceed 1 beyond 2x2 tables, so it gets no verbal label there
  expect_identical(
    out_of(phi(survey_data, education, life_satisfaction))[1:2],
    c("Phi: education x life_satisfaction",
      sprintf("  phi = %.3f, p < 0.001 ***, N = 2421", full$phi))
  )
  expect_match(out_of(phi(survey_data, gender, region))[2], "(negligible)",
               fixed = TRUE)
  expect_match(print(phi(survey_data, gender, region), digits = 5) |>
                 capture.output() |> paste(collapse = " "),
               "phi = -?0\\.[0-9]{5} ")
})

test_that("weighted and grouped effect sizes are labelled", {
  g <- goodman_gamma(survey_data, education, life_satisfaction,
                     weights = sampling_weight)
  expect_match(out_of(g)[1], "[Weighted]", fixed = TRUE)
  expect_match(out_of(summary(g))[2], "^Weighted Goodman-Kruskal Gamma")

  g <- goodman_gamma(group_by(survey_data, region), education, life_satisfaction)
  o <- out_of(g)
  expect_identical(o[c(1, 4)], c("[region = East]", "[region = West]"))
  expect_length(grep("gamma = ", o), 2)
  expect_length(grep("^Group: region", out_of(summary(g))), 2)
})

test_that("summary() shows the measure with p, N and interpretation", {
  s <- out_of(summary(goodman_gamma(survey_data, education, life_satisfaction)))
  expect_true(any(grepl("- Variables: education x life_satisfaction", s, fixed = TRUE)))
  expect_true(any(grepl("^Gamma +0\\.292 +<\\.001 +\\*\\*\\* +2421 +Small$", s)))
  expect_true(any(grepl("Signif. codes", s, fixed = TRUE)))
  expect_false(any(grepl("1st Qu", s, fixed = TRUE)))
  s2 <- out_of(summary(goodman_gamma(survey_data, education, life_satisfaction),
                       digits = 5))
  expect_true(any(grepl("0.29209", s2, fixed = TRUE)))
})

test_that("a table that cannot be tested says so", {
  d <- mutate(survey_data, const = 1)
  expect_warning(g <- goodman_gamma(d, const, region), "const")
  expect_match(out_of(g)[2], "not computed (const has only one observed category)",
               fixed = TRUE)
  expect_no_error(out_of(summary(g)))
  expect_true(is.na(g))
})

test_that("the effect sizes behave like plain numbers", {
  g <- goodman_gamma(survey_data, education, life_satisfaction)
  v <- chi_square(survey_data, education, life_satisfaction)$results$gamma
  expect_true(is.numeric(g))
  # calculations drop the p-value and N, which belong to the original number
  expect_identical(g * 2, v * 2)
  expect_identical(1 - g, 1 - v)
  expect_identical(-g, -v)
  expect_identical(round(g, 2), round(v, 2))
  expect_identical(abs(g), v)
  expect_identical(g > 0.2, TRUE)
  expect_identical(as.numeric(g), v)
  expect_identical(g[[1]], v)
  expect_identical(g[1], v)
  expect_identical(c(g, 1), c(v, 1))
  expect_identical(sprintf("%.3f", g), "0.292")
  by_region <- goodman_gamma(group_by(survey_data, region), education,
                             life_satisfaction)
  expect_identical(names(by_region), c("East", "West"))
  expect_type(by_region["East"], "double")
  expect_false(is.object(by_region["East"]))
})

test_that("the effect sizes work in summarise(), mutate() and bind_rows()", {
  gamma_of <- function(d) goodman_gamma(d, education, life_satisfaction)
  by_region <- gamma_of(group_by(survey_data, region))
  s <- survey_data %>% group_by(region) %>%
    summarise(g = gamma_of(pick(everything())))
  expect_identical(s$g, unname(as.numeric(by_region)))
  b <- bind_rows(tibble(g = gamma_of(survey_data)),
                 tibble(g = cramers_v(survey_data, gender, region)),
                 tibble(g = 0.5))
  expect_false(is.object(b$g))
  expect_identical(b$g[3], 0.5)
  m <- mutate(head(survey_data, 3), g = gamma_of(survey_data))
  expect_length(m$g, 3)
  expect_no_error(out_of(m$g))
  expect_no_error(out_of(data.frame(g = gamma_of(survey_data))))
})

test_that("goodman_gamma() does not warn about the chi-square approximation", {
  d <- survey_data[1:40, ]
  expect_warning(chi_square(d, education, life_satisfaction), "expected count < 5")
  expect_no_warning(goodman_gamma(d, education, life_satisfaction))
  # phi() and cramers_v() report the p-value of that very test
  expect_warning(cramers_v(d, education, life_satisfaction), "expected count < 5")
  expect_warning(phi(d, education, life_satisfaction), "expected count < 5")
})

test_that("the effect sizes can be exported as a table", {
  g <- goodman_gamma(group_by(survey_data, region), education, life_satisfaction)
  df <- as.data.frame(g)
  expect_identical(names(df)[1:7], c("region", "var1", "var2", "measure",
                                     "value", "p_value", "n"))
  expect_identical(df$value, unname(as.numeric(g)))
  expect_identical(data.frame(v = g[1])$v, df$value[1])
  one <- cramers_v(survey_data, gender, region)
  expect_identical(data.frame(v = one)$v, as.numeric(one))
  skip_if_not_installed("broom")
  expect_true(all(c("estimate", "p.value") %in% names(broom::tidy(g))))
})
