# Internal oracles for the exact p-values of mann_whitney() and
# wilcoxon_test() and for the effect sizes of t_test(): full enumeration,
# replicated cases and closed formulas. They have no SPSS reference values,
# so they live outside the *-spss-validation.R files (Charter §8: no inline
# tolerances there).

# from test-mann-whitney-spss-validation.R
test_that("exact = TRUE with ties equals a full enumeration of all splits", {
  d <- survey_data[survey_data$id <= 16 & !is.na(survey_data$life_satisfaction), ]
  r <- mann_whitney(d, life_satisfaction, group = gender, exact = TRUE)$results
  x <- as.numeric(d$life_satisfaction)
  g1 <- as.integer(d$gender) == 1
  rk <- rank(x)
  n1 <- sum(g1)
  sums <- utils::combn(length(x), n1, function(i) sum(rk[i]))
  obs <- sum(rk[g1])
  e <- n1 * (length(x) + 1) / 2
  tol <- 1e-9
  expect_equal(r$p_exact_2sided,
               mean(abs(sums - e) >= abs(obs - e) - tol), tolerance = 1e-12)
  expect_equal(r$p_exact_1sided,
               if (obs > e) mean(sums >= obs - tol) else mean(sums <= obs + tol),
               tolerance = 1e-12)
  expect_equal(r$p_point, mean(abs(sums - obs) < tol), tolerance = 1e-12)
})

# from test-mann-whitney-spss-validation.R
test_that("exact = TRUE with case weights equals the replicated cases", {
  d <- data.frame(x = c(1, 2, 2, 3, 5, 4, 6), g = c(1, 1, 1, 2, 2, 2, 2),
                  w = c(2, 1, 3, 1, 2, 1, 1))
  rw <- mann_whitney(d, x, group = g, weights = w, exact = TRUE)$results
  rep_d <- d[rep(seq_len(nrow(d)), d$w), c("x", "g")]
  ru <- mann_whitney(rep_d, x, group = g, exact = TRUE)$results
  for (cl in c("p_exact", "p_exact_2sided", "p_exact_1sided", "p_point")) {
    expect_equal(rw[[cl]], ru[[cl]], tolerance = 1e-12)
  }
  expect_error(mann_whitney(d, x, group = g, exact = NA), "TRUE")
})

# from test-wilcoxon-test-spss-validation.R
test_that("exact = TRUE with tied differences equals a full sign enumeration", {
  d <- data.frame(a = c(1, 2, 3, 4, 5, 6, 7, 8, 9),
                  b = c(2, 4, 3, 6, 4, 8, 8, 11, 12))
  r <- wilcoxon_test(d, a, b, exact = TRUE)$results
  dd <- d$b - d$a
  dd <- dd[dd != 0]
  rk <- rank(abs(dd))
  signs <- as.matrix(expand.grid(rep(list(c(0, 1)), length(dd))))
  tplus <- as.vector(signs %*% rk)
  obs <- sum(rk[dd > 0])
  e <- sum(rk) / 2
  tol <- 1e-9
  expect_equal(r$p_exact_2sided, mean(abs(tplus - e) >= abs(obs - e) - tol),
               tolerance = 1e-12)
  expect_equal(r$p_exact_1sided,
               if (obs > e) mean(tplus >= obs - tol) else mean(tplus <= obs + tol),
               tolerance = 1e-12)
  expect_equal(r$p_point, mean(abs(tplus - obs) < tol), tolerance = 1e-12)
  out <- capture.output(print(summary(wilcoxon_test(d, a, b, exact = TRUE))))
  expect_true(any(grepl("Point Probability", out)))
})

# from test-t-test-spss-validation.R
test_that("Hedges' correction uses the exact gamma-function factor", {
  # small samples, where the approximation 1 - 3/(4m - 1) differs visibly
  d <- data.frame(y = c(1, 3, 4, 2, 6, 5, 7, 9), g = rep(c("a", "b"), each = 4))
  r <- t_test(d, y, group = g)$results
  m <- 6
  J <- gamma(m / 2) / (sqrt(m / 2) * gamma((m - 1) / 2))
  expect_equal(r$hedges_g, r$cohens_d * J, tolerance = 1e-12)
  # Glass's delta: SD of the second group
  expect_equal(r$glass_delta, r$mean_diff / sd(d$y[d$g == "b"]), tolerance = 1e-12)
})

# from test-wilcoxon-test-spss-validation.R
test_that("exact = TRUE with case weights equals the replicated cases", {
  d <- data.frame(a = c(1, 2, 3, 4, 5), b = c(3, 1, 5, 4, 9), w = c(2, 1, 3, 1, 2))
  rw <- wilcoxon_test(d, a, b, weights = w, exact = TRUE)$results
  ru <- wilcoxon_test(d[rep(1:5, d$w), ], a, b, exact = TRUE)$results
  for (cl in c("p_exact_2sided", "p_exact_1sided", "p_point")) {
    expect_equal(rw[[cl]], ru[[cl]], tolerance = 1e-12)
  }
})
