# =============================================================================
# multiple_response — SPSS VALIDATION (SPSS 32 MULT RESPONSE)
# =============================================================================
# References:
#   multiple_response_output.txt  M1 frequencies, M2 BY gender (/BASE=CASES),
#                                 M3 frequencies weighted by sampling_weight
#   weights_parity_output.txt     S8a frequencies weighted by w_wide
# Set: gov, media, science = trust rating >= 4 (dichotomy set, counted 1),
# as in tests/spss_reference/syntax/spss32_pending_references.sps.
#
# Every value SPSS prints is asserted: Case Summary (valid / missing / total
# N and percent), Frequencies (responses N and percent, percent of cases,
# totals) and the BY crosstab (count, % within gender, totals). SPSS's
# valid cases are the cases with at least one counted value (1867 of 2500).
# Weighted counts are sums of weights; SPSS prints them rounded.
#
# Further property checks: case rule, grouped = subset (SPLIT FILE),
# counted values, input contracts.
# =============================================================================

library(testthat)
library(dplyr)
library(mariposa)


data(survey_data, envir = environment())
mr_data <- survey_data %>%
  mutate(
    gov     = as.integer(trust_government >= 4),
    media   = as.integer(trust_media >= 4),
    science = as.integer(trust_science >= 4),
    trust_gov_high   = gov,
    trust_media_high = media,
    trust_sci_high   = science,
    w_wide = 0.35 + (id %% 10) * 0.30
  )

# Case Summary: valid N, valid %, missing N, missing %, total N.
# Frequencies: per option responses N, responses %, percent of cases; last
# row Total.
mr_ref <- list(
  # multiple_response_output.txt:35, 42-45
  M1 = list(case = c(1867, 74.7, 633, 25.3, 2500),
            freq = rbind(gov     = c(583, 23.0, 31.2),
                         media   = c(470, 18.6, 25.2),
                         science = c(1479, 58.4, 79.2),
                         Total   = c(2532, 100.0, 135.6))),
  # multiple_response_output.txt:137, 145-148 (sampling_weight)
  M3 = list(case = c(1879, 74.7, 638, 25.3, 2516),
            freq = rbind(gov     = c(586, 22.9, 31.2),
                         media   = c(477, 18.7, 25.4),
                         science = c(1490, 58.4, 79.3),
                         Total   = c(2553, 100.0, 135.9))),
  # weights_parity_output.txt:2184, 2192-2195 (w_wide)
  S8a = list(case = c(3168, 74.5, 1082, 25.5, 4250),
             freq = rbind(trust_gov_high   = c(994, 23.2, 31.4),
                          trust_media_high = c(785, 18.3, 24.8),
                          trust_sci_high   = c(2509, 58.5, 79.2),
                          Total            = c(4288, 100.0, 135.4)))
)

assert_mr_case_summary <- function(r, ref, case) {
  total <- r$n_cases + r$n_missing
  assert_spss(r$n_cases, ref[1], tier = "display", precision = 0,
              label = paste(case, "valid N"))
  assert_spss(r$n_cases / total * 100, ref[2], tier = "display", precision = 1,
              label = paste(case, "valid percent"))
  assert_spss(r$n_missing, ref[3], tier = "display", precision = 0,
              label = paste(case, "missing N"))
  assert_spss(r$n_missing / total * 100, ref[4], tier = "display", precision = 1,
              label = paste(case, "missing percent"))
  assert_spss(total, ref[5], tier = "display", precision = 0,
              label = paste(case, "total N"))
}

assert_mr_frequencies <- function(r, ref, case) {
  res <- r$results
  for (o in setdiff(rownames(ref), "Total")) {
    row <- res[res$Option == o, ]
    assert_spss(row$n, ref[o, 1], tier = "display", precision = 0,
                label = sprintf("%s %s responses N", case, o))
    assert_spss(row$pct_responses, ref[o, 2], tier = "display", precision = 1,
                label = sprintf("%s %s responses percent", case, o))
    assert_spss(row$pct_cases, ref[o, 3], tier = "display", precision = 1,
                label = sprintf("%s %s percent of cases", case, o))
  }
  assert_spss(r$n_responses, ref["Total", 1], tier = "display", precision = 0,
              label = paste(case, "total responses N"))
  assert_spss(sum(res$pct_responses), ref["Total", 2], tier = "display",
              precision = 1, label = paste(case, "total responses percent"))
  assert_spss(sum(res$pct_cases), ref["Total", 3], tier = "display",
              precision = 1, label = paste(case, "total percent of cases"))
}


test_that("M1: unweighted frequencies match SPSS 32", {
  r <- multiple_response(mr_data, gov, media, science)
  assert_mr_case_summary(r, mr_ref$M1$case, "M1")
  assert_mr_frequencies(r, mr_ref$M1$freq, "M1")
})


test_that("M2: crosstab BY gender matches SPSS 32", {
  r <- multiple_response(mr_data, gov, media, science, by = gender)
  # multiple_response_output.txt:87 (Case Summary)
  assert_mr_case_summary(r, mr_ref$M1$case, "M2")
  # multiple_response_output.txt:93-99: count | % within gender
  ref <- list(
    gov     = rbind(Male = c(280, 32.0), Female = c(303, 30.5)),
    media   = rbind(Male = c(213, 24.4), Female = c(257, 25.9)),
    science = rbind(Male = c(692, 79.2), Female = c(787, 79.3))
  )
  br <- r$by_results
  for (o in names(ref)) {
    for (g in rownames(ref[[o]])) {
      row <- br[br$Option == o & br$by_level == g, ]
      assert_spss(row$n, ref[[o]][g, 1], tier = "display", precision = 0,
                  label = sprintf("M2 %s / %s count", o, g))
      assert_spss(row$pct_cases, ref[[o]][g, 2], tier = "display", precision = 1,
                  label = sprintf("M2 %s / %s %% within gender", o, g))
    }
    # Total column
    assert_spss(r$results$n[r$results$Option == o],
                c(gov = 583, media = 470, science = 1479)[[o]],
                tier = "display", precision = 0,
                label = sprintf("M2 %s total count", o))
  }
  # Total row: respondents per column and overall
  assert_spss(unique(br$n_cases_level[br$by_level == "Male"]), 874,
              tier = "display", precision = 0, label = "M2 respondents Male")
  assert_spss(unique(br$n_cases_level[br$by_level == "Female"]), 993,
              tier = "display", precision = 0, label = "M2 respondents Female")
  assert_spss(r$n_cases, 1867, tier = "display", precision = 0,
              label = "M2 respondents total")
})


test_that("M3: frequencies weighted by sampling_weight match SPSS 32", {
  r <- multiple_response(mr_data, gov, media, science, weights = sampling_weight)
  assert_mr_case_summary(r, mr_ref$M3$case, "M3")
  assert_mr_frequencies(r, mr_ref$M3$freq, "M3")
})


test_that("S8a: frequencies weighted by a wide-range weight match SPSS 32", {
  r <- multiple_response(mr_data, trust_gov_high, trust_media_high,
                         trust_sci_high, weights = w_wide)
  assert_mr_case_summary(r, mr_ref$S8a$case, "S8a")
  assert_mr_frequencies(r, mr_ref$S8a$freq, "S8a")
})


test_that("Cases without a mention are missing, partially missing cases stay valid", {
  d <- tibble(
    a = c(1, 0, NA, NA, 1, 0),
    b = c(0, 1, NA, 1, NA, 0)
  )
  r <- multiple_response(d, a, b)
  # Case 3 (all NA) and case 6 (no mention) are missing; cases 4 and 5 are
  # valid with one usable indicator
  assert_spss_count(r$n_cases, 4L, label = "valid cases (at least one mention)")
  assert_spss_count(r$n_missing, 2L, label = "missing cases (no mention)")
  assert_spss_count(r$results$n[r$results$Option == "a"], 2L,
                    label = "mentions a (NA indicator adds nothing)")
  assert_spss_count(r$results$n[r$results$Option == "b"], 2L,
                    label = "mentions b")
  expect_equal(r$results$pct_cases, c(50, 50))

  # Weighted: missing is the sum of the weights of the other cases
  d$w <- c(1, 2, 3, 4, 5, 6)
  rw <- multiple_response(d, a, b, weights = w)
  expect_equal(rw$n_cases, 1 + 2 + 4 + 5)
  expect_equal(rw$n_missing, 3 + 6)
})


test_that("Grouped results equal per-subset ungrouped results (SPSS SPLIT FILE)", {
  rg <- mr_data |> group_by(region) |> multiple_response(gov, media, science)
  for (g in unique(mr_data$region)) {
    sub <- mr_data[mr_data$region == g, ]
    ru <- multiple_response(sub, gov, media, science)
    rows <- rg$results[rg$results$region == g, ]
    for (i in seq_len(nrow(rows))) {
      assert_spss(rows$n[i], ru$results$n[i], tier = "display", precision = 6,
                  label = sprintf("grouped mentions == subset (%s, %s)",
                                  g, rows$Option[i]))
      assert_spss(rows$pct_cases[i], ru$results$pct_cases[i],
                  tier = "display", precision = 6,
                  label = sprintf("grouped %% of cases == subset (%s, %s)",
                                  g, rows$Option[i]))
    }
  }
})


test_that("Weighted grouped frequencies equal per-subset weighted results", {
  rg <- mr_data |> group_by(region) |>
    multiple_response(gov, media, science, weights = sampling_weight)
  g <- unique(mr_data$region)[1]
  sub <- mr_data[mr_data$region == g, ]
  ru <- multiple_response(sub, gov, media, science, weights = sampling_weight)
  rows <- rg$results[rg$results$region == g, ]
  for (i in seq_len(nrow(rows))) {
    assert_spss(rows$n[i], ru$results$n[i], tier = "display", precision = 6,
                label = sprintf("weighted grouped mentions == subset (%s)",
                                rows$Option[i]))
  }
})


test_that("counted values other than 1 work", {
  d <- tibble(a = c(2, 2, 0, 1), b = c(0, 2, 2, 2))
  r <- multiple_response(d, a, b, counted = 2)
  assert_spss_count(round(r$results$n[r$results$Option == "a"]), 2L,
                    label = "counted = 2 mentions a")
  assert_spss_count(round(r$results$n[r$results$Option == "b"]), 3L,
                    label = "counted = 2 mentions b")
})


test_that("Input contracts error clearly", {
  expect_error(multiple_response(mr_data, gov), "at least two")
  expect_error(multiple_response(mr_data, gov, media, by = gov),
               "cannot be part of the set")
})
