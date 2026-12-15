# Missing types (tagged NAs) are read from the values. The na_tag_map attribute
# only translates tags into original codes: bind_rows() drops it when the
# surveys use different codes, and haven::tagged_na() never sets it.

skip_if_not_installed("haven")

tna <- function(tag) haven::tagged_na(tag)
tags <- function(x) haven::na_tag(as.double(unclass(x)))

make_tagged <- function(map = NULL, format = NULL) {
  x <- haven::labelled(
    c(9, 9, tna("a"), tna("b"), NA),
    labels = c("No-one" = 9, "Refused" = tna("a"), "Do not know" = tna("b")),
    label = "Benefits received"
  )
  attr(x, "na_tag_map") <- map
  attr(x, "na_tag_format") <- format
  x
}

# Two waves with the same meaning per tag but different codes
make_waves <- function() {
  w1 <- set_na(data.frame(wave = 1, x = haven::labelled(
    c(1, 97, 98), c(Yes = 1, Refused = 97, DK = 98))), x = c(97, 98))
  w2 <- set_na(data.frame(wave = 2, x = haven::labelled(
    c(1, -9, -8), c(Yes = 1, Refused = -9, DK = -8))), x = c(-9, -8))
  dplyr::bind_rows(w1, w2)
}

missing_rows <- function(result) {
  r <- result$results
  r[r$is_na_row, c("na_display_value", "label", "freq")]
}


# ---- frequency() ------------------------------------------------------------

test_that("frequency() lists tagged NAs without na_tag_map (#25)", {
  rows <- missing_rows(frequency(data.frame(x = make_tagged()), x))
  expect_identical(rows$na_display_value, c("NA(a)", "NA(b)", "NA", "NA(total)"))
  expect_identical(rows$label, c("Refused", "Do not know", "", "Total Missing"))
  expect_equal(rows$freq, c(1, 1, 1, 3))

  out <- capture.output(print(summary(frequency(data.frame(x = make_tagged()), x))))
  expect_true(any(grepl("NA\\(a\\) +\\| Refused", out)))
  expect_true(any(grepl("System", out)))
})

test_that("the na_tag_map only changes the displayed code", {
  plain <- missing_rows(frequency(data.frame(x = make_tagged()), x))
  shown <- function(map, format) {
    rows <- missing_rows(frequency(data.frame(x = make_tagged(map, format)), x))
    expect_identical(rows[c("label", "freq")], plain[c("label", "freq")])
    rows$na_display_value[1:2]
  }
  expect_identical(shown(c(a = 97, b = 98), "spss"), c("97", "98"))
  expect_identical(shown(c(a = ".a", b = ".b"), "stata"), c(".a", ".b"))
  # a tag the map does not list
  expect_identical(shown(c(a = 97), "spss"), c("97", "NA(b)"))
  expect_identical(shown(c(a = ".a"), "stata"), c(".a", ".b"))
  expect_identical(shown(c(a = ".A"), "sas"), c(".A", ".B"))
})

test_that("frequency() counts missing types with weights and groups", {
  d <- data.frame(x = make_tagged(), w = c(1, 1, 2, 3, 0.5), g = c(1, 1, 1, 2, 2))
  expect_equal(missing_rows(frequency(d, x, weights = w))$freq, c(2, 3, 0.5, 5.5))

  grouped <- frequency(dplyr::group_by(d, g), x)$results
  expect_equal(grouped$freq[grouped$na_display_value %in% "NA(a)"], 1)
  expect_equal(grouped$g[grouped$na_display_value %in% "NA(a)"], 1)
  expect_equal(grouped$g[grouped$na_display_value %in% "NA(b)"], 2)
})

test_that("frequency() leaves ordinary missing values alone", {
  for (x in list(c(1, 2, NA), c(1L, NA), c(1, NaN), c("a", NA),
                 haven::labelled(c(1, 2, NA), c(One = 1, Two = 2)))) {
    r <- frequency(data.frame(x = x), x)$results
    expect_false("is_na_row" %in% names(r))
    expect_equal(sum(r$freq[is.na(r$value)]), 1)
  }
})

test_that("missing types survive bind_rows() of waves with different codes", {
  d <- make_waves()
  expect_null(attr(d$x, "na_tag_map"))
  rows <- missing_rows(frequency(d, x))
  expect_identical(rows$label, c("Refused", "DK", "Total Missing"))
  expect_equal(rows$freq, c(2, 2, 4))
})


# ---- codebook() -------------------------------------------------------------

test_that("codebook() lists tagged NAs without na_tag_map", {
  cb <- codebook(data.frame(x = make_tagged()), view = FALSE)
  row <- cb$codebook
  expect_identical(row$na_values[[1]], c("NA(a)", "NA(b)"))
  expect_identical(row$na_labels[[1]],
                   c("NA(a)" = "Refused", "NA(b)" = "Do not know"))
  expect_identical(row$n_system_na, 1L)
  expect_identical(row$value_labels[[1]], c("9" = "No-one"))
  expect_match(as.character(cb$html), "NA(a)", fixed = TRUE)
  out <- capture.output(print(summary(cb)))
  expect_true(any(grepl("NA(a) = Refused (n = 1)", out, fixed = TRUE)))
})

test_that("codebook() works for tagged NAs without any labels", {
  cb <- codebook(data.frame(x = c(1, tna("a")), y = tna("b")), view = FALSE)
  expect_identical(cb$codebook$na_values, list("NA(a)", "NA(b)"))
  expect_length(cb$codebook$na_labels[[1]], 0)
})


# ---- val_labels(.add = TRUE) ------------------------------------------------

test_that("val_labels(.add = TRUE) matches tagged NAs by tag (#23)", {
  add <- function(...) {
    out <- val_labels(data.frame(x = make_tagged()), x = c(...), .add = TRUE)
    labels <- attr(out$x, "labels")
    stats::setNames(names(labels), ifelse(is.na(labels), tags(labels), unclass(labels)))
  }
  expect_identical(add(Unsure = tna("b")),
                   c("9" = "No-one", a = "Refused", b = "Unsure"))
  expect_identical(add("Not asked" = tna("c")),
                   c("9" = "No-one", a = "Refused", b = "Do not know", c = "Not asked"))
  expect_identical(add(None = 9, Declined = tna("a")),
                   c(b = "Do not know", "9" = "None", a = "Declined"))
  expect_identical(add(Other = 1),
                   c("9" = "No-one", a = "Refused", b = "Do not know", "1" = "Other"))
})


# ---- rec(), copy_labels(), ... ----------------------------------------------

test_that("transformations keep missing types without na_tag_map", {
  x <- make_tagged()
  for (out in list(rec(x, rules = "9=1"), rec(x, rules = "else=copy"),
                   to_numeric(x, keep_labels = TRUE), to_labelled(x),
                   set_na(x, 5, tag = FALSE))) {
    expect_identical(tags(out), tags(x))
    labels <- attr(out, "labels")
    expect_identical(names(labels)[is.na(labels)], c("Refused", "Do not know"))
  }
  expect_identical(missing_rows(frequency(
    data.frame(x = rec(make_waves()$x, rules = "1=2")), x))$freq, c(2, 2, 4))
})

test_that("copy_labels() restores labels without na_tag_map", {
  source <- data.frame(x = make_tagged())
  plain <- data.frame(x = as.numeric(source$x))
  expect_identical(copy_labels(plain, source)$x, source$x)

  # tags the source does not know still block the copy
  other <- data.frame(x = c(9, tna("z")))
  expect_null(attr(copy_labels(other, source)$x, "labels"))
})
