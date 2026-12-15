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


# ---- set_na() ---------------------------------------------------------------

test_that("set_na() never reuses the tag of an existing missing type", {
  for (map in list(NULL, c(a = ".a"), c(b = 5))) {
    x <- haven::labelled(c(1, tna("a"), 98),
                         c(Yes = 1, Refused = tna("a"), DK = 98))
    attr(x, "na_tag_map") <- map
    for (out in list(set_na(x, 98), set_na(data.frame(x = x), 98)$x,
                     set_na(data.frame(x = x), x = 98)$x)) {
      expect_length(unique(tags(out)[2:3]), 2)
      expect_identical(tags(out)[2], "a")
      labels <- attr(out, "labels")
      expect_identical(names(labels)[match(tags(out)[2:3], tags(labels))],
                       c("Refused", "DK"))
      expect_equal(as.numeric(untag_na(out))[3], 98)
    }
  }
  # a tag that only has a label is taken, too
  x <- haven::labelled(c(1, 98), c(Refused = tna("a"), DK = 98))
  expect_identical(tags(set_na(x, 98)), c(NA, "b"))
})

test_that("set_na() can be repeated on a data frame", {
  once <- set_na(data.frame(x = c(1, 97, 98), y = c(98, 1, 1)), 97, 98)
  twice <- set_na(set_na(data.frame(x = c(1, 97, 98), y = c(98, 1, 1)), 97), 98)
  expect_identical(as.numeric(untag_na(twice$x)), c(1, 97, 98))
  expect_identical(is.na(twice$x), is.na(once$x))
  expect_identical(is.na(twice$y), is.na(once$y))
  expect_length(unique(tags(twice$x)[2:3]), 2)
})

test_that("set_na() sets a code missing that was declared before", {
  x <- set_na(haven::labelled(c(1, 97), c(Refused = 97)), 97)
  x[1] <- 97
  out <- set_na(x, 97)
  expect_identical(tags(out), c("a", "a"))
  expect_identical(attr(out, "na_tag_map"), c(a = 97))
  expect_identical(names(attr(out, "labels")), "Refused")
  expect_identical(set_na(out, 97), out)
})

test_that("missing types are listed by code after repeated set_na()", {
  x <- set_na(set_na(c(-9, -8, -7, 1), -8), -9, -7)
  expect_identical(missing_rows(frequency(data.frame(x = x), x))$na_display_value,
                   c("-9", "-8", "-7", "NA(total)"))
  expect_equal(na_frequencies(x)$code, c(-9, -8, -7))
})

test_that("set_na() warns when the tags of a variable are used up", {
  x <- set_na(as.numeric(1:70), 1:40)
  expect_warning(out <- set_na(x, 41:70), "22 tag slots")
  expect_length(unique(tags(out)[1:62]), 62)
  expect_identical(as.numeric(out)[63:70], as.numeric(63:70))
})

test_that("native Stata types and numeric codes work together", {
  path <- withr::local_tempfile(fileext = ".dta")
  haven::write_dta(data.frame(x = haven::labelled(
    c(1, -9, tna("a"), tna("b"), NA),
    c(Yes = 1, Refused = tna("a"), DK = tna("b"), "No answer" = -9))), path)

  later <- set_na(read_stata(path, verbose = FALSE), -9)
  at_import <- read_stata(path, tag_na = -9, verbose = FALSE)
  expect_identical(tags(at_import$x), tags(later$x))

  rows <- missing_rows(frequency(later, x))
  expect_identical(rows$na_display_value, c("-9", ".a", ".b", "NA", "NA(total)"))
  expect_identical(rows$label[1:3], c("No answer", "Refused", "DK"))
  expect_equal(rows$freq, c(1, 1, 1, 1, 4))
  expect_identical(codebook(later, view = FALSE)$codebook$na_values[[1]],
                   c("-9", ".a", ".b"))

  back <- untag_na(later$x)
  expect_equal(as.numeric(back)[2], -9)
  expect_identical(tags(back), c(NA, NA, "a", "b", NA))
})


test_that("set_na() keeps the label of a code that does not occur", {
  d <- data.frame(x = haven::labelled(c(1, 97), c(Refused = 97, DK = 98)))
  out <- set_na(d, 97, 98)
  expect_identical(attr(out$x, "na_tag_map"), c(a = 97, b = 98))
  expect_identical(attr(untag_na(out$x), "labels"), c(Refused = 97, DK = 98))

  path <- withr::local_tempfile(fileext = ".sav")
  suppressMessages(write_spss(out, path))
  expect_identical(attr(haven::read_sav(path, user_na = TRUE)$x, "labels"),
                   c(Refused = 97, DK = 98))
})

test_that("set_na() does not mix codes for all and for single variables", {
  expect_error(set_na(data.frame(x = c(1, -9), y = 1), -9, x = -8), "Cannot mix")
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
