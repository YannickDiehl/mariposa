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


# ---- set_na() with chosen tags ----------------------------------------------

coded <- function() {
  haven::labelled(c(1, 97, 98, 99),
                  c(Yes = 1, Refused = 97, DK = 98, "Not asked" = 99))
}
label_tags <- function(x) {
  labels <- attr(x, "labels")
  labels <- labels[is.na(labels)]
  stats::setNames(tags(labels), names(labels))[c("Refused", "DK", "Not asked")]
}

test_that("set_na() assigns the chosen tags (#24)", {
  d <- data.frame(x = coded(), y = c(97, 1, 2, 98))
  out <- set_na(d, x = c(a = 97, b = 98, z = 99), y = c(z = 97, b = 98))
  expect_identical(tags(out$x), c(NA, "a", "b", "z"))
  expect_identical(attr(out$x, "na_tag_map"), c(a = 97, b = 98, z = 99))
  expect_identical(label_tags(out$x),
                   c(Refused = "a", DK = "b", "Not asked" = "z"))
  # the same code may have another meaning in another variable
  expect_identical(tags(out$y), c("z", NA, NA, "b"))
  expect_equal(as.numeric(untag_na(out$x)), c(1, 97, 98, 99))

  # vectors, both notations; upper case is stored in lower case
  expect_identical(set_na(coded(), c(a = 97, b = 98, z = 99)), out$x)
  expect_identical(set_na(coded(), a = 97, b = 98, z = 99), out$x)
  expect_identical(set_na(coded(), c(A = 97, B = 98, Z = 99)), out$x)
})

test_that("codes without a chosen tag get a remaining one", {
  expect_identical(tags(set_na(coded(), c(a = 99, 97, 98))), c(NA, "b", "c", "a"))
  # ... the same one in every variable of a data frame
  d <- set_na(data.frame(x = c(97, 98, 1), y = c(98, 99, 1), z = c(1, 2, 99)),
              c(a = 97), 98, 99)
  expect_identical(tags(d$x), c("a", "b", NA))
  expect_identical(tags(d$y), c("b", "c", NA))
  expect_identical(tags(d$z), c(NA, NA, "c"))
})

test_that("chosen tags replace the tags of codes declared before", {
  auto <- set_na(coded(), 97, 98, 99)
  expect_identical(label_tags(auto), c(Refused = "a", DK = "b", "Not asked" = "c"))

  moved <- set_na(auto, c(z = 99))
  expect_identical(tags(moved), c(NA, "a", "b", "z"))
  expect_identical(label_tags(moved), c(Refused = "a", DK = "b", "Not asked" = "z"))
  expect_identical(attr(moved, "na_tag_map"), c(a = 97, b = 98, z = 99))

  swapped <- set_na(auto, c(b = 97, a = 98))
  expect_identical(tags(swapped), c(NA, "b", "a", "c"))
  expect_identical(label_tags(swapped), c(Refused = "b", DK = "a", "Not asked" = "c"))
  expect_equal(as.numeric(untag_na(swapped)), c(1, 97, 98, 99))

  expect_identical(set_na(auto, c(a = 97)), auto)
  expect_identical(tags(set_na(data.frame(x = auto), c(z = 99))$x), tags(moved))
})

test_that("chosen tags can be applied to imported SPSS data", {
  path <- withr::local_tempfile(fileext = ".sav")
  back <- withr::local_tempfile(fileext = ".sav")
  haven::write_sav(data.frame(x = haven::labelled_spss(
    c(1, 97, 98), c(Yes = 1, Refused = 97, DK = 98), na_range = c(90, 99))), path)
  d <- set_na(read_spss(path, verbose = FALSE), x = c(r = 97, d = 98))
  expect_identical(tags(d$x), c(NA, "r", "d"))
  suppressMessages(write_spss(d, back))
  expect_identical(attr(haven::read_sav(back, user_na = TRUE)$x, "na_range"),
                   c(90, 99))
})

test_that("a label set for the tag beforehand is used", {
  x <- haven::labelled(c(1, 97), c("No answer" = tna("a"), Refused = 97))
  out <- set_na(x, c(a = 97))
  expect_identical(names(attr(out, "labels")), "No answer")
  expect_identical(tags(out), c(NA, "a"))
})

test_that("chosen tags keep the types of bound waves together", {
  w1 <- set_na(data.frame(x = c(1, 97, 98)), x = c(a = 97, b = 98))
  w2 <- set_na(data.frame(x = c(1, -8, -7)), x = c(a = -8, b = -7))
  rows <- missing_rows(frequency(dplyr::bind_rows(w1, w2), x))
  expect_identical(rows$na_display_value, c("NA(a)", "NA(b)", "NA(total)"))
  expect_equal(rows$freq, c(2, 2, 4))
})

test_that("waves with the same tags and labels bind without a warning", {
  wave <- function(codes) {
    labels <- stats::setNames(codes, c("Refused", "DK", "Not asked"))
    data.frame(x = haven::labelled(c(1, codes), c(Yes = 1, labels)))
  }
  w1 <- wave(c(97, 98, 99))
  w2 <- wave(c(-9, -7, -8))
  for (later in list(set_na(w2, x = c(a = -9, b = -7, z = -8)),
                     set_na(w2, c(a = -9, b = -7, z = -8)),
                     set_na(set_na(w2, -9, -7, -8), x = c(a = -9, b = -7, z = -8)))) {
    expect_no_warning(
      both <- dplyr::bind_rows(set_na(w1, x = c(a = 97, b = 98, z = 99)), later)
    )
    expect_identical(label_tags(both$x),
                     c(Refused = "a", DK = "b", "Not asked" = "z"))
    expect_equal(missing_rows(frequency(both, x))$freq, c(2, 2, 2, 6))
  }
})

test_that("set_na() rejects tags that would merge or lose missing types", {
  expect_error(set_na(coded(), c(a = 97, a = 98)), "more than one code")
  expect_error(set_na(coded(), c(a = 97, b = 97)), "more than one tag")
  expect_error(set_na(set_na(coded(), 97, 98), c(b = 97)), "belongs to code 98")
  native <- haven::labelled(c(tna("a"), 97), c(Refused = tna("a")))
  expect_error(set_na(native, c(a = 97)), "another missing type")
  expect_error(set_na(data.frame(v = native), c(a = 97)), "of `v`")
  expect_identical(tags(set_na(native, c(b = 97))), c("a", "b"))
})

test_that("set_na() explains names that are not tags", {
  expect_error(set_na(coded(), c(a = 97, Refused = 98)), "single characters")
  expect_error(set_na(coded(), c("\u00e4" = 97)), "cannot be used")
  expect_warning(out <- set_na(coded(), c(Refused = 97, DK = 98)), "ignored")
  expect_identical(out, set_na(coded(), 97, 98))
  expect_silent(set_na(coded(), c(Refused = 97), tag = FALSE))

  # the reverse notation
  d <- data.frame(v = coded())
  expect_error(set_na(d, v = c("97" = "a", "98" = "z")), "c\\(a = 97, z = 98\\)")
  expect_error(set_na(d, v = c("97" = tna("a"))), "c\\(a = 97\\)")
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
