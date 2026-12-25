# test-string-labels.R
# SPSS string variables with value labels (labelled<character>, e.g. from
# read_spss()) in to_label(), to_character(), to_numeric(), frequency(),
# write_xlsx()/read_xlsx() and write_stata().

skip_if_not_installed("haven")

string_data <- function() {
  x <- tibble::tibble(a = 1:4)
  x$b <- haven::labelled(c("x", "y", "z", "x"), c(Ex = "x", Why = "y"),
                         label = "string labels")
  x$c <- haven::labelled_spss(c("m", "f", "9", "f"),
                              c(Male = "m", Female = "f", Refused = "9"),
                              na_values = "9", label = "sex")
  x
}

test_that("to_label() maps the codes of a string variable to its labels", {
  d <- string_data()
  expect_warning(f <- to_label(d$b), "without a value label")
  expect_identical(as.character(f), c("Ex", "Why", NA, "Ex"))
  expect_identical(levels(f), c("Ex", "Why"))
  expect_identical(attr(f, "label"), "string labels")

  f <- to_label(d$b, add_non_labelled = TRUE)
  expect_identical(as.character(f), c("Ex", "Why", "z", "Ex"))

  # user-missing strings are missing; levels ordered by code
  expect_no_warning(f <- to_label(d$c))
  expect_identical(as.character(f), c("Male", "Female", NA, "Female"))
  expect_identical(levels(f), c("Female", "Male"))
  expect_identical(as.character(to_label(d$c, drop_na = FALSE)),
                   c("Male", "Female", "Refused", "Female"))
  expect_identical(to_character(d$c), structure(c("Male", "Female", NA, "Female"),
                                                label = "sex"))

  # data frame default: fully labelled string variables are converted
  out <- suppressMessages(to_label(d))
  expect_s3_class(out$c, "factor")
})

test_that("to_label() and to_labelled() round-trip a string variable", {
  d <- string_data()
  f <- to_label(d$c)
  back <- to_labelled(f)
  expect_true(is.character(back))
  expect_identical(as.vector(unclass(back)), c("m", "f", NA, "f"))
  expect_identical(attr(back, "labels"), c(Female = "f", Male = "m"))
})

test_that("to_numeric() of a string variable converts numeric codes", {
  x <- haven::labelled(c("1", "2", "9"), c(Yes = "1", No = "2", Ref = "9"))
  expect_equal(as.vector(to_numeric(x)), c(1, 2, 9))
  kept <- to_numeric(x, keep_labels = TRUE)
  expect_identical(attr(kept, "labels"), c(Yes = 1, No = 2, Ref = 9))
  # text codes: NA with a named warning, user-missing strings are NA
  d <- string_data()
  expect_warning(to_numeric(d$b), "not a number")
  s <- haven::labelled_spss(c("1", "9"), c(Ref = "9"), na_values = "9")
  expect_equal(as.vector(to_numeric(s)), c(1, NA))
})

test_that("frequency() shows the labels of a string variable", {
  d <- string_data()
  fr <- frequency(d, b, c)
  res <- fr$results
  b <- res[res$Variable == "b", ]
  expect_identical(b$label[b$value %in% c("x", "y")], c("Ex", "Why"))
  out <- paste(capture.output(print(fr)), collapse = "\n")
  expect_match(out, "| x     | Ex", fixed = TRUE)
  # the user-missing string is a missing value with its label
  c_rows <- res[res$Variable == "c", ]
  expect_true("Refused" %in% c_rows$label)
  expect_equal(fr$stats$valid_n[fr$stats$Variable == "c"], 3)
  expect_match(out, "| 9     | Refused | 1 |", fixed = TRUE)

  # weighted
  fw <- frequency(d, c, weights = a)
  rw <- fw$results
  expect_equal(rw$freq[rw$label %in% "Refused"], 3)
  expect_equal(rw$freq[rw$label %in% "Female"], 6)
})

test_that("write_xlsx() and read_xlsx() round-trip labelled strings", {
  skip_if_not_installed("openxlsx2")
  d <- string_data()
  f <- withr::local_tempfile(fileext = ".xlsx")
  expect_no_error(write_xlsx(d, f))
  back <- read_xlsx(f)
  expect_identical(as.vector(unclass(back$b)), c("x", "y", "z", "x"))
  expect_identical(attr(back$b, "labels"), attr(d$b, "labels"))
  expect_identical(attr(back$b, "label"), "string labels")
  expect_s3_class(back$c, "haven_labelled_spss")
  expect_identical(attr(back$c, "na_values"), "9")
  expect_identical(attr(back$c, "labels"), attr(d$c, "labels"))
})

test_that("write_stata() writes labelled strings as text with a message", {
  d <- string_data()
  f <- withr::local_tempfile(fileext = ".dta")
  expect_message(write_stata(d, f), "only for numeric variables")
  back <- read_stata(f)
  expect_identical(as.vector(unclass(back$c)), c("m", "f", "9", "f"))
  expect_identical(attr(back$c, "label"), "sex")
})
