# test-write-datetimes.R
# Date-times keep their clock time in sav/dta/xpt/xlsx round trips; Excel
# dates before 1900-03-01 survive a write_xlsx()/read_xlsx() round trip.

skip_if_not_installed("haven")

berlin <- function() {
  x <- data.frame(id = 1:3)
  x$dt <- as.POSIXct(c("2021-03-28 01:30:00", "2021-07-01 12:00:00",
                       "2021-12-24 18:15:30"), tz = "Europe/Berlin")
  attr(x$dt, "label") <- "Interview start"
  x
}

clock <- function(x) format(x, "%Y-%m-%d %H:%M:%S")

test_that("date-times keep their clock time in SPSS, Stata and SAS files", {
  x <- berlin()
  writers <- list(sav = write_spss, dta = write_stata, xpt = write_xpt)
  readers <- list(sav = read_spss, dta = read_stata, xpt = read_xpt)
  for (fmt in names(writers)) {
    f <- withr::local_tempfile(fileext = paste0(".", fmt))
    msgs <- character(0)
    withCallingHandlers(
      writers[[fmt]](x, f),
      message = function(m) {
        msgs <<- c(msgs, conditionMessage(m))
        invokeRestart("muffleMessage")
      }
    )
    expect_true(any(grepl("without a time zone", msgs)), info = fmt)
    expect_true(any(grepl("Europe/Berlin", msgs)), info = fmt)
    back <- readers[[fmt]](f)
    expect_identical(clock(back$dt), clock(x$dt), info = fmt)
  }
})

test_that("UTC date-times are written without a message", {
  x <- data.frame(dt = as.POSIXct("2021-07-01 12:00:00", tz = "UTC"))
  f <- withr::local_tempfile(fileext = ".sav")
  msgs <- character(0)
  withCallingHandlers(
    write_spss(x, f),
    message = function(m) {
      msgs <<- c(msgs, conditionMessage(m))
      invokeRestart("muffleMessage")
    }
  )
  expect_false(any(grepl("time zone", msgs)))
  expect_identical(clock(read_spss(f)$dt), "2021-07-01 12:00:00")
})

test_that("the clock time conversion keeps fractions, NA and attributes", {
  x <- as.POSIXct(c("2021-07-01 12:00:00.25", NA, "1850-06-01 08:00:00"),
                  tz = "America/New_York")
  attr(x, "label") <- "lab"
  y <- mariposa:::.utc_clock_time(x)
  expect_identical(attr(y, "tzone"), "UTC")
  expect_identical(attr(y, "label"), "lab")
  expect_identical(clock(y), clock(x))
  expect_equal(as.numeric(y)[1] %% 1, 0.25, tolerance = 1e-6)
  expect_true(is.na(y[2]))
})

test_that("date-times keep their clock time in Excel files", {
  skip_if_not_installed("openxlsx2")
  x <- berlin()
  f <- withr::local_tempfile(fileext = ".xlsx")
  expect_message(write_xlsx(x, f), "without a time zone")
  back <- read_xlsx(f)
  expect_identical(clock(back$dt), clock(x$dt))
})

test_that("Excel dates before 1900-03-01 survive a round trip", {
  skip_if_not_installed("openxlsx2")
  x <- data.frame(
    d = as.Date(c("1850-06-01", "1899-12-31", "1900-01-01", "1900-02-28",
                  "1900-03-01", NA)),
    t = as.POSIXct(c("1850-06-01 12:00:00", "1899-12-31 06:00:00",
                     "1900-01-01 12:00:00", "1900-02-28 12:00:00",
                     "1900-03-01 12:00:00", NA), tz = "UTC"),
    modern = as.Date("2020-01-01") + 0:5
  )
  attr(x$d, "label") <- "Birth date"
  f <- withr::local_tempfile(fileext = ".xlsx")
  expect_warning(write_xlsx(x, f), "before 1 March 1900")
  back <- read_xlsx(f)
  expect_s3_class(back$d, "Date")
  expect_identical(as.character(back$d), as.character(x$d))
  expect_identical(attr(back$d, "label"), "Birth date")
  expect_s3_class(back$t, "POSIXct")
  expect_identical(clock(back$t), clock(x$t))
  expect_identical(as.character(back$modern), as.character(x$modern))

  # Modern dates alone are written as Excel dates, without a warning
  g <- withr::local_tempfile(fileext = ".xlsx")
  expect_no_warning(write_xlsx(x["modern"], g))
  expect_s3_class(read_xlsx(g)$modern, "Date")

  # Also in a multi-sheet export
  h <- withr::local_tempfile(fileext = ".xlsx")
  suppressWarnings(write_xlsx(list(A = x, B = mtcars[1:2, 1:2]), h))
  back_a <- read_xlsx(h, sheet = "A")
  expect_identical(as.character(back_a$d), as.character(x$d))
})
