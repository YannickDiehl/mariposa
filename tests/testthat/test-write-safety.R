# test-write-safety.R
# A failed write must never destroy an existing file; invalid input is
# rejected with a clear error before any file is touched.

skip_if_not_installed("haven")

with_list_column <- function() {
  x <- data.frame(a = 1:3)
  x$b <- list(1, 2, 3)
  x
}

test_that("a failed write_spss() keeps the existing file", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "keep.sav")
  write_spss(data.frame(a = 1:3), f)
  before <- readBin(f, "raw", file.size(f))

  expect_error(write_spss(with_list_column(), f), "list column")
  expect_identical(readBin(f, "raw", file.size(f)), before)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "keep.sav")
})

test_that("a failed write_stata() keeps the existing file", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "keep.dta")
  write_stata(data.frame(a = 1:3), f)
  before <- readBin(f, "raw", file.size(f))

  expect_error(write_stata(data.frame(int = 1:3), f), "reserved word")
  expect_error(write_stata(with_list_column(), f), "list column")
  expect_identical(readBin(f, "raw", file.size(f)), before)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "keep.dta")
})

test_that("a failed write_xpt() keeps the existing file", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "keep.xpt")
  write_xpt(data.frame(a = 1:3), f)
  before <- readBin(f, "raw", file.size(f))

  expect_error(write_xpt(with_list_column(), f), "list column")
  expect_identical(readBin(f, "raw", file.size(f)), before)
})

test_that("an error inside the writer leaves neither a partial nor a temp file", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "keep.sav")
  writeLines("original", f)

  expect_error(
    mariposa:::.write_atomically(f, function(tmp) {
      writeLines("partial", tmp)
      stop("writer failed")
    }),
    "writer failed"
  )
  expect_identical(readLines(f), "original")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "keep.sav")

  # A failed first write leaves no empty file behind either
  g <- file.path(dir, "new.dta")
  expect_error(write_stata(data.frame(long = 1), g), "reserved word")
  expect_false(file.exists(g))
})

test_that("a successful write replaces an existing file", {
  dir <- withr::local_tempdir()
  f <- file.path(dir, "data.sav")
  write_spss(data.frame(a = 1:3), f)
  write_spss(data.frame(b = 4:9), f)
  back <- read_spss(f)
  expect_named(back, "b")
  expect_equal(nrow(back), 6L)
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "data.sav")
})

test_that("write_xlsx() replaces files through a temporary file", {
  skip_if_not_installed("openxlsx2")
  dir <- withr::local_tempdir()
  f <- file.path(dir, "data.xlsx")
  write_xlsx(data.frame(a = 1:3), f)
  write_xlsx(data.frame(b = 4:5), f)
  expect_named(read_xlsx(f), "b")
  expect_identical(list.files(dir, all.files = TRUE, no.. = TRUE), "data.xlsx")
  # overwrite = FALSE still refuses an existing file
  expect_error(write_xlsx(data.frame(a = 1), f, overwrite = FALSE),
               "already exists")
})

test_that("writing into a missing directory gives a clear error", {
  dir <- withr::local_tempdir()
  expect_error(write_spss(data.frame(a = 1), file.path(dir, "no", "x.sav")),
               "does not exist")
  expect_error(write_stata(data.frame(a = 1), file.path(dir, "no", "x.dta")),
               "does not exist")
})

test_that("a directory without write permission gives a clear error", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  Sys.chmod(dir, "0555")
  on.exit(Sys.chmod(dir, "0755"), add = TRUE)
  skip_if(file.access(dir, 2L) == 0L, "running with write access everywhere")
  expect_error(write_spss(data.frame(a = 1), file.path(dir, "x.sav")),
               "no permission")
})

test_that("write_stata() checks variable names before writing", {
  f <- withr::local_tempfile(fileext = ".dta")
  df <- data.frame(int = 1, `a b` = 2, str12 = 3, ok = 4, `_cons` = 5,
                   `1st` = 6, check.names = FALSE)
  err <- tryCatch(write_stata(df, f), error = conditionMessage)
  expect_match(err, "5 variable names are not valid in Stata")
  expect_match(err, "`int` is a reserved word")
  expect_match(err, "`str12` is a reserved word")
  expect_match(err, "`_cons` is a reserved word")
  expect_match(err, "`a b` must start with a letter")
  expect_match(err, "`1st` must start with a letter")
  expect_false(grepl("`ok`", err))
  expect_false(file.exists(f))

  long <- data.frame(x = 1)
  names(long) <- strrep("a", 33)
  expect_error(write_stata(long, f), "longer than 32 characters")

  # Non-ASCII letters are valid from Stata 14 on, not before
  uml <- data.frame(x = 1:2)
  names(uml) <- "gr\u00f6\u00dfe"
  expect_no_error(suppressMessages(write_stata(uml, f, version = 14)))
  expect_error(write_stata(uml, f, version = 13), "A-Z")

  # Names that only contain a reserved word are fine
  expect_no_error(suppressMessages(
    write_stata(data.frame(integer = 1:2, long_term = 1:2, strength = 1:2), f)
  ))
})

test_that("writing through a symbolic link updates its target and keeps permissions", {
  skip_on_os("windows")
  dir <- withr::local_tempdir()
  real <- file.path(dir, "real.sav")
  link <- file.path(dir, "link.sav")
  write_spss(data.frame(x = 1:3), real)
  file.symlink(real, link)
  write_spss(data.frame(x = 4:6), link)
  expect_true(nzchar(Sys.readlink(link)))
  expect_equal(as.numeric(read_spss(real)$x), 4:6)

  Sys.chmod(real, "0664", use_umask = FALSE)
  write_spss(data.frame(x = 7:9), real)
  expect_equal(format(file.info(real)$mode), "664")
})
