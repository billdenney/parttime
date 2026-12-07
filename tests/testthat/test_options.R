assume <- function(opt, code) {
  withr::with_options(list(parttime.assume_tz_offset = opt), code)
}

test_that("an unset option assumes UTC", {
  expect_equal(assume(NULL, assumed_tz_offset()), 0)

  # every way of making a value takes the same default
  made <- assume(NULL, list(
    text = as.parttime("2019-07-01T10:00:00"),
    fields = parttime(2019, 7, 1, 10, 0, 0),
    date = as.parttime(as.Date("2019-07-01"))
  ))
  expect_equal(unname(tz(made$text)), 0)
  expect_equal(unname(tz(made$fields)), 0)
  expect_equal(unname(tz(made$date)), 0)

  # so the value names an instant, the same one wherever the script runs
  expect_equal(
    as.POSIXct(made$text, tz = "UTC"),
    as.POSIXct("2019-07-01 10:00:00", tz = "UTC"),
    ignore_attr = "names"
  )
})

test_that("an unset option gives the same values as an option of zero", {
  txt <- c("2019", "2019-03", "2019-07-01T10:00:00", "2019-07-01T10:00:00+02:00", NA)
  expect_identical(
    assume(NULL, as.parttime(txt)),
    assume(0, as.parttime(txt))
  )
  expect_identical(
    assume(NULL, format(as.parttime(txt))),
    assume(0, format(as.parttime(txt)))
  )
})

test_that("making a value leaves the option unset", {
  assume(NULL, {
    as.parttime("2019-07-01T10:00:00")
    parttime(2019)
    expect_null(getOption("parttime.assume_tz_offset"))
  })
})

test_that("loading the package sets no option and prints nothing", {
  # A new R process would load the installed package, which is the one under
  # test only when the tests run from an installed copy, as in R CMD check.
  skip_if(
    exists(".__DEVTOOLS__", envir = asNamespace("parttime"), inherits = FALSE),
    "the package is loaded from source, not installed"
  )
  script <- withr::local_tempfile(fileext = ".R")
  writeLines(
    c(
      "invisible(loadNamespace('parttime'))",
      "cat('option unset:', is.null(getOption('parttime.assume_tz_offset')))"
    ),
    script
  )
  out <- system2(
    file.path(R.home("bin"), "Rscript"),
    c("--vanilla", shQuote(script)),
    stdout = TRUE, stderr = TRUE
  )
  expect_equal(out, "option unset: TRUE")
})

test_that("UTC may be named", {
  expect_equal(assume("UTC", assumed_tz_offset()), 0)
  expect_equal(assume("GMT", assumed_tz_offset()), 0)
  expect_equal(assume(0L, assumed_tz_offset()), 0)
})

test_that("a fixed offset is read in minutes or as '+HHMM'", {
  expect_equal(assume(-240, assumed_tz_offset()), -240)
  expect_equal(assume(330L, assumed_tz_offset()), 330)
  expect_equal(assume("+0530", assumed_tz_offset()), 330)
  expect_equal(assume("-0400", assumed_tz_offset()), -240)
  expect_equal(assume("0530", assumed_tz_offset()), 330)

  expect_equal(unname(tz(assume("+0530", as.parttime("2019-07-01T10:00:00")))), 330)
  # an offset written in the text is kept
  expect_equal(unname(tz(assume("+0530", as.parttime("2019-07-01T10:00:00Z")))), 0)
})

test_that("NA assumes nothing", {
  expect_identical(assume(NA, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NA_real_, assumed_tz_offset()), NA_real_)
  expect_identical(assume(NA_character_, assumed_tz_offset()), NA_real_)

  x <- assume(NA, as.parttime("2019-07-01T10:00:00"))
  expect_equal(unname(tz(x)), NA_real_)
  expect_equal(as.POSIXct(x, tz = "UTC"), as.POSIXct(NA, tz = "UTC"), ignore_attr = "names")
})

test_that("a time zone name is refused, as zones are not handled", {
  for (zone in c("America/New_York", "Europe/London", "local", "", "+05:30", "Z", "5")) {
    expect_error(
      assume(zone, assumed_tz_offset()),
      "A time zone name is not supported",
      info = zone
    )
  }
  # the error reaches the user from the functions that make a value
  expect_error(
    assume("America/New_York", as.parttime("2019-07-01T10:00:00")),
    "A time zone name is not supported"
  )
  expect_error(
    assume("America/New_York", parttime(2019)),
    "A time zone name is not supported"
  )
})

test_that("an option that is not one offset is refused", {
  for (opt in list(c(0, 60), character(0), TRUE, list(0), c("UTC", "GMT"))) {
    expect_error(
      assume(opt, assumed_tz_offset()),
      "must be one number of minutes",
      info = deparse(opt)
    )
  }
  expect_error(assume(Inf, assumed_tz_offset()), "must be a finite number")
  expect_error(assume(-Inf, assumed_tz_offset()), "must be a finite number")
})
