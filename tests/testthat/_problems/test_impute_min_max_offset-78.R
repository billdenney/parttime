# Extracted from test_impute_min_max_offset.R:78

# setup ------------------------------------------------------------------------
library(testthat)
test_env <- simulate_test_env(package = "parttime", path = "..")
attach(test_env, warn.conflicts = FALSE)

# prequel ----------------------------------------------------------------------
fields_of <- function(x, ...) {
  unname(vctrs::field(x, "pttm_mat")[, c(...), drop = TRUE])
}
instant_utc <- function(x) {
  mat <- vctrs::field(x, "pttm_mat")
  local <- ISOdatetime(
    mat[, "year"], mat[, "month"], mat[, "day"],
    mat[, "hour"], mat[, "min"], mat[, "sec"],
    tz = "UTC"
  )
  format(local - mat[, "tzhour"] * 3600, "%Y-%m-%d %H:%M:%S", tz = "UTC")
}
bounds_offset_unknown <- rbind(
  data.frame(value = "2019", min = "2018-12-31 10:00:00", max = "2020-01-01 11:59:59"),
  data.frame(value = "2019-06", min = "2019-05-31 10:00:00", max = "2019-07-01 11:59:59"),
  data.frame(value = "2020-02", min = "2020-01-31 10:00:00", max = "2020-03-01 11:59:59"),
  data.frame(value = "2019-06-15", min = "2019-06-14 10:00:00", max = "2019-06-16 11:59:59"),
  data.frame(value = "2019-06-15T10", min = "2019-06-14 20:00:00", max = "2019-06-15 22:59:59"),
  data.frame(value = "2019-06-15T10:30", min = "2019-06-14 20:30:00", max = "2019-06-15 22:30:59"),
  data.frame(value = "2019-06-15T10:30:15", min = "2019-06-14 20:30:15", max = "2019-06-15 22:30:15"),
  # a recorded offset is kept
  data.frame(value = "2019-06-15T10:30+02:00", min = "2019-06-15 08:30:00", max = "2019-06-15 08:30:59"),
  data.frame(value = "2019-06-15T10:30:15+02:00", min = "2019-06-15 08:30:15", max = "2019-06-15 08:30:15"),
  data.frame(value = "2019-06-15T10:30:15-05:30", min = "2019-06-15 16:00:15", max = "2019-06-15 16:00:15")
)
bounds_offset_utc <- rbind(
  data.frame(value = "2019", min = "2019-01-01 00:00:00", max = "2019-12-31 23:59:59"),
  data.frame(value = "2019-06", min = "2019-06-01 00:00:00", max = "2019-06-30 23:59:59"),
  data.frame(value = "2020-02", min = "2020-02-01 00:00:00", max = "2020-02-29 23:59:59"),
  data.frame(value = "2019-06-15", min = "2019-06-15 00:00:00", max = "2019-06-15 23:59:59"),
  data.frame(value = "2019-06-15T10", min = "2019-06-15 10:00:00", max = "2019-06-15 10:59:59"),
  data.frame(value = "2019-06-15T10:30", min = "2019-06-15 10:30:00", max = "2019-06-15 10:30:59"),
  data.frame(value = "2019-06-15T10:30:15", min = "2019-06-15 10:30:15", max = "2019-06-15 10:30:15"),
  data.frame(value = "2019-06-15T10:30+02:00", min = "2019-06-15 08:30:00", max = "2019-06-15 08:30:59"),
  data.frame(value = "2019-06-15T10:30:15+02:00", min = "2019-06-15 08:30:15", max = "2019-06-15 08:30:15"),
  data.frame(value = "2019-06-15T10:30:15-05:30", min = "2019-06-15 16:00:15", max = "2019-06-15 16:00:15")
)

# test -------------------------------------------------------------------------
for (opt in list(NULL, 0, "UTC")) {
    withr::local_options(parttime.assume_tz_offset = opt)
    x <- as.parttime(bounds_offset_utc$value)

    expect_identical(instant_utc(impute_time_min(x)), bounds_offset_utc$min)
    expect_identical(instant_utc(impute_time_max(x)), bounds_offset_utc$max)
    expect_identical(fields_of(impute_time_min(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(fields_of(impute_time_max(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(fields_of(impute_time_mid(x), "tzhour"), c(rep(0, 7), 2, 2, -5.5))
    expect_identical(
      fields_of(impute_time_mid(x[1]), "year", "month", "day", "hour", "min", "sec"),
      c(2019, 6, 15, 12, 30, 30)
    )
  }
