#' @importFrom lubridate as.interval
methods::setGeneric("as.interval", lubridate::as.interval)

#' Wrapper for lubridate as.interval
#'
#' @inheritParams lubridate::as.interval
#'
#' @return A `timespan` vector: for each element, the span of time it can
#'   denote, as [as.timespan()] gives
#'
#' @importFrom methods setMethod signature
#' @importFrom lubridate as.interval
#' @export
methods::setMethod(
  "as.interval",
  methods::signature("partial_time"),
  function(x, ...) {
    vctrs::vec_cast(x, structure(0L, class = "timespan"))
  }
)



get_field <- function(x, field) {
  vctrs::field(x, "pttm_mat")[, field]
}

set_field <- function(x, field, value) {
  fmat <- vctrs::field(x, "pttm_mat")
  fmat[, field] <- field_value(value, field, nrow(fmat))
  vctrs::field(x, "pttm_mat") <- carry_over(fmat)
  x
}

# `value` as `size` numbers to store in `field`.  As for lubridate's setters,
# only the seconds may have a fraction; the offset is stored in hours, so it
# may have one as well.
field_value <- function(value, field, size) {
  if (!is.numeric(value) && !(is.logical(value) && all(is.na(value)))) {
    stop("`value` must be numeric or NA, not <", class(value)[[1]], ">.")
  }
  if (any(is.infinite(value) | is.nan(value))) {
    stop("`value` must be finite or NA.")
  }
  if (!field %in% c("sec", "tzhour") && any(value %% 1 != 0, na.rm = TRUE)) {
    stop("`value` must be a whole number for every field but the seconds.")
  }
  vctrs::vec_recycle(as.numeric(value), size, x_arg = "value")
}

# Rows with a field outside its range.  The last day of a month is judged as
# it is when parsing: an unknown month allows 31 days, and February of an
# unknown year 29.
needs_carry <- function(fmat) {
  no_offset <- fmat
  no_offset[, "tzhour"] <- NA
  out <- cbind(
    fmat[, "month"] < 1 | fmat[, "month"] > 12,
    fmat[, "day"] < 1 | is_impossible_datetime(no_offset),
    fmat[, "hour"] < 0 | fmat[, "hour"] >= 24,
    fmat[, "min"] < 0 | fmat[, "min"] >= 60,
    fmat[, "sec"] < 0 | fmat[, "sec"] >= 60
  )
  rowSums(out, na.rm = TRUE) > 0
}

# Carry every out-of-range field of `fmat` into the fields above it.  Rows
# that are in range are returned as they are: reflow_fields() makes a known
# field unknown when the field above it is unknown.
carry_over <- function(fmat) {
  rows <- needs_carry(fmat)
  fmat[rows, ] <- carry_rows(fmat[rows, , drop = FALSE])
  fmat
}

# reflow_fields() takes a day into the month beside its own and no further.
# So the time of day is carried into the day first, and the day is then
# reached from the first of the month in steps of 27 days, which fit within
# any month.
carry_rows <- function(fmat) {
  # with no month to wrap by, `days = 0` leaves the day as a count
  time <- fmat
  time[, c("year", "month")] <- NA
  time <- reflow_fields(time, days = 0)

  ahead <- time[, "day"] - 1
  if (any(is.infinite(ahead))) {
    stop("An infinite day, hour, minute or second cannot be carried over.")
  }

  fmat[, c("hour", "min", "sec")] <- time[, c("hour", "min", "sec")]
  fmat[, "day"] <- ifelse(is.na(ahead), NA, 1)
  fmat <- reflow_fields(fmat)
  while (any(ahead != 0, na.rm = TRUE)) {
    step <- base::pmax(base::pmin(ahead, 27), -27)
    fmat[, "day"] <- fmat[, "day"] + step
    fmat <- reflow_fields(fmat)
    ahead <- ahead - step
  }
  fmat
}

gen_get_field_fn <- function(field) {
  f <- function(x) {}
  body(f) <- bquote(get_field(x, .(field)))
  environment(f) <- parent.env(environment())
  f
}

gen_set_field_fn <- function(field) {
  f <- function(x, value) {}
  body(f) <- bquote(set_field(x, .(field), value))
  environment(f) <- parent.env(environment())
  f
}



#' Datetime component access and assignment functions
#'
#' @description
#' Read or replace one field of every element of a `partial_time`: the year,
#' the month, the day of the month (`mday()` and `day()` are the same), the
#' hour, the minute, the second, or the UTC offset (`tz()`).
#'
#' @details
#' A value assigned outside the range of its field carries over into the fields
#' above it, as it does in lubridate and in `x[, "month"] <- 13`: month 13 is
#' January of the next year, day 0 is the last day of the month before, and
#' hour -1 is 23:00 of the day before.  A day past the end of its month counts
#' on into the next, so assigning month 2 to the 31st of January gives the 3rd
#' of March (the 2nd in a leap year).
#'
#' A value within the range of its field changes no other field, and assigning
#' `NA` makes the field unknown.  An unknown field stays unknown when something
#' is carried into it.  Carrying over is limited in a value whose month, day,
#' hour or minute is unknown while a field below it is known, such as a known
#' day of an unknown month: an out-of-range assignment there makes every field
#' below the unknown one unknown as well.
#'
#' The value assigned must be a whole number for every field but the second,
#' and of length one or the length of `x`.
#'
#' `tz()` gives the UTC offset in minutes, such as 330 for +05:30, and `NA`
#' where no offset is known.  This differs from `lubridate::tz()`, which gives
#' the name of a time zone; a `partial_time` records an offset and no zone.
#' `tz(x) <- value` likewise takes minutes and stops for a time zone name.  It
#' replaces the offset and leaves the date and the time of day as they are, so
#' the value then denotes another instant.
#'
#' @note
#' Care is taken to make these functions as compatible as possible with similar
#' datetime packages. However, some functions may be masked and cause errors
#' using their masking functions.
#'
#' @param x A time-like object to access or assign to
#' @param value For assignment, a value to assign
#'
#' @return The numeric vector associated with the accessor field.  A
#'   replacement gives `x` with the field replaced.
#'
#' @examples
#' x <- as.parttime(c("2019-01-31T10:20:30", "2019-06"))
#' month(x)
#' tz(x)
#'
#' month(x) <- 13
#' x
#'
#' day(x) <- NA
#' x
#'
#' @name parttime_access_and_assign
#' @rdname parttime_access_and_assign
#'
#' @export
year <- function(x) UseMethod("year")

#' @rdname parttime_access_and_assign
#' @export
`year<-` <- function(x, value) UseMethod("year<-")

#' @rdname parttime_access_and_assign
#' @export
month <- function(x) UseMethod("month")

#' @rdname parttime_access_and_assign
#' @export
`month<-` <- function(x, value) UseMethod("month<-")

#' @rdname parttime_access_and_assign
#' @export
mday <- function(x) UseMethod("mday")

#' @rdname parttime_access_and_assign
#' @export
`mday<-` <- function(x, value) UseMethod("mday<-")

#' @rdname parttime_access_and_assign
#' @export
day <- mday

#' @rdname parttime_access_and_assign
#' @export
`day<-` <- `mday<-`

#' @rdname parttime_access_and_assign
#' @export
hour <- function(x) UseMethod("hour")

#' @rdname parttime_access_and_assign
#' @export
`hour<-` <- function(x, value) UseMethod("hour<-")

#' @rdname parttime_access_and_assign
#' @export
minute <- function(x) UseMethod("minute")

#' @rdname parttime_access_and_assign
#' @export
`minute<-` <- function(x, value) UseMethod("minute<-")

#' @rdname parttime_access_and_assign
#' @export
second <- function(x) UseMethod("second")

#' @rdname parttime_access_and_assign
#' @export
`second<-` <- function(x, value) UseMethod("second<-")

#' @rdname parttime_access_and_assign
#' @export
tz <- function(x) UseMethod("tz")

#' @rdname parttime_access_and_assign
#' @export
`tz<-` <- function(x, value) UseMethod("tz<-")



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::year,partial_time)
#' @export
year.partial_time <- gen_get_field_fn("year")

#' @rdname parttime_access_and_assign
#' @usage \method{year}{partial_time}(x) <- value
#' @method year<- partial_time
#' @export
`year<-.partial_time` <- gen_set_field_fn("year")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate year<-
#' @export
methods::setMethod(
  "year<-",
  methods::signature("partial_time"),
  gen_set_field_fn("year")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::month,partial_time)
#' @export
month.partial_time <- gen_get_field_fn("month")

#' @rdname parttime_access_and_assign
#' @usage \method{month}{partial_time}(x) <- value
#' @method month<- partial_time
#' @export
`month<-.partial_time` <- gen_set_field_fn("month")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate month<-
#' @export
methods::setMethod(
  "month<-",
  methods::signature("partial_time"),
  gen_set_field_fn("month")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::mday,partial_time)
#' @export
mday.partial_time <- gen_get_field_fn("day")

#' @rdname parttime_access_and_assign
#' @usage \method{mday}{partial_time}(x) <- value
#' @export
`mday<-.partial_time` <- gen_set_field_fn("day")

#' @rdname parttime_access_and_assign
#' @usage \method{day}{partial_time}(x) <- value
#' @method day<- partial_time
#' @export
`day<-.partial_time` <- gen_set_field_fn("day")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate day<-
#' @export
methods::setMethod(
  "day<-",
  methods::signature("partial_time"),
  gen_set_field_fn("day")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::hour,partial_time)
#' @export
hour.partial_time <- gen_get_field_fn("hour")

#' @rdname parttime_access_and_assign
#' @usage \method{hour}{partial_time}(x) <- value
#' @method hour<- partial_time
#' @export
`hour<-.partial_time` <- gen_set_field_fn("hour")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate hour<-
#' @export
methods::setMethod(
  "hour<-",
  methods::signature("partial_time"),
  gen_set_field_fn("hour")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::minute,partial_time)
#' @export
minute.partial_time <- gen_get_field_fn("min")

#' @rdname parttime_access_and_assign
#' @usage \method{minute}{partial_time}(x) <- value
#' @method minute<- partial_time
#' @export
`minute<-.partial_time` <- gen_set_field_fn("min")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate minute<-
#' @export
methods::setMethod(
  "minute<-",
  methods::signature("partial_time"),
  gen_set_field_fn("min")
)



#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::second,partial_time)
#' @export
second.partial_time <- gen_get_field_fn("sec")

#' @rdname parttime_access_and_assign
#' @usage \method{second}{partial_time}(x) <- value
#' @method second<- partial_time
#' @export
`second<-.partial_time` <- gen_set_field_fn("sec")

#' @rdname parttime_access_and_assign
#' @importMethodsFrom lubridate second<-
#' @export
methods::setMethod(
  "second<-",
  methods::signature("partial_time"),
  gen_set_field_fn("sec")
)



## tz<- will currently get masked by non S3 lubridate alternative

#' @rdname parttime_access_and_assign
#' @rawNamespace S3method(lubridate::tz,partial_time)
#' @export
tz.partial_time <- function(x) {
  get_field(x, "tzhour") * 60
}

#' @rdname parttime_access_and_assign
#' @usage \method{tz}{partial_time}(x) <- value
#' @export
`tz<-.partial_time` <- function(x, value) {
  if (is.character(value)) {
    stop(
      "`tz(x) <- value` takes a UTC offset in minutes, such as 330 for ",
      "+05:30. A time zone name or an offset as text is not supported."
    )
  }
  set_field(x, "tzhour", field_value(value, "tzhour", length(x)) / 60)
}



## Extending lubridate style `+` and `-` with Period

# The fields of a lubridate Period as a matrix with the column names of the
# date and time fields of `pttm_mat`.  lubridate counts a period as missing
# when any field of it is, so every field of such a row is NA.
period_fields <- function(per) {
  out <- cbind(
    year = lubridate::year(per),
    month = lubridate::month(per),
    day = lubridate::day(per),
    hour = lubridate::hour(per),
    min = lubridate::minute(per),
    sec = lubridate::second(per)
  )
  if (any(is.infinite(out))) {
    stop("A period added to a partial_time must be finite.")
  }
  out[is.na(per), ] <- NA
  out
}

# `x` with each field of the period `per` added to it (`sign = 1`) or taken
# from it (`sign = -1`), after recycling the two to a common length
add_period <- function(x, per, sign = 1) {
  i <- vctrs::vec_recycle_common(
    partial_time = seq_along(x),
    period = seq_along(per)
  )
  x <- x[i$partial_time]
  added <- period_fields(per)[i$period, , drop = FALSE]

  fmat <- vctrs::field(x, "pttm_mat")
  fmat[, colnames(added)] <- fmat[, colnames(added)] + sign * added
  vctrs::field(x, "pttm_mat") <- carry_over(fmat)
  x
}

#' Add a lubridate Period to a partial_time, or subtract one
#'
#' `x + period`, `period + x` and `x - period` add each field of the period to
#' the same field of the value, or take it away: the years to the year, the
#' months to the month, and so on down to the seconds.  The UTC offset is
#' kept.
#'
#' @details
#' A field of the value that is unknown stays unknown, and nothing is carried
#' out of it: what the period holds for that field is dropped.  Adding a day to
#' `"2019-06"` gives `"2019-06"`, and so does adding forty days.
#'
#' A sum outside the range of its field carries over into the fields above, as
#' it does for the replacement accessors (see [parttime_access_and_assign]):
#' the 31st of December plus one day is the 1st of January.  A day past the end
#' of its month counts on into the next, so the 31st of January plus one month
#' is the 3rd of March (the 2nd in a leap year); lubridate gives `NA` for that
#' sum.  The limit described there for a value with an unknown field above a
#' known one applies here too.
#'
#' The value and the period are recycled to a common length: either may have
#' length one, and otherwise the lengths must be the same.  A missing period
#' gives a missing value.  `period - x` is not defined and is an error.
#'
#' @param e1,e2 A `partial_time` and a lubridate `Period`.  For `+` they may be
#'   in either order; for `-` the `partial_time` comes first.
#'
#' @return A `partial_time` of the common length of `e1` and `e2`.
#'
#' @examples
#' x <- as.parttime(c("2019-12-31T23:30", "2019-06", NA))
#'
#' x + lubridate::days(1)
#' lubridate::minutes(45) + x
#' x - lubridate::period(month = 1:3)
#'
#' @export
methods::setMethod(
  "+",
  methods::signature("partial_time", "Period"),
  function(e1, e2) add_period(e1, e2)
)

#' @rdname plus-partial_time-Period-method
#' @export
methods::setMethod(
  "+",
  methods::signature("Period", "partial_time"),
  function(e1, e2) add_period(e2, e1)
)

#' @rdname plus-partial_time-Period-method
#' @export
methods::setMethod(
  "-",
  methods::signature("partial_time", "Period"),
  function(e1, e2) add_period(e1, e2, sign = -1)
)
