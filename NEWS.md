# parttime 0.1.2.9000

The `dev` branch of `billdenney/parttime`: `dgkf/parttime` main at 0.1.2 with
the pull requests open there merged in, so that packages can depend on the
fixes before they are released.  Each line is one pull request to
`dgkf/parttime`.

* Bring the tooling up to date (pull request 59).
* Print an unknown datetime component as `?` rather than as zero (pull request 60).
* Do not count an assumed UTC offset as a recorded value (pull request 61).
* Subtract the UTC offset when converting to GMT (pull request 62).
* Cast Date and POSIXt to a partial time (pull request 65).
* Remove unreachable internal code (pull request 66).
* Convert a negative UTC offset to a date-time (pull request 67).
* Write a UTC offset with one sign and its own hour and minute (pull request 68).
* Do not parse a value that names no real date-time (pull request 69).
* Count a day before the first from the month before (pull request 70).
* Compare partial times as the times they can denote (pull request 71).
* Answer NA when a comparison has a missing value (pull request 72).
* Keep a recorded UTC offset when imputation leaves a value partial (pull request 73).
* Impute the latest time as a whole second (pull request 74).

Changes on `dev` that are not yet a pull request to `dgkf/parttime`:

* A value recorded without a UTC offset is assumed to be in UTC without the
  package setting an option or printing a message when it loads, so a script
  gives the same result in any time zone.  The option
  `parttime.assume_tz_offset` still sets another fixed offset, or `NA` to assume
  nothing, and is documented in `?parttime_options`.  Unset (`NULL`) now means
  UTC where it meant that nothing was assumed, and it is what
  `getOption("parttime.assume_tz_offset")` gives after loading, where that gave
  0.  A time zone name in the option
  is an error, where it was read as the offset that zone had on 1970-01-01;
  handling of time zones is planned.
* `mday(x) <- value` works for a `partial_time`, as `day(x) <- value` did; it
  stopped for want of a method.
* The replacement accessors (`year(x) <- value`, `month(x) <- value` and the
  others) carry a value outside the range of its field into the fields above,
  as lubridate's do and as `x[, "month"] <- 13` does: `month(x) <- 13` is
  January of the next year, where it stored month 13.  A carry of any length is
  right, such as `day(x) <- 70`.  Assigning `NA` makes the field unknown.  A
  value that is not numeric, not finite, of the wrong length, or fractional for
  a field other than the second is an error, as is a time zone name given to
  `tz(x) <- value`, which takes minutes.
* A lubridate period can be added to a `partial_time` and subtracted from one:
  `x + days(1)`, `days(1) + x` and `x - days(1)`, for one period or a vector of
  them.  Adding always stopped ("replacement has length zero") and the other
  two forms had no method.  Each field of the period goes to the same field of
  the value; an unknown field stays unknown, a sum out of range carries over,
  and a missing period gives a missing value, where it gave the value back
  unchanged.
* A field out of range is carried over exactly however far it goes, wherever
  the package does it: assignment into a field (`x[, "day"] <- 70`), the
  replacement accessors, period arithmetic and `to_gmt()`.  A day was taken no
  further than the month beside its own, so `x[, "day"] <- 70` on the 2nd of
  January gave the 8th of March (now the 11th) and `x[, "day"] <- 60` gave the
  29th of February 2019 (now the 1st of March).  A value too large to carry
  exactly, beyond `2^52` in size, is an error.
* Carrying over keeps the known fields of a value that has an unknown field
  above them, such as `"2003-12--T13:15:17"` or `"2003-12-15T13:-:17"`: the
  unknown field takes the carry and stays unknown, and each known field keeps
  its own remainder.  Such a value lost every field below the unknown one, for
  example its time of day in `to_gmt()`.

# parttime 0.1.2

* Minor updates to documentation to handle new `R CMD check` `NOTE`s. 

# parttime 0.1.1

* Update formals for `vctrs` generic methods to reflect changes in the `vctrs`
  package.

# parttime 0.1.0

* Reworked `pmax` and `pmin` handling to address edge case failure modes.
  Performance may be impacted. If you identify performance regressions that
  impact your work, please file a ticket. (#35, @dgkf)

* Renamed `parse_iso8601` to `parse_iso8601_datetime` to prepare for
  introduction of an alternative parser for iso8601 timespans. (#38, @dgkf)

* New format added for CDISC-style datetime strings. Can be used via
  `as.parttime(..., format = parse_cdisc_datetime)`. (#38, @dgkf)

* `as.parttime` will now, by default, show warnings when some strings fail to
  parse into the provided format. Behavior can be configured using the new
  `on.na` parameter. (#36, @dgkf)

* extends `lubridate`-style accessor and assignment helpers, such as `year()`
  and `year()<-`. Unfortuntely, many are provided as S4 generics, and may be
  masked by other packages that extend these generics. Some generic-like
  functions are provided only as non-generic forms in `lubridate` and will
  always be masked, such as `tz()`. (#14, @dgkf).

* added `format` parameter to `as.parttime`, allowing for custom regular
  expressions or functions to be used to parse non-iso formats. If other
  established standards are regularly needeed, they could be included with the
  package. (#13, @dgkf)

* added `res` ("resolution") parameter to the `impute_*` family of functions,
  allowing for only some field up until the provided resolution to be imputed.
  With this, also added `impute_date_*` alternatives which default to imputing
  to a `"day"` resolution. (#12, @dgkf)

* rename `is_partial_*` to `has_partial_*` to avoid ambiguity with class checks

* removed some deprecated `pillar` interfaces

* bring package up-to-speed with `vctrs` package changes from last few years

* fixed subset assignment operators [<- and [[<- 

* improved imputation as to not introduce dates that aren't viable for the given
  month

# parttime 0.0.1

* initial release including loose parsing of ISO 8601 datetime formats using
parsedate

* tibble column formatting using pillar

* coersion to and from POSIX, Date and character
