test_that("has_partial() works with its default components", {
  x <- as.parttime(c("2015", "2015-04-13T10:30:15"))
  expect_equal(unname(has_partial(x)), c(TRUE, FALSE))
})

test_that("has_partial_date() and has_partial_time() work", {
  expect_equal(
    unname(has_partial_date(as.parttime(c("2015-04", "2015-04-13")))),
    c(TRUE, FALSE)
  )
  expect_equal(
    unname(has_partial_time(as.parttime(c("2015-04-13", "2015-04-13T10:30:15")))),
    c(TRUE, FALSE)
  )
})

test_that("every default component is one the object carries", {
  # The defaults used to name `secfrac` and `tzmin`, which `partial_time()`
  # does not build, so every call with defaults was a subscript error.  Reading
  # the names off the object is what stops the two lists diverging again.
  x <- as.parttime("2015-04-13T10:30:15")
  carried <- colnames(vctrs::field(x, "pttm_mat"))
  for (component in carried) {
    expect_type(has_partial(x, components = component), "logical")
  }
})

test_that("an unknown component is refused by name", {
  x <- as.parttime("2015-04-13")
  expect_error(has_partial(x, components = "secfrac"), "secfrac")
  expect_error(has_partial(x, components = "tzmin"), "tzmin")
})

test_that("components can still be given positionally", {
  x <- as.parttime("2015-04")
  expect_equal(unname(has_partial(x, "year", "month")), FALSE)
  expect_equal(unname(has_partial(x, "day")), TRUE)
})

test_that("a component is read from a bare name, a literal and a variable alike", {
  x <- as.parttime(c("2015-04", "2015-04-13", NA))
  cases <- rbind(
    data.frame(component = "year", partial = I(list(c(FALSE, FALSE, TRUE)))),
    data.frame(component = "month", partial = I(list(c(FALSE, FALSE, TRUE)))),
    data.frame(component = "day", partial = I(list(c(TRUE, FALSE, TRUE)))),
    data.frame(component = "hour", partial = I(list(c(TRUE, TRUE, TRUE)))),
    data.frame(component = "min", partial = I(list(c(TRUE, TRUE, TRUE)))),
    data.frame(component = "sec", partial = I(list(c(TRUE, TRUE, TRUE)))),
    data.frame(component = "tzhour", partial = I(list(c(FALSE, FALSE, TRUE))))
  )
  # the cases cover every component the object carries
  expect_identical(cases$component, colnames(vctrs::field(x, "pttm_mat")))

  for (i in seq_len(nrow(cases))) {
    comp <- cases$component[i]
    expected <- cases$partial[[i]]

    expect_identical(unname(has_partial(x, comp)), expected, info = comp)
    expect_identical(unname(has_partial(x, components = comp)), expected, info = comp)
    expect_identical(
      unname(eval(substitute(has_partial(x, name), list(name = as.name(comp))))),
      expected,
      info = paste("bare", comp)
    )
    expect_identical(
      unname(eval(substitute(has_partial(x, text), list(text = comp)))),
      expected,
      info = paste("literal", comp)
    )
  }
})

test_that("bare names, literals and variables can be mixed", {
  x <- as.parttime(c("2015-04", "2015-04-13", NA))
  comp <- "day"
  both <- c("year", "day")

  expect_identical(unname(has_partial(x, year, month)), c(FALSE, FALSE, TRUE))
  expect_identical(unname(has_partial(x, year, "month", comp)), c(TRUE, FALSE, TRUE))
  expect_identical(unname(has_partial(x, both)), c(TRUE, FALSE, TRUE))
  expect_identical(unname(has_partial(x, c("year", "month"))), c(FALSE, FALSE, TRUE))
  expect_identical(unname(has_partial(x, paste0("da", "y"))), c(TRUE, FALSE, TRUE))
})

test_that("a bare component name is the component, whatever a variable of that name holds", {
  x <- as.parttime(c("2015-04", "2015-04-13"))
  month <- "day"

  expect_identical(unname(has_partial(x, month)), c(FALSE, FALSE))
  expect_identical(unname(has_partial(x, components = month)), c(TRUE, FALSE))
})

test_that("a variable is read where the call was written, through another function", {
  pass_on <- function(value, ...) has_partial(value, ...)
  from_local <- function(value) {
    local_comp <- "day"
    pass_on(value, local_comp)
  }
  x <- as.parttime(c("2015-04", "2015-04-13"))

  expect_identical(unname(from_local(x)), c(TRUE, FALSE))
  expect_identical(unname(pass_on(x, day)), c(TRUE, FALSE))
  expect_identical(unname(pass_on(x, "day")), c(TRUE, FALSE))
})

test_that("a component that is neither a name nor character is refused", {
  x <- as.parttime("2015-04-13")

  expect_error(
    has_partial(x, no_such_variable),
    "`no_such_variable` in `...` must be a component of a partial_time (year, month, day, hour, min, sec, tzhour) as a bare name, or give a character vector of them. It gave an error: object 'no_such_variable' not found.",
    fixed = TRUE
  )
  expect_error(
    has_partial(x, 1),
    "`1` in `...` must be a component of a partial_time (year, month, day, hour, min, sec, tzhour) as a bare name, or give a character vector of them. It gave a numeric.",
    fixed = TRUE
  )
  expect_error(has_partial(x, mean), "It gave a function.", fixed = TRUE)
  expect_error(has_partial(x, NULL), "It gave a NULL.", fixed = TRUE)
})

test_that("a variable that names no component is refused by its value", {
  x <- as.parttime("2015-04-13")
  comp <- "secfrac"

  expect_error(has_partial(x, comp), "not secfrac", fixed = TRUE)
  expect_error(has_partial(x, "tzmin"), "not tzmin", fixed = TRUE)
  expect_error(has_partial(x, NA_character_), "not NA", fixed = TRUE)
})

test_that("no components leave nothing to be partial", {
  x <- as.parttime(c("2015-04", NA))

  expect_identical(unname(has_partial(x, character(0))), c(FALSE, FALSE))
  expect_identical(unname(has_partial(x, components = character(0))), c(FALSE, FALSE))
})

test_that("degenerate input", {
  expect_equal(unname(has_partial(as.parttime(character(0)))), logical(0))
  expect_equal(unname(has_partial(as.parttime(NA_character_))), TRUE)

  comp <- "month"
  expect_identical(unname(has_partial(as.parttime(character(0)), comp)), logical(0))
  expect_identical(unname(has_partial(as.parttime(NA_character_), comp)), TRUE)
  expect_identical(unname(has_partial(as.parttime("2015"), comp)), TRUE)
  expect_identical(unname(has_partial(as.parttime("2015-04"), comp)), FALSE)
})
