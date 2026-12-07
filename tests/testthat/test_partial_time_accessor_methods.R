test_that("NAMESPACE registers the replacement methods and exports none by name", {
  root <- system.file(package = "parttime")
  ns <- parseNamespaceFile(basename(root), dirname(root))

  # an exported method is reachable past its generic, as `day<-.partial_time`
  expect_identical(grep("<-.", ns$exports, fixed = TRUE, value = TRUE), character(0))

  registered <- paste(ns$S3methods[, 1], ns$S3methods[, 2])
  setters <- paste0(c("year", "month", "day", "hour", "minute", "second", "tz"), "<-")
  expect_identical(setdiff(paste(setters, "partial_time"), registered), character(0))
})
