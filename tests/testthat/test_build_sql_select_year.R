# library(NVIdb)
library(testthat)
# context("PJS build_sql_select_year")

test_that("build_sql_select_year handles a single year", {
  expect_equal(
    build_sql_select_year(2000, "aar"),
    "aar = 2000"
  )
})

test_that("build_sql_select_year handles consecutive years", {
  expect_equal(
    build_sql_select_year(2000:2005, "aar"),
    "aar >= 2000 AND aar <= 2005"
  )

  expect_equal(
    build_sql_select_year(c(2000, 2001), "aar"),
    "aar >= 2000 AND aar <= 2001"
  )
})

test_that("build_sql_select_year handles non-consecutive years", {
  expect_equal(
    build_sql_select_year(c(2000, 2025), "aar"),
    "aar IN (2000, 2025)"
  )

  expect_equal(
    build_sql_select_year(c(2000, 2005, 2010), "aar"),
    "aar IN (2000, 2005, 2010)"
  )

  expect_equal(
    build_sql_select_year(c(2000, 2001, 2005), "aar"),
    "aar IN (2000, 2001, 2005)"
  )
})

test_that("build_sql_select_year handles unordered years", {
  expect_equal(
    build_sql_select_year(c(2002, 2000, 2001), "aar"),
    "aar >= 2000 AND aar <= 2002"
  )

  expect_equal(
    build_sql_select_year(c(2010, 2000, 2005), "aar"),
    "aar IN (2000, 2005, 2010)"
  )
})

test_that("build_sql_select_year handles duplicate years", {
  expect_equal(
    build_sql_select_year(c(2000, 2000), "aar"),
    "aar = 2000"
  )

  expect_equal(
    build_sql_select_year(c(2000, 2001, 2001, 2002), "aar"),
    "aar >= 2000 AND aar <= 2002"
  )

  expect_equal(
    build_sql_select_year(c(2000, 2005, 2000), "aar"),
    "aar IN (2000, 2005)"
  )
})

test_that("build_sql_select_year handles the current year", {
  current_year <- as.integer(format(Sys.Date(), "%Y"))

  expect_equal(
    build_sql_select_year(current_year, "aar"),
    paste("aar =", current_year)
  )

  expect_equal(
    build_sql_select_year((current_year - 2):current_year, "aar"),
    paste("aar >=", current_year - 2)
  )

  expect_equal(
    build_sql_select_year(c(2000, current_year), "aar"),
    paste0("aar IN (2000, ", current_year, ")")
  )
})

test_that("build_sql_select_year uses the specified variable name", {
  expect_equal(
    build_sql_select_year(c(2000, 2005), "registreringsaar"),
    "registreringsaar IN (2000, 2005)"
  )
})

test_that("errors for build_sql_select_year", {

  expect_error(build_sql_select_year(year = NA, varname = "aar", db = "PJS"),
               regexp = "Contains missing values")

  expect_error(build_sql_select_year(year = "", varname = "aar", db = "PJS"),
               regexp = "Variable 'year': Must be of type 'integerish', not 'character'")

  expect_error(build_sql_select_year(year = "2020", varname = "aar", db = "PJS"),
               regexp = "Variable 'year': Must be of type 'integerish', not 'character'")

  expect_error(build_sql_select_year(year = 2020, varname = NA, db = "PJS"),
               regexp = "Variable 'varname': May not be NA")

  expect_error(build_sql_select_year(year = 2020, varname = "", db = "PJS"),
               regexp = "All elements must have at least 1 characters")

  expect_error(build_sql_select_year(year = 2020, varname = c("aar", "sak.aar"), db = "PJS"),
               regexp = "Must have length 1")

  expect_error(build_sql_select_year(year = 2020, varname = "aar", db = "EOS"),
               regexp = "Must be element of set \\{'PJS'\\}, but is")

})
