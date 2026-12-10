# ==============================================================================
# Tests for employment worksheet rows: LBSDWSS and employment_status
# Recodes are worksheet-only (no derived function), so these tests run
# rec_with_table() on synthetic source columns for each era block.
# ==============================================================================

recode_employment <- function(source_var, values, database, variables) {
  df <- data.frame(values)
  names(df) <- source_var
  out <- suppressWarnings(suppressMessages(rec_with_table(
    stats::setNames(list(df), database),
    variables = variables,
    database_name = database,
    variable_details = variable_details,
    log = FALSE,
    notes = FALSE
  )))
  if (!is.data.frame(out)) out <- out[[1]]
  out
}

as_chr <- function(x) as.character(x)

# --- 4-group sources (2001-2014 PUMF and Master; 2022-2023 Master) ---

test_that("LBSDWSS keeps 4 groups and maps missing codes (2013-2014 PUMF)", {
  out <- recode_employment("LBSDWSS", c(1, 2, 3, 4, 6, 7, 9),
                           "cchs2013_2014_p", "LBSDWSS")
  expect_equal(as_chr(out$LBSDWSS),
               c("1", "2", "3", "4", "NA(a)", "NA(b)", "NA(b)"))
})

test_that("LBSDWSS uses cycle-specific source names before 2007", {
  out <- recode_employment("LBFADWSS", c(1, 4, 6), "cchs2001_p", "LBSDWSS")
  expect_equal(as_chr(out$LBSDWSS), c("1", "4", "NA(a)"))
  out <- recode_employment("LBSEDWSS", c(2, 3, 9), "cchs2005_p", "LBSDWSS")
  expect_equal(as_chr(out$LBSDWSS), c("2", "3", "NA(b)"))
})

test_that("LBSDWSS uses LBFDVWSS for 2022-2023 Master", {
  out <- recode_employment("LBFDVWSS", c(1, 2, 3, 4), "cchs2023_m", "LBSDWSS")
  expect_equal(as_chr(out$LBSDWSS), c("1", "2", "3", "4"))
})

test_that("employment_status collapses 4 groups to employed vs not employed", {
  out <- recode_employment("LBSDWSS", c(1, 2, 3, 4, 6, 8),
                           "cchs2009_2010_p", "employment_status")
  expect_equal(as_chr(out$employment_status),
               c("1", "1", "2", "2", "NA(a)", "NA(b)"))
})

# --- 3-group sources (2015-2018 PUMF, 2015-2021 Master) ---

test_that("employment_status recodes 3-group LBFDVWSS (2017-2018 PUMF)", {
  out <- recode_employment("LBFDVWSS", c(1, 2, 3, 6, 9),
                           "cchs2017_2018_p", "employment_status")
  expect_equal(as_chr(out$employment_status),
               c("1", "1", "2", "NA(a)", "NA(b)"))
})

# --- 2-group grouped sources (2019-2020 and 2022 PUMF) ---

test_that("employment_status recodes grouped LBFDGWSS (2022 PUMF)", {
  out <- recode_employment("LBFDGWSS", c(1, 2, 6, 7, 9),
                           "cchs2022_p", "employment_status")
  expect_equal(as_chr(out$employment_status),
               c("1", "2", "NA(a)", "NA(b)", "NA(b)"))
})

test_that("LBSDWSS is not offered where 'permanently unable' is not separate", {
  dbs <- variables$databaseStart[variables$variable == "LBSDWSS"]
  expect_false(grepl("cchs2015_2016_p|cchs2019_2020_p|cchs2022_p|cchs2019_2020_m",
                     dbs))
})
