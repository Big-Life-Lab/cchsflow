# ==============================================================================
# Tests for PUMF variables whose categories changed between cycles
#
# Statistics Canada kept the variable names in the 2019-2020 and 2022 PUMF but
# released fewer categories. A detailed variable must not list a database whose
# source has different categories (#201).
# ==============================================================================

recode_grouped <- function(source_var, values, database, variable) {
  df <- data.frame(values)
  names(df) <- source_var
  out <- suppressWarnings(suppressMessages(rec_with_table(
    stats::setNames(list(df), database),
    variables = variable,
    database_name = database,
    variable_details = variable_details,
    log = FALSE,
    notes = FALSE
  )))
  if (!is.data.frame(out)) out <- out[[1]]
  as.character(out[[variable]])
}

databases_for <- function(variable) {
  in_list <- function(x) unique(trimws(unlist(strsplit(x, ","))))
  sheet <- in_list(variables$databaseStart[variables$variable == variable])
  details <- in_list(
    variable_details$databaseStart[variable_details$variable == variable])
  expect_setequal(sheet, details)
  sheet
}

# --- Detailed variables are limited to cycles with detailed categories --------

test_that("detailed variables do not list PUMF cycles with grouped sources", {
  expect_false("cchs2019_2020_p" %in% databases_for("DHHGMS"))
  expect_false(any(c("cchs2019_2020_p", "cchs2022_p") %in%
                     databases_for("DHHGHSZ")))
  grouped_age <- c("cchs2019_2020_p", "cchs2022_p", "cchs2023_p")
  expect_false(any(grouped_age %in% databases_for("DHHGAGE_2005plus")))
  expect_false(any(grouped_age %in% databases_for("DHHGAGE_cat8")))
})

test_that("detailed variables keep the earlier cycles", {
  expect_equal(recode_grouped("DHHGMS", 1:4, "cchs2017_2018_p", "DHHGMS"),
               as.character(1:4))
  expect_equal(recode_grouped("DHHDGHSZ", 1:5, "cchs2017_2018_p", "DHHGHSZ"),
               as.character(1:5))
  expect_equal(recode_grouped("DHHGAGE", c(1, 16), "cchs2017_2018_p",
                              "DHHGAGE_2005plus"), c("1", "16"))
})

# --- DHHGMS_cat2: partnered or not --------------------------------------------

test_that("DHHGMS_cat2 collapses the four-group source", {
  codes <- c(1, 2, 3, 4, 6, 7, 9)
  expected <- c("1", "1", "2", "2", "NA(a)", "NA(b)", "NA(b)")
  expect_equal(recode_grouped("DHHAGMS", codes, "cchs2001_p", "DHHGMS_cat2"),
               expected)
  expect_equal(recode_grouped("DHHGMS", codes, "cchs2017_2018_p",
                              "DHHGMS_cat2"), expected)
})

test_that("DHHGMS_cat2 keeps the two groups of the 2019-2020 source", {
  expect_equal(recode_grouped("DHHGMS", c(1, 2, 6, 7, 9), "cchs2019_2020_p",
                              "DHHGMS_cat2"),
               c("1", "2", "NA(a)", "NA(b)", "NA(b)"))
})

# --- DHHGHSZ_cat2: lives alone or not -----------------------------------------

test_that("DHHGHSZ_cat2 collapses the five-group source", {
  expect_equal(recode_grouped("DHHDGHSZ", c(1, 2, 3, 4, 5, 6, 9),
                              "cchs2017_2018_p", "DHHGHSZ_cat2"),
               c("1", "2", "2", "2", "2", "NA(a)", "NA(b)"))
})

test_that("DHHGHSZ_cat2 keeps the two groups of the 2019+ sources", {
  for (db in c("cchs2019_2020_p", "cchs2022_p")) {
    expect_equal(recode_grouped("DHHDGHSZ", c(1, 2, 6, 9), db, "DHHGHSZ_cat2"),
                 c("1", "2", "NA(a)", "NA(b)"))
  }
})

# --- DHHGAGE_cat5: 2001 and 2003 have 15 source groups, not 16 ----------------

test_that("DHHGAGE_cat5 maps the 15-group ages of 2001 and 2003", {
  # 1 = 12-14, 2 = 15-19, then five-year groups to 14 = 75-79, 15 = 80+
  expected <- as.character(rep(1:5, times = c(2, 4, 4, 4, 1)))
  expect_equal(recode_grouped("DHHAGAGE", 1:15, "cchs2001_p", "DHHGAGE_cat5"),
               expected)
  expect_equal(recode_grouped("DHHCGAGE", 1:15, "cchs2003_p", "DHHGAGE_cat5"),
               expected)
})

test_that("DHHGAGE_cat5 still maps the 16-group ages of 2005 to 2018", {
  # 1 = 12-14, 2 = 15-17, 3 = 18-19, then five-year groups to 16 = 80+
  expected <- as.character(rep(1:5, times = c(3, 4, 4, 4, 1)))
  expect_equal(recode_grouped("DHHEGAGE", 1:16, "cchs2005_p", "DHHGAGE_cat5"),
               expected)
  expect_equal(recode_grouped("DHHGAGE", 1:16, "cchs2017_2018_p",
                              "DHHGAGE_cat5"), expected)
})

# --- One set of age groups per variable ---------------------------------------

test_that("DHHGAGE_cat5 has one set of age groups in every cycle", {
  expect_false(any(c("cchs2019_2020_p", "cchs2022_p", "cchs2023_p") %in%
                     databases_for("DHHGAGE_cat5")))
  rows <- variable_details[variable_details$variable == "DHHGAGE_cat5" &
                             variable_details$recEnd %in% 1:5, ]
  labels <- tapply(rows$catLabelLong, rows$recEnd, function(x) length(unique(x)))
  expect_true(all(labels == 1))
})

test_that("DHHGAGE_cat5_2005plus collapses the 16-group ages of 2005 to 2018", {
  # 1 = 12-17, 2 = 18-34, 3 = 35-49, 4 = 50-64, 5 = 65+
  expected <- as.character(rep(1:5, times = c(2, 4, 3, 3, 4)))
  expect_equal(recode_grouped("DHHEGAGE", 1:16, "cchs2005_p",
                              "DHHGAGE_cat5_2005plus"), expected)
  expect_equal(recode_grouped("DHHGAGE", c(1:16, 96, 97, 99), "cchs2017_2018_p",
                              "DHHGAGE_cat5_2005plus"),
               c(expected, "NA(a)", "NA(b)", "NA(b)"))
})

test_that("DHHGAGE_cat5_2005plus keeps the five groups of the 2019+ sources", {
  for (db in c("cchs2019_2020_p", "cchs2022_p", "cchs2023_p")) {
    expect_equal(recode_grouped("DHHGAGE", c(1:5, 96, 99), db,
                                "DHHGAGE_cat5_2005plus"),
                 c(as.character(1:5), "NA(a)", "NA(b)"))
  }
})

test_that("DHHGAGE_cat5_2005plus omits 2001 and 2003, where 15 to 19 is one group", {
  expect_false(any(c("cchs2001_p", "cchs2003_p") %in%
                     databases_for("DHHGAGE_cat5_2005plus")))
})
