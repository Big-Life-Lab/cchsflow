# BMI function tests — silver tier (source-agnostic)
# Tests unified BMI functions with semantic parameters.
# Same functions serve both PUMF and Master via worksheet routing.

library(testthat)
library(haven)
library(dplyr)

# ===========================================================================
# calculate_bmi() — BMI from height and weight
# ===========================================================================

test_that("calculate_bmi() computes BMI for valid scalar inputs", {
  result <- calculate_bmi(height_m = 1.75, weight_kg = 70)
  expect_equal(result, 70 / (1.75^2), tolerance = 1e-6)
})

test_that("calculate_bmi() computes BMI for valid vector inputs", {
  heights <- c(1.65, 1.75, 1.80)
  weights <- c(60, 70, 80)
  result <- calculate_bmi(height_m = heights, weight_kg = weights)
  expected <- weights / (heights^2)
  expect_equal(result, expected, tolerance = 1e-6)
  expect_length(result, 3)
})

test_that("calculate_bmi() converts CCHS triple-digit missing codes", {
  result_996 <- calculate_bmi(height_m = 996, weight_kg = 70)
  expect_true(is.na(result_996))

  result_999 <- calculate_bmi(height_m = 1.75, weight_kg = 999)
  expect_true(is.na(result_999))
})

test_that("calculate_bmi() preserves tagged_na inputs", {
  result_a <- calculate_bmi(height_m = tagged_na("a"), weight_kg = 70)
  expect_true(is.na(result_a))

  result_b <- calculate_bmi(height_m = 1.75, weight_kg = tagged_na("b"))
  expect_true(is.na(result_b))
})

test_that("calculate_bmi() handles regular NA inputs", {
  result <- calculate_bmi(height_m = NA, weight_kg = 70)
  expect_true(is.na(result))
})

test_that("calculate_bmi() handles mixed valid and missing in vectors", {
  heights <- c(1.75, 996, NA, 1.80)
  weights <- c(70,   70,  70, 999)
  result <- calculate_bmi(height_m = heights, weight_kg = weights)
  expect_equal(result[1], 70 / (1.75^2), tolerance = 1e-6)
  expect_true(is.na(result[2]))
  expect_true(is.na(result[3]))
  expect_true(is.na(result[4]))
})

test_that("calculate_bmi() supports output_format parameter", {
  result_tagged <- calculate_bmi(height_m = 996, weight_kg = 70,
                                  output_format = "tagged_na")
  expect_true(is.na(result_tagged))

  result_valid <- calculate_bmi(height_m = 1.75, weight_kg = 70,
                                output_format = "original")
  expect_equal(result_valid, 70 / (1.75^2), tolerance = 1e-6)
})

test_that("calculate_bmi() works in dataframe context via mutate", {
  df <- data.frame(
    height_m = c(1.75, 1.60, 996),
    weight_kg = c(70, 55, 70)
  )
  result <- df %>% mutate(bmi = calculate_bmi(height_m, weight_kg))
  expect_equal(result$bmi[1], 70 / (1.75^2), tolerance = 1e-6)
  expect_equal(result$bmi[2], 55 / (1.60^2), tolerance = 1e-6)
  expect_true(is.na(result$bmi[3]))
})

# ===========================================================================
# adjust_bmi() — bias-corrected BMI
# ===========================================================================

test_that("adjust_bmi() applies male correction", {
  raw_bmi <- 70 / (1.75^2)
  expected <- -1.07575 + 1.07592 * raw_bmi
  result <- adjust_bmi(sex = 1, height_m = 1.75, weight_kg = 70)
  expect_equal(result, expected, tolerance = 1e-4)
})

test_that("adjust_bmi() applies female correction", {
  raw_bmi <- 60 / (1.65^2)
  expected <- -0.12374 + 1.05129 * raw_bmi
  result <- adjust_bmi(sex = 2, height_m = 1.65, weight_kg = 60)
  expect_equal(result, expected, tolerance = 1e-4)
})

test_that("adjust_bmi() handles missing sex codes", {
  result_6 <- adjust_bmi(sex = 6, height_m = 1.75, weight_kg = 70)
  expect_true(is.na(result_6))

  result_9 <- adjust_bmi(sex = 9, height_m = 1.75, weight_kg = 70)
  expect_true(is.na(result_9))
})

test_that("adjust_bmi() handles missing height/weight", {
  result <- adjust_bmi(sex = 1, height_m = 996, weight_kg = 70)
  expect_true(is.na(result))
})

test_that("adjust_bmi() handles invalid sex values", {
  result <- adjust_bmi(sex = 3, height_m = 1.75, weight_kg = 70)
  expect_true(is.na(result))
})

test_that("adjust_bmi() works with vectors", {
  s <- c(1, 2, 6)
  heights <- c(1.75, 1.65, 1.80)
  weights <- c(70, 60, 80)
  result <- adjust_bmi(sex = s, height_m = heights, weight_kg = weights)
  expect_false(is.na(result[1]))
  expect_false(is.na(result[2]))
  expect_true(is.na(result[3]))
})

test_that("adjust_bmi() works in dataframe context via mutate", {
  df <- data.frame(sex = c(1, 2), height_m = c(1.75, 1.65),
                   weight_kg = c(70, 60))
  result <- df %>% mutate(cor_bmi = adjust_bmi(sex, height_m, weight_kg))
  expect_false(is.na(result$cor_bmi[1]))
  expect_false(is.na(result$cor_bmi[2]))
})

# ===========================================================================
# categorize_bmi() — 4-category WHO classification
# ===========================================================================

test_that("categorize_bmi() maps to correct WHO categories", {
  expect_equal(categorize_bmi(bmi = 16.0), 1L)
  expect_equal(categorize_bmi(bmi = 22.0), 2L)
  expect_equal(categorize_bmi(bmi = 27.0), 3L)
  expect_equal(categorize_bmi(bmi = 35.0), 4L)
})

test_that("categorize_bmi() handles WHO boundary values", {
  expect_equal(categorize_bmi(bmi = 18.4), 1L)
  expect_equal(categorize_bmi(bmi = 18.5), 2L)
  expect_equal(categorize_bmi(bmi = 24.9), 2L)
  expect_equal(categorize_bmi(bmi = 25.0), 3L)
  expect_equal(categorize_bmi(bmi = 29.9), 3L)
  expect_equal(categorize_bmi(bmi = 30.0), 4L)
})

test_that("categorize_bmi() handles missing inputs", {
  result_na <- categorize_bmi(bmi = NA)
  expect_true(is.na(result_na))

  result_tagged <- categorize_bmi(bmi = tagged_na("b"))
  expect_equal(result_tagged, "NA(b)")
})

test_that("categorize_bmi() works with vectors", {
  bmi_vals <- c(16, 22, 27, 35, NA)
  result <- categorize_bmi(bmi = bmi_vals)
  expect_equal(result[1], 1L)
  expect_equal(result[2], 2L)
  expect_equal(result[3], 3L)
  expect_equal(result[4], 4L)
  expect_true(is.na(result[5]))
})

test_that("categorize_bmi() works in dataframe context via mutate", {
  df <- data.frame(bmi = c(16.5, 22.0, 27.3, 35.0))
  result <- df %>% mutate(bmi_cat = categorize_bmi(bmi))
  expect_equal(result$bmi_cat, c(1L, 2L, 3L, 4L))
})

# ===========================================================================
# Deprecated aliases — backwards compatibility
# Legacy aliases (bmi_fun, adjusted_bmi_fun, bmi_fun_cat) exist in
# R/legacy/bmi-legacy.R but are not exported. Tests removed as part of
# CRAN submission cleanup (re: #189).
# ===========================================================================

# ===========================================================================
# Source ranges and source categories
# ===========================================================================

recode_bmi <- function(df, variables, database) {
  # rec_with_table() needs a data frame with more than one column
  out <- suppressWarnings(suppressMessages(rec_with_table(
    data.frame(id = seq_len(nrow(df)), df), variables = variables,
    database_name = database, variable_details = variable_details,
    log = FALSE, notes = FALSE)))
  as.data.frame(out)
}

test_that("BMI functions accept every weight the Master worksheet allows", {
  # 136 kg is above the PUMF limit (135) and within the Master limit (258.75)
  expect_equal(calculate_bmi(c(1.80, 1.80), c(136, 200)),
               c(136, 200) / 1.80^2, tolerance = 1e-6)
  expect_equal(adjust_bmi(1, 1.80, 150),
               -1.07575 + 1.07592 * 150 / 1.80^2, tolerance = 1e-6)
  r <- recode_bmi(data.frame(HWTDVHTM = c(1.8, 1.8), HWTDVWTK = c(80, 150)),
                  c("HWTDHTM", "HWTDWTK", "HWTDBMI_der"), "cchs2017_2018_m")
  expect_equal(as.numeric(r$HWTDBMI_der), c(80, 150) / 1.8^2, tolerance = 1e-6)
})

test_that("2001 and 2003 height codes convert to the inches in their labels", {
  # Codes 1 to 31 are 44 to 74 inches. Statistics Canada's BMI uses 74 inches
  # (1.880 m) for the top group, "74+".
  for (x in list(c("HWTAGHT", "cchs2001_p"), c("HWTCGHT", "cchs2003_p"))) {
    df <- data.frame(1:31)
    names(df) <- x[1]
    r <- recode_bmi(df, "HWTGHTM", x[2])
    expect_equal(as.numeric(r$HWTGHTM), (1:31 + 43) * 0.0254, tolerance = 1e-3)
  }
})

test_that("PUMF weights of 137 kg, the 2001 and 2003 maximum, are kept", {
  r <- recode_bmi(data.frame(HWTAGWTK = c(27, 135, 137, 999.96)), "HWTGWTK",
                  "cchs2001_p")
  expect_equal(as.numeric(r$HWTGWTK)[1:3], c(27, 135, 137))
  expect_true(is.na(r$HWTGWTK[4]))
})

test_that("BMI values are not listed for the 2019-2020 PUMF, which has none", {
  vars <- c("HWTGHTM", "HWTGWTK", "HWTGBMI", "HWTGBMI_der", "HWTGBMI_der_cat4",
            "HWTGBMI_der_cat6", "HWTGCOR", "HWTGCOR_der")
  expect_true(all(vars %in% variables$variable))
  expect_false(any(grepl("cchs2019_2020_p",
    variables$databaseStart[variables$variable %in% vars])))
  expect_false(any(grepl("cchs2019_2020_p",
    variable_details$databaseStart[variable_details$variable %in% vars])))
})

# ===========================================================================
# categorize_bmi_adult() -- six WHO classes, ages 18 and over
# ===========================================================================

test_that("categorize_bmi_adult() maps the WHO boundaries", {
  bmi <- c(18.4, 18.5, 24.9, 25, 29.9, 30, 34.9, 35, 39.9, 40, 55)
  expect_equal(as.character(categorize_bmi_adult(bmi, age = rep(50, 11))),
               as.character(c(1, 2, 2, 3, 3, 4, 4, 5, 5, 6, 6)))
})

test_that("categorize_bmi_adult() is not applicable under age 18", {
  r <- categorize_bmi_adult(c(22, 22, 22, NA), age = c(12, 17, 18, 17))
  expect_equal(as.character(r), c("NA(a)", "NA(a)", "2", "NA(a)"))
})

test_that("categorize_bmi_adult() tracks missing inputs", {
  r <- categorize_bmi_adult(
    c(tagged_na("a"), tagged_na("b"), NA, 22, 22),
    age = c(50, 50, 50, tagged_na("b"), NA))
  # A plain NA stays NA, as in categorize_bmi()
  expect_equal(as.character(r), c("NA(a)", "NA(b)", NA, "NA(b)", NA))
})

test_that("categorize_bmi_adult() works in dataframe context via mutate", {
  df <- data.frame(bmi = c(22, 33, 41), age = c(30, 70, 15))
  r <- dplyr::mutate(df, class = categorize_bmi_adult(bmi, age))
  expect_equal(as.character(r$class), c("2", "4", "NA(a)"))
})

test_that("BMI classes cover ages 65 and over in the 2001 PUMF", {
  # Statistics Canada's own 2001 BMI (HWTAGBMI) covers ages 20 to 64 only
  df <- data.frame(DHHAGAGE = c(2, 3, 12, 15), HWTAGHT = 23,
                   HWTAGWTK = c(70, 70, 90, 110), HWTAGBMI = c(NA, 24.3, NA, NA))
  r <- recode_bmi(df, c("DHHGAGE_cont", "HWTGHTM", "HWTGWTK", "HWTGBMI",
                        "HWTGBMI_der", "HWTGBMI_der_cat6"), "cchs2001_p")
  expect_equal(is.na(r$HWTGBMI), c(TRUE, FALSE, TRUE, TRUE))
  expect_false(any(is.na(as.numeric(r$HWTGBMI_der))))
  expect_equal(as.character(r$HWTGBMI_der_cat6), c("NA(a)", "2", "4", "5"))
})

test_that("Master BMI classes use DHH_AGE", {
  r <- recode_bmi(data.frame(DHH_AGE = c(17, 18, 70), HWTDVHTM = 1.7,
                             HWTDVWTK = c(70, 70, 150)),
                  c("DHH_AGE", "HWTDHTM", "HWTDWTK", "HWTDBMI_der",
                    "HWTDBMI_der_cat6"), "cchs2017_2018_m")
  expect_equal(as.character(r$HWTDBMI_der_cat6), c("NA(a)", "2", "6"))
})

# ===========================================================================
# HWTGISW_cat2 -- overweight or obese, ages 18 and over, across the 2019 break
# ===========================================================================

test_that("HWTGISW_cat2 collapses four classes and keeps two from 2019", {
  codes <- c(1, 2, 3, 4, 6, 9)
  expected <- c("1", "1", "2", "2", "NA(a)", "NA(b)")
  sources <- c(cchs2003_p = "HWTCGISW", cchs2005_p = "HWTEGISW",
               cchs2013_2014_p = "HWTGISW", cchs2017_2018_p = "HWTDGISW")
  for (db in names(sources)) {
    df <- data.frame(codes)
    names(df) <- sources[[db]]
    expect_equal(as.character(recode_bmi(df, "HWTGISW_cat2", db)$HWTGISW_cat2),
                 expected)
  }
  for (db in c("cchs2019_2020_p", "cchs2022_p")) {
    df <- data.frame(HWTDGISW = c(1, 2, 6, 9))
    expect_equal(as.character(recode_bmi(df, "HWTGISW_cat2", db)$HWTGISW_cat2),
                 c("1", "2", "NA(a)", "NA(b)"))
  }
})
