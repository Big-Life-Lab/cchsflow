# ==============================================================================
# Tests for calculate_energy_exp
#
# The time inputs are totals over the last 7 days, so weekly MET-minutes / 7 / 60
# is the daily average. The number of active days must not change the result.
# ==============================================================================

# Adult (18+): recreational minutes in PAA_050, vigorous minutes in PAADVVIG
adult_energy_exp <- function(minutes, vigorous, days) {
  calculate_energy_exp(
    age = 50, PAA_045 = 0, PAA_050 = minutes, PAA_075 = 0, PAA_080 = 0,
    PAADVDYS = days, PAADVVIG = vigorous,
    PAYDVTOA = haven::tagged_na("a"), PAYDVADL = haven::tagged_na("a"),
    PAYDVVIG = haven::tagged_na("a"), PAYDVDYS = haven::tagged_na("a")
  )
}

# Youth (12-17): leisure minutes in PAYDVADL, vigorous minutes in PAYDVVIG
youth_energy_exp <- function(minutes, vigorous, days) {
  calculate_energy_exp(
    age = 15, PAA_045 = haven::tagged_na("a"), PAA_050 = haven::tagged_na("a"),
    PAA_075 = haven::tagged_na("a"), PAA_080 = haven::tagged_na("a"),
    PAADVDYS = haven::tagged_na("a"), PAADVVIG = haven::tagged_na("a"),
    PAYDVTOA = 0, PAYDVADL = minutes, PAYDVVIG = vigorous, PAYDVDYS = days
  )
}

test_that("210 moderate minutes a week is 1.5 kcal/kg/day on any number of days", {
  for (days in 1:7) {
    expect_equal(adult_energy_exp(210, 0, days), 1.5)
    expect_equal(youth_energy_exp(210, 0, days), 1.5)
  }
})

test_that("vigorous minutes are weighted at 6 METs and moderate minutes at 3", {
  # All vigorous: 210 * 6 / 7 / 60
  expect_equal(adult_energy_exp(210, 210, 3), 3)
  expect_equal(youth_energy_exp(210, 210, 3), 3)
  # 120 moderate and 60 vigorous: (120 * 3 + 60 * 6) / 7 / 60
  expect_equal(adult_energy_exp(180, 60, 5), 720 / 420)
  expect_equal(youth_energy_exp(180, 60, 5), 720 / 420)
})

test_that("hours and minutes from both adult activity types are summed", {
  # 1 h 30 min recreational plus 45 min other = 135 moderate minutes
  result <- calculate_energy_exp(50, 1, 30, 0, 45, 3, 0,
    haven::tagged_na("a"), haven::tagged_na("a"),
    haven::tagged_na("a"), haven::tagged_na("a"))
  expect_equal(result, 135 * 3 / 7 / 60)
})

test_that("no activity gives 0", {
  expect_equal(adult_energy_exp(0, 0, 0), 0)
  expect_equal(youth_energy_exp(0, 0, 0), 0)
})

test_that("active days not stated still gives a missing value", {
  expect_true(is.na(adult_energy_exp(210, 0, haven::tagged_na("b"))))
  expect_true(is.na(youth_energy_exp(210, 0, haven::tagged_na("b"))))
})

# ==============================================================================
# Tests for categorize_energy_exp
# ==============================================================================

# --- Category 1: Inactive (< 1.5) ---

test_that("categorize_energy_exp returns 1 for 0", {
  expect_equal(categorize_energy_exp(0), 1)
})

test_that("categorize_energy_exp returns 1 for 0.5", {
  expect_equal(categorize_energy_exp(0.5), 1)
})

test_that("categorize_energy_exp returns 1 for 1.49", {
  expect_equal(categorize_energy_exp(1.49), 1)
})

# --- Category 2: Moderately active (1.5 to < 3.0) ---

test_that("categorize_energy_exp returns 2 for 1.5 (boundary)", {
  expect_equal(categorize_energy_exp(1.5), 2)
})

test_that("categorize_energy_exp returns 2 for 2.0", {
  expect_equal(categorize_energy_exp(2.0), 2)
})

test_that("categorize_energy_exp returns 2 for 2.99", {
  expect_equal(categorize_energy_exp(2.99), 2)
})

# --- Category 3: Active (>= 3.0) ---

test_that("categorize_energy_exp returns 3 for 3.0 (boundary)", {
  expect_equal(categorize_energy_exp(3.0), 3)
})

test_that("categorize_energy_exp returns 3 for 5.0", {
  expect_equal(categorize_energy_exp(5.0), 3)
})

test_that("categorize_energy_exp returns 3 for 10.0", {
  expect_equal(categorize_energy_exp(10.0), 3)
})

# --- NA(a): not applicable ---

test_that("categorize_energy_exp returns NA(a) for tagged_na a", {
  expect_equal(categorize_energy_exp(haven::tagged_na("a")), "NA(a)")
})

# --- NA(b): missing ---

test_that("categorize_energy_exp returns NA(b) for tagged_na b", {
  expect_equal(categorize_energy_exp(haven::tagged_na("b")), "NA(b)")
})

test_that("categorize_energy_exp returns NA for regular NA", {
  expect_true(is.na(categorize_energy_exp(NA_real_)))
})

test_that("categorize_energy_exp returns NA(b) for negative values", {
  expect_equal(categorize_energy_exp(-1), "NA(b)")
})

# --- Vector inputs ---

test_that("categorize_energy_exp works with vector inputs", {
  result <- categorize_energy_exp(c(0.5, 2.0, 4.0))
  expect_equal(result, c(1, 2, 3))
})

test_that("categorize_energy_exp handles mixed vector with NA", {
  result <- categorize_energy_exp(c(0.5, haven::tagged_na("a"), 3.0))
  expect_equal(result[1], "1")       # character due to mixed vector
  expect_equal(result[2], "NA(a)")
  expect_equal(result[3], "3")
})
