test_that("if_else2 returns TRUE when boolean condition is TRUE", {
  expect_equal(if_else2(1 < 2, TRUE, FALSE), TRUE)
})

test_that("if_else2 returns FALSE when boolean condition is FALSE", {
  expect_equal(if_else2(1 > 2, TRUE, FALSE), FALSE)
})

test_that("if_else2 returns FALSE when the condition evaluates to NA", {
  expect_equal(if_else2(1 < NA, TRUE, FALSE), FALSE)
})

test_that("a name that is not in the worksheet warns, and gets the codes from YAML", {
  expect_warning(rules <- missing_rules("not_in_the_worksheet"), "has no rules")
  expect_equal(rules$tags[match(c(996, 999), rules$codes)], c("a", "b"))
  expect_equal(rules$tags[match(c(6, 9), rules$codes)], c("a", "b"))
})

test_that("the warning for an unknown name is given once in a session", {
  expect_warning(missing_rules("another_unknown_name"), "has no rules")
  expect_no_warning(missing_rules("another_unknown_name"))
})

test_that("any_missing works without HWTGBMI_der fallback", {
  # Simulate a DV function calling any_missing with a parameter name
  f <- function(cigs) suppressWarnings(any_missing(cigs))
  result <- f(c(10, NA, 999))
  expect_equal(result, c(FALSE, TRUE, TRUE))
})

test_that("get_priority_missing works without HWTGBMI_der fallback", {
  # Two vectors: one with NA(a), one with NA(b)
  # A required question without an answer wins over a skipped one
  result <- suppressWarnings(
    get_priority_missing(
      c(haven::tagged_na("a")),
      c(haven::tagged_na("b"))
    )
  )
  expect_true(haven::is_tagged_na(result[1], "b"))
})

test_that("clean_variables accepts labelled numeric vectors", {
  x <- c(5.5, 10.2, NA)
  attr(x, "label") <- "Time since quit"
  attr(x, "unit") <- "years"
  attr(x, "label_long") <- "SMK_09A continuous"

  expect_no_error(
    suppressWarnings(
      clean_variables(list(SMK_09A_cont = x))
    )
  )
})
