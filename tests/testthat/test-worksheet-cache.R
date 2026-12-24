# ==============================================================================
# Tests for keeping worksheet files in memory (#204)
# ==============================================================================

counting_reader <- function() {
  n <- 0
  list(read = function(path) { n <<- n + 1; readLines(path) },
       count = function() n)
}

test_that("read_file_once() reads an unchanged file once", {
  path <- withr::local_tempfile(lines = "a")
  reader <- counting_reader()
  expect_equal(read_file_once(path, reader$read), "a")
  expect_equal(read_file_once(path, reader$read), "a")
  expect_equal(reader$count(), 1)
})

test_that("read_file_once() reads a changed file again", {
  path <- withr::local_tempfile(lines = "a")
  reader <- counting_reader()
  read_file_once(path, reader$read)
  writeLines("longer than before", path)
  expect_equal(read_file_once(path, reader$read), "longer than before")
  # Same size, new modification time
  writeLines("LONGER THAN BEFORE", path)
  Sys.setFileTime(path, Sys.time() + 60)
  expect_equal(read_file_once(path, reader$read), "LONGER THAN BEFORE")
  expect_equal(reader$count(), 3)
})

test_that("changing a returned worksheet does not change the stored one", {
  first <- load_worksheet_metadata("variable_details", use_rdata = FALSE)
  altered <- first
  altered$recEnd <- "changed"
  expect_identical(
    load_worksheet_metadata("variable_details", use_rdata = FALSE), first)
})

test_that("the CSV worksheet is parsed once for repeated look-ups", {
  load_worksheet_metadata("variable_details", use_rdata = FALSE)
  testthat::local_mocked_bindings(
    read_worksheet_csv = function(path) stop("worksheet was read again"))
  expect_s3_class(
    load_worksheet_metadata("variable_details", use_rdata = FALSE),
    "data.frame")
})
