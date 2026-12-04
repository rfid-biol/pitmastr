# Tests for workhorse
skip("Ignore test for now")

library(testthat)
library(dplyr)
library(stringr)
library(chron)
library(lubridate)

# Helper: create a temporary directory structure and sample logger files
make_workhorse_fixture <- function() {
  root <- tempfile("workhorse_test_")
  dir.create(root)
  
  logger1 <- file.path(root, "LOGGER_001")
  logger2 <- file.path(root, "LOGGER_002")
  dir.create(logger1)
  dir.create(logger2)
  
  # TXT file: two unique PIT detections and one repeated detection
  writeLines(
    c(
      "01/02/2024 12:34:56.78 123.123456789012 1234",
      "01/02/2024 12:34:56.78 123.123456789012 1234",
      "01/03/2024 13:45:10.25 456.123456789012 5678"
    ),
    file.path(logger1, "detections.txt")
  )
  
  # Another TXT file in a second logger directory
  writeLines(
    "02/04/2024 14:15:16.50 789.123456789012 9012",
    file.path(logger2, "detections.txt")
  )
  
  list(
    root = root,
    logger1 = logger1,
    logger2 = logger2
  )
}


test_that("workhorse returns a list with three elements", {
  fixture <- make_workhorse_fixture()
  old_wd <- getwd()
  on.exit(setwd(old_wd), add = TRUE)
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_"
  )
  
  expect_type(result, "list")
  expect_length(result, 3)
})


test_that("workhorse extracts expected detection columns", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_"
  )
  
  detections <- result[[1]]
  
  expect_true(all(c(
    "date", "time", "pit_id", "serial_num",
    "path", "source", "part_sn", "logger"
  ) %in% names(detections)))
  
  expect_true(all(detections$source == ".txt"))
  expect_true(all(!is.na(detections$pit_id)))
  expect_true(all(grepl(
    "^\\d{3}\\.\\d{12}$",
    detections$pit_id
  )))
})


test_that("workhorse extracts detections from multiple directories", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_"
  )
  
  detections <- result[[1]]
  
  expect_true(any(grepl("LOGGER_001", detections$path)))
  expect_true(any(grepl("LOGGER_002", detections$path)))
  expect_equal(nrow(detections), 4)
})


test_that("workhorse separates test IDs provided as a vector", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_",
    test_id.list = "123.123456789012"
  )
  
  detections <- result[[1]]
  test_tags <- result[[2]]
  
  expect_false(any(
    detections$pit_id == "123.123456789012"
  ))
  
  expect_true(all(
    test_tags$pit_id == "123.123456789012"
  ))
  
  expect_equal(nrow(test_tags), 2)
})


test_that("workhorse separates test IDs using a pattern", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_",
    test_id.patt = "^123\\."
  )
  
  detections <- result[[1]]
  test_tags <- result[[2]]
  
  expect_equal(nrow(test_tags), 2)
  expect_true(all(grepl("^123\\.", test_tags$pit_id)))
  expect_false(any(grepl("^123\\.", detections$pit_id)))
})


test_that("workhorse removes duplicate detections when requested", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_",
    remove.dup = "yes"
  )
  
  detections <- result[[1]]
  duplicates <- result[[3]]
  
  expect_equal(nrow(detections), 3)
  expect_equal(nrow(duplicates), 1)
  
  # No duplicate date/time/PIT ID combinations should remain
  expect_equal(
    nrow(detections),
    nrow(distinct(
      detections,
      date,
      time,
      pit_id
    ))
  )
})


test_that("workhorse retains duplicates by default", {
  fixture <- make_workhorse_fixture()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_"
  )
  
  detections <- result[[1]]
  
  expect_equal(nrow(detections), 4)
})


test_that("workhorse restores the original working directory", {
  fixture <- make_workhorse_fixture()
  old_wd <- getwd()
  
  result <- workhorse(
    directory = fixture$root,
    string = "LOGGER_"
  )
  
  expect_identical(getwd(), old_wd)
})


test_that("workhorse errors when required arguments are missing", {
  expect_error(
    workhorse(string = "LOGGER_"),
    "Missing required argument"
  )
  
  expect_error(
    workhorse(directory = tempdir()),
    "Missing required argument"
  )
})
