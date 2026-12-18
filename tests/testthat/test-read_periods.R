test_that("read_periods() reads EventMeasure _Period.txt files (BRUVs)", {
  dat <- quietly(read_periods(fixture_dir("em_bruvs")))

  expect_equal(nrow(dat), 2)
  expect_equal(dat$sample, c("EG-C01-001", "EG-C01-043"))
  expect_true(all(c("time_start", "time_end", "has_end") %in% names(dat)))
  expect_false(any(c("timestart", "timeend", "hasend") %in% names(dat)))
  expect_type(dat$time_start, "double")
  expect_equal(dat$time_start, c(1.99199, 1.93137))
  expect_equal(dat$time_end, c(61.99193, 61.93131))
})

test_that("read_periods() handles DOVs periods, including a missing end time", {
  dat <- quietly(read_periods(fixture_dir("em_dovs"), method = "DOVs"))

  expect_equal(dat$sample, c("Fish_MB5-1", "Fish_MB5-2"))
  # The first period in the fixture has no TimeEnd recorded
  expect_true(is.na(dat$time_end[1]))
  expect_equal(dat$time_end[2], 14.93467)
})

test_that("read_periods() returns the standard columns when no files are found", {
  dat <- quietly(read_periods(empty_dir()))

  expect_equal(nrow(dat), 0)
  expect_true(all(c("campaignid", "sample", "time_start", "time_end",
                    "has_end") %in% names(dat)))
})
