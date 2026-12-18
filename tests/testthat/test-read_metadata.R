test_that("read_metadata() reads CheckEM-format metadata (BRUVs)", {
  dat <- quietly(read_metadata(fixture_dir("em_bruvs")))

  expect_equal(nrow(dat), 2)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))
  expect_equal(dat$sample, dat$opcode)
  expect_setequal(dat$sample, c("EG-C01-001", "EG-C01-043"))
  expect_true(all(c("latitude_dd", "longitude_dd", "date_time", "depth_m",
                    "successful_count", "successful_length") %in% names(dat)))
  # Everything is read as character; type conversion happens downstream
  expect_type(dat$latitude_dd, "character")
})

test_that("read_metadata() takes campaignid from the file name, not the column", {
  dat <- quietly(read_metadata(fixture_dir("generic_bruvs")))

  expect_equal(nrow(dat), 2)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))
})

test_that("read_metadata() renames old GlobalArchive columns and builds date_time", {
  # Old-style metadata has Latitude/Longitude/Date/Time and no date_time, so
  # read_metadata() looks up the time zone with lutz. Skip if the real lutz
  # package is not available.
  skip_if_not_installed("lutz", minimum_version = "0.3.0")
  skip_if_not_installed("sf")

  dat <- quietly(read_metadata(fixture_dir("generic_dovs"), method = "DOVs"))

  expect_equal(nrow(dat), 1)
  expect_true(all(c("sample", "latitude_dd", "longitude_dd", "depth_m",
                    "date_time", "successful_count") %in% names(dat)))
  expect_equal(dat$sample, "3 Mile-01")
  # GUESS: Marmion (Perth) is UTC+08:00 on 2017-04-01
  expect_equal(dat$date_time, "2017-04-01T11:00:00+08:00")
})

test_that("read_metadata() errors clearly when no metadata files are found", {
  # Changed in #36 (issue #32): an empty folder is now an error, not an empty
  # data frame.
  expect_error(read_metadata(empty_dir()), "No metadata files found")
})

test_that("read_metadata() errors clearly when the folder does not exist", {
  missing <- file.path(tempdir(), "checkem-does-not-exist")
  expect_error(read_metadata(missing), "does not exist")
})
