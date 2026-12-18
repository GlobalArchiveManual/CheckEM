test_that("read_gen_length() reads Generic _length.csv files (BRUVs)", {
  dat <- quietly(read_gen_length(fixture_dir("generic_bruvs")))

  expect_equal(nrow(dat), 4)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))
  expect_equal(dat$sample, dat$opcode)
  expect_type(dat$length_mm, "double")
  expect_type(dat$number, "double")
  expect_equal(sum(is.na(dat$length_mm)), 3)
  expect_equal(dat$length_mm[4], 287.0321)
})

test_that("read_gen_length() reads old-style Generic lengths (DOVs)", {
  dat <- quietly(read_gen_length(fixture_dir("generic_dovs"), method = "DOVs"))

  expect_equal(nrow(dat), 3)
  expect_equal(unique(dat$sample), "3 Mile-01")
  # Length -> length_mm, and Count is copied into number
  expect_equal(dat$length_mm, c(132.757, 134.102, 120.772))
  expect_equal(dat$number, c(1, 1, 1))
})

test_that("read_gen_length() keeps range, rms and precision from *_mm columns", {
  # GUESS / possible bug: CheckEM's own Generic export names these columns
  # range_mm, rms_mm and precision_mm, but read_gen_length() only fills
  # range, rms and precision, so those come back empty. Remove this skip once
  # we agree on the intended behaviour.
  skip("Known issue: range_mm/rms_mm/precision_mm are not mapped to range/rms/precision")

  dat <- quietly(read_gen_length(fixture_dir("generic_bruvs")))
  expect_equal(dat$range[1], 1463.19475)
  expect_equal(dat$rms[1], 1.45694)
})

test_that("read_gen_length() returns the standard columns when no files are found", {
  dat <- quietly(read_gen_length(empty_dir()))

  expect_equal(nrow(dat), 0)
  expect_true(all(c("campaignid", "sample", "length_mm", "family", "genus",
                    "species", "number") %in% names(dat)))
})
