test_that("read_counts() reads Generic _count.csv files (BRUVs)", {
  dat <- quietly(read_counts(fixture_dir("generic_bruvs")))

  expect_equal(nrow(dat), 4)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))
  expect_equal(dat$sample, dat$opcode)
  expect_type(dat$count, "double")
  expect_equal(dat$count, c(1, 1, 1, 26))
})

test_that("read_counts() reads old-style Generic counts with a Sample column (DOVs)", {
  dat <- quietly(read_counts(fixture_dir("generic_dovs"), method = "DOVs"))

  expect_equal(nrow(dat), 3)
  expect_true(all(dat$campaignid == "2017-04_Marmion.MP.Monitoring_stereoDOVs"))
  # Column names are cleaned: Sample -> sample, Count -> count
  expect_true(all(c("sample", "family", "genus", "species", "count") %in% names(dat)))
  expect_equal(unique(dat$sample), "3 Mile-01")
  expect_equal(sum(dat$count), 3)
})

test_that("read_counts() returns an empty data frame when no files are found", {
  dat <- quietly(read_counts(empty_dir()))
  expect_equal(nrow(dat), 0)
})
