test_that("read_points() reads EventMeasure _Points.txt files (BRUVs)", {
  dat <- quietly(read_points(fixture_dir("em_bruvs")))

  expect_equal(nrow(dat), 6)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))
  expect_equal(dat$sample, dat$opcode)
  expect_type(dat$number, "double")
  expect_type(dat$period, "character")
  expect_equal(sum(dat$number), 6)
  expect_setequal(unique(dat$family), c("Carangidae", "Nemipteridae"))
})

test_that("read_points() returns the standard columns when no files are found", {
  dat <- quietly(read_points(empty_dir()))

  expect_equal(nrow(dat), 0)
  expect_setequal(
    names(dat),
    c("campaignid", "sample", "family", "genus", "species", "number", "period")
  )
})
