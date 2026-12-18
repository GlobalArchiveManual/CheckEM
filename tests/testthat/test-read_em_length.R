test_that("read_em_length() combines EventMeasure lengths and 3D points (BRUVs)", {
  dat <- quietly(read_em_length(fixture_dir("em_bruvs")))

  # 6 rows from _Lengths.txt + 4 rows from _3DPoints.txt
  expect_equal(nrow(dat), 10)
  expect_true(all(dat$campaignid == "2024-05_Exmouth-Gulf_stereo-BRUVs"))

  # BRUVs: sample is the opcode
  expect_equal(dat$sample, dat$opcode)
  expect_setequal(unique(dat$sample), c("EG-C01-001", "EG-C01-043"))

  # Length is renamed to length_mm and numeric columns are numeric
  expect_false("length" %in% names(dat))
  for (col in c("length_mm", "number", "rms", "range", "precision",
                "x", "y", "z", "midx", "midy", "midz")) {
    expect_type(dat[[col]], "double")
  }

  lengths <- dat[!is.na(dat$length_mm), ]
  expect_equal(nrow(lengths), 6)
  expect_equal(
    sort(round(lengths$length_mm, 2)),
    c(83.64, 122.57, 156.71, 287.03, 298.08, 312.04)
  )

  # 3D points carry x/y/z but no length
  points_3d <- dat[is.na(dat$length_mm), ]
  expect_equal(nrow(points_3d), 4)
  expect_false(any(is.na(points_3d$x)))
})

test_that("read_em_length() builds sample from opcode and period for DOVs", {
  dat <- quietly(read_em_length(fixture_dir("em_dovs"), method = "DOVs"))

  expect_equal(nrow(dat), 8)
  expect_true(all(dat$campaignid == "2014-08_small-subset_stereoDOVs"))
  expect_equal(sort(unique(dat$sample)), c("Fish_MB5-1", "Fish_MB5-2"))
  expect_equal(dat$sample, paste(dat$opcode, dat$period, sep = "-"))
})

test_that("read_em_length() returns the standard columns when no files are found", {
  dat <- quietly(read_em_length(empty_dir()))

  expect_equal(nrow(dat), 0)
  expect_true(all(c("campaignid", "sample", "length_mm", "family", "genus",
                    "species", "number", "x", "y", "z") %in% names(dat)))
})
