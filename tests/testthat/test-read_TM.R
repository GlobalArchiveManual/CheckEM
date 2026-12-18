test_that("read_TM() reads TransectMeasure dot point exports by opcode", {
  dat <- read_TM(fixture_dir("tm"), sample = "opcode")

  expect_equal(nrow(dat), 3)
  expect_true("sample" %in% names(dat))
  expect_false("opcode" %in% names(dat))
  expect_equal(unique(dat$sample), "10")
  expect_equal(unique(dat$campaignid), "2023-03_SwC_stereo-BRUVs")
  expect_equal(unique(dat$level_2), "Seagrasses")
  expect_equal(unique(dat$caab_code), "63618905")
})

test_that("read_TM() reads TransectMeasure dot point exports by period", {
  dat <- read_TM(fixture_dir("tm"), sample = "period")

  expect_equal(unique(dat$sample), "1")
  expect_true("opcode" %in% names(dat))
})

test_that("read_TM() rejects an unknown sample type", {
  expect_error(read_TM(fixture_dir("tm"), sample = "transect"),
               "Sample must be one of")
})

test_that("read_TM() errors when the folder has no TransectMeasure files", {
  # Current behaviour is a dplyr rename error; a clearer message would help.
  expect_error(read_TM(empty_dir(), sample = "opcode"))
})
