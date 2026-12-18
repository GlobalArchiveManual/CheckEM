test_that("clean_names() lower-cases and replaces punctuation with underscores", {
  dat <- data.frame("NAmE1" = 1, "name-2" = 2, "nAMe.-72" = 3, check.names = FALSE)
  expect_equal(names(clean_names(dat)), c("name1", "name_2", "name_72"))
})

test_that("clean_names() handles EventMeasure-style headers", {
  dat <- data.frame(OpCode = 1, ImagePtPair = 2, " Period " = 3, check.names = FALSE)
  expect_equal(names(clean_names(dat)), c("opcode", "imageptpair", "period"))
})

test_that("clean_names() spells out percent signs", {
  dat <- data.frame("% cover" = 1, check.names = FALSE)
  expect_equal(names(clean_names(dat)), "percent_cover")
})

test_that("clean_names() keeps names unique after cleaning", {
  dat <- data.frame("a b" = 1, "a.b" = 2, "A_B" = 3, check.names = FALSE)
  expect_equal(names(clean_names(dat)), c("a_b", "a_b_1", "a_b_2"))
})

test_that("clean_names() keeps a trailing underscore from closing brackets", {
  # GUESS: the docs say trailing underscores are removed, but the code keeps
  # them (TransectMeasure's "Time (mins)" becomes "time_mins_"). This test
  # records the current behaviour; change it if the docs are what you intend.
  dat <- data.frame("Length (mm)" = 1, check.names = FALSE)
  expect_equal(names(clean_names(dat)), "length_mm_")
})

test_that("clean_names() leaves the data untouched", {
  dat <- data.frame(A = 1:3, B = letters[1:3])
  out <- clean_names(dat)
  expect_equal(out$a, 1:3)
  expect_equal(out$b, letters[1:3])
})
