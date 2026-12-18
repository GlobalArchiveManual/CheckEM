# Paths to the small example exports in tests/testthat/fixtures/.
# See fixtures/README.md for where each file came from.
fixture_dir <- function(...) testthat::test_path("fixtures", ...)

# The readers print progress messages (and read_metadata() prints a glimpse()),
# so silence both to keep test output readable.
quietly <- function(expr) {
  out <- NULL
  utils::capture.output(out <- suppressMessages(expr))
  out
}

# A fresh empty folder, for the "no files found" cases. It lives in the
# session temp folder, so R removes it when the session ends.
empty_dir <- function() {
  dir <- tempfile("checkem-empty-")
  dir.create(dir)
  dir
}
