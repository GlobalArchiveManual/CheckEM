# These call fishbase.us, so they only run when asked for, to keep CI from
# failing when FishBase is slow or down. Set CHECKEM_NETWORK_TESTS=true to run.
skip_if_no_network_tests <- function() {
  skip_on_cran()
  skip_if_not(identical(Sys.getenv("CHECKEM_NETWORK_TESTS"), "true"),
              "Set CHECKEM_NETWORK_TESTS=true to run FishBase tests")
  skip_if_offline("www.fishbase.us")
}

test_that("find_lw() returns length-weight parameters from FishBase", {
  skip_if_no_network_tests()
  out <- find_lw("Lutjanus campechanus")

  expect_s3_class(out, "data.frame")
  expect_equal(out$species, "Lutjanus campechanus")
  expect_true(all(c("lwa_m", "lwa_sd", "lwb_m", "lwb_sd", "metric") %in% names(out)))
  expect_gt(out$lwb_m, 2)
  expect_lt(out$lwb_m, 4)
})

test_that("find_tl() returns a trophic level from FishBase", {
  skip_if_no_network_tests()
  out <- find_tl("Lutjanus campechanus")

  expect_s3_class(out, "data.frame")
  expect_equal(out$species, "Lutjanus campechanus")
  tl <- as.numeric(out$trophic_level)
  expect_gt(tl, 2)
  expect_lt(tl, 5)
})
