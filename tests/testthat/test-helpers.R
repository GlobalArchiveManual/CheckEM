test_that("has_special_characters() detects non-alphanumeric characters", {
  expect_false(has_special_characters("HelloWorld123"))
  expect_true(has_special_characters("Hello@World!"))
  expect_true(has_special_characters("EG C01"))
  expect_true(has_special_characters("EG-C01-001"))
  # Returns a single value for a vector
  expect_true(has_special_characters(c("abc", "a_b")))
  expect_false(has_special_characters(c("abc", "def")))
})

test_that("standardize_tibble() renames WoRMS-style columns", {
  dat <- tibble::tibble(
    AphiaID = c(1, 2), scientificname = factor(c("Species A", "Species B")),
    authority = c("A", "B"), status = c("accepted", "unaccepted")
  )
  out <- standardize_tibble(dat)

  expect_equal(names(out), c("aphiaid", "scientific_name", "authority", "status"))
  expect_type(out$scientific_name, "character")
  expect_equal(out$scientific_name, c("Species A", "Species B"))
})

test_that("standardize_tibble() returns NULL for an empty tibble", {
  expect_null(standardize_tibble(tibble::tibble()))
})

test_that("expand_life_history() gives one row per species and region", {
  dat <- data.frame(
    species = c("Species A", "Species B"),
    marine_region = c("NW, N, CS", "TE, SE")
  )
  out <- expand_life_history(dat)

  expect_equal(nrow(out), 5)
  expect_equal(out$species, rep(c("Species A", "Species B"), c(3, 2)))
  expect_equal(
    out$marine_region,
    c("North-west", "North", "Coral Sea", "Temperate East", "South-east")
  )
})

test_that("expand_life_history() keeps region codes it does not know", {
  dat <- data.frame(species = "Species A", marine_region = "SW, XX")
  out <- expand_life_history(dat)
  expect_equal(out$marine_region, c("South-west", "XX"))
})

test_that("create_min_max() scales maximum length and fills gaps from genus then family", {
  life_history <- data.frame(
    family = c("Labridae", "Labridae", "Labridae", "Sparidae"),
    genus = c("Coris", "Coris", "Choerodon", "Chrysophrys"),
    species = c("auricularis", "picta", "rubescens", "auratus"),
    length_max_cm = c(40, NA, 60, NA)
  )
  out <- create_min_max(life_history, minimum = 0.15, maximum = 0.85)
  out <- out[order(out$species), ]

  # Sparidae has no lengths at any level, so Chrysophrys auratus is dropped
  expect_equal(out$species, c("auricularis", "picta", "rubescens"))
  expect_equal(names(out), c("family", "genus", "species", "min_length_mm",
                             "max_length_mm", "length_max_mm"))

  # Coris picta gets the Coris genus mean (40 cm)
  expect_equal(out$length_max_mm, c(400, 400, 600))
  expect_equal(out$min_length_mm, c(60, 60, 90))
  expect_equal(out$max_length_mm, c(340, 340, 510))
})

test_that("create_min_max() falls back to the family mean when the genus has no lengths", {
  life_history <- data.frame(
    family = c("Labridae", "Labridae", "Labridae"),
    genus = c("Coris", "Choerodon", "Halichoeres"),
    species = c("auricularis", "rubescens", "brownfieldi"),
    length_max_cm = c(40, 60, NA)
  )
  out <- create_min_max(life_history, minimum = 1, maximum = 1)
  expect_equal(out$length_max_mm[out$genus == "Halichoeres"], 500)
})

test_that("create_min_max() works on the bundled Australian life history", {
  out <- create_min_max(CheckEM::australia_life_history, minimum = 0.15, maximum = 0.85)

  expect_gt(nrow(out), 0)
  expect_false(any(is.na(out$min_length_mm)))
  expect_true(all(out$min_length_mm < out$max_length_mm))
})
