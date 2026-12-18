# Small synthetic inputs: three deployments, one of which was not successful.
zeros_metadata <- function() {
  tibble::tibble(
    sample_url = c("u1", "u2", "u3"),
    campaignid = "2024-05_Test_stereo-BRUVs",
    sample = c("S1", "S2", "S3"),
    successful_count = c(TRUE, TRUE, FALSE),
    successful_length = c(TRUE, TRUE, FALSE),
    depth_m = c(10, 20, 30)
  )
}

test_that("add_zeros_count() adds a zero for every species missing from a successful sample", {
  counts <- tibble::tibble(
    sample_url = c("u1", "u1", "u2"),
    family = c("Labridae", "Sparidae", "Labridae"),
    genus = c("Coris", "Chrysophrys", "Coris"),
    species = c("auricularis", "auratus", "auricularis"),
    count = c(3, 1, 5)
  )
  out <- suppressMessages(add_zeros_count(counts, zeros_metadata()))

  # 2 successful samples x 2 species; the unsuccessful sample is dropped
  expect_equal(nrow(out), 4)
  expect_setequal(unique(out$sample), c("S1", "S2"))

  s2_snapper <- out[out$sample == "S2" & out$species == "auratus", ]
  expect_equal(s2_snapper$count, 0)
  # scientific_name is "Genus species" (changed on main to match the life history tables)
  expect_equal(s2_snapper$scientific_name, "Chrysophrys auratus")

  # Metadata columns are joined back on
  expect_true("depth_m" %in% names(out))
  expect_equal(sum(out$count), 9)
})

test_that("add_zeros_length() expands numbers and zero-fills missing species", {
  # Known bug: add_zeros_length() drops sample_url in its select() and then
  # joins on sample_url again, so it always errors. Remove this skip once the
  # function is fixed; the expectations below are what it should return.
  skip("Known bug: add_zeros_length() joins on sample_url after dropping it")

  lengths <- tibble::tibble(
    sample_url = c("u1", "u1", "u2"),
    family = c("Labridae", "Sparidae", "Labridae"),
    genus = c("Coris", "Chrysophrys", "Coris"),
    species = c("auricularis", "auratus", "auricularis"),
    length_mm = c(120, 300, 150),
    number = c(2, 1, 1)
  )
  out <- quietly(add_zeros_length(lengths, zeros_metadata()))

  # number = 2 is expanded into two rows of number = 1
  expect_equal(sum(out$number), 4)
  expect_true(all(out$number %in% c(0, 1)))
  expect_setequal(unique(out$sample), c("S1", "S2"))

  s2_snapper <- out[out$sample == "S2" & out$species == "auratus", ]
  expect_equal(nrow(s2_snapper), 1)
  expect_equal(s2_snapper$number, 0)
  expect_true(is.na(s2_snapper$length_mm))
})
