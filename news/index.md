# Changelog

## CheckEM 1.0.3

- [`add_zeros_count()`](https://globalarchivemanual.github.io/CheckEM/reference/add_zeros_count.md)
  and `ga_api_all_data(include_zeros = TRUE)` now give `scientific_name`
  as “Genus species”, matching the life history tables, so
  `count_with_zeros` joins to `australia_life_history` without dropping
  the column first. The `length` output from
  [`ga_api_all_data()`](https://globalarchivemanual.github.io/CheckEM/reference/ga_api_all_data.md)
  uses the same format. Zero-filling is also about five times faster,
  and samples with no fish no longer get an extra row with an empty
  species.
- The `ga_api_*` functions now send requests to GlobalArchive’s live
  address, `https://globalarchive.org/api/data/`, instead of the
  retiring `dev.globalarchive.org` address. Update to this version to
  keep downloading data from GlobalArchive once the old address is
  switched off.
- The API address is now set in one place and can be changed with
  `options(CheckEM.ga_api_base_url = ...)`, for example to use a test
  server.
