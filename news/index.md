# Changelog

## CheckEM 1.0.3

- The `ga_api_*` functions now send requests to GlobalArchive’s live
  address, `https://globalarchive.org/api/data/`, instead of the
  retiring `dev.globalarchive.org` address. Update to this version to
  keep downloading data from GlobalArchive once the old address is
  switched off.
- The API address is now set in one place and can be changed with
  `options(CheckEM.ga_api_base_url = ...)`, for example to use a test
  server.
