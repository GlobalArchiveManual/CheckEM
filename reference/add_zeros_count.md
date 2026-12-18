# Add in zeros for deployments not present in the count data

Creates a row for every species in the count data in every sample with a
successful count, filling in a count of 0 where the species was not
seen. Deployment metadata is joined back on to every row.

## Usage

``` r
add_zeros_count(count_data, metadata)
```

## Arguments

- count_data:

  A data frame of species counts, with columns `sample_url`, `family`,
  `genus`, `species` and `count`.

- metadata:

  A data frame containing deployment-level metadata, with columns
  `sample_url`, `campaignid`, `sample` and `successful_count`.

## Value

A dataframe with a row for every species in the count data, in every
sample in the metadata with a successful count

## Details

The output includes `scientific_name` as "Genus species" (the same
format as
[australia_life_history](https://globalarchivemanual.github.io/CheckEM/reference/australia_life_history.md)
and
[global_life_history](https://globalarchivemanual.github.io/CheckEM/reference/global_life_history.md)),
so it can be joined to life history data. Life history tables are large,
so for zero-filled data it is much faster to join only the columns you
need, by taxonomy, e.g.
`dplyr::left_join(count_with_zeros, dplyr::select(australia_life_history, family, genus, species, rls_thermal_niche), by = c("family", "genus", "species"))`.
