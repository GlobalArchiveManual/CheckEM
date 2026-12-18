#' Add in zeros for deployments not present in the count data
#'
#' Creates a row for every species in the count data in every sample with a
#' successful count, filling in a count of 0 where the species was not seen.
#' Deployment metadata is joined back on to every row.
#'
#' The output includes `scientific_name` as "Genus species" (the same format as
#' [australia_life_history] and [global_life_history]), so it can be joined to
#' life history data. Life history tables are large, so for zero-filled data it
#' is much faster to join only the columns you need, by taxonomy, e.g.
#' `dplyr::left_join(count_with_zeros, dplyr::select(australia_life_history,
#' family, genus, species, rls_thermal_niche), by = c("family", "genus", "species"))`.
#'
#' @param count_data A data frame of species counts, with columns `sample_url`,
#'   `family`, `genus`, `species` and `count`.
#'
#' @param metadata A data frame containing deployment-level metadata, with
#'   columns `sample_url`, `campaignid`, `sample` and `successful_count`.
#'
#' @return A dataframe with a row for every species in the count data, in every
#'   sample in the metadata with a successful count
#'
#' @import dplyr
#' @import tidyr
#' @export
add_zeros_count <- function(count_data, metadata) {

  # Successful counts only
  count_metadata <- metadata %>%
    dplyr::filter(successful_count == TRUE)

  sample_keys <- count_metadata %>%
    dplyr::select(sample_url, campaignid, sample)

  # Sum counts per sample and species while the data is still small
  summed <- count_data %>%
    dplyr::select(sample_url, family, genus, species, count) %>%
    dplyr::inner_join(sample_keys, by = "sample_url") %>%
    dplyr::group_by(campaignid, sample, family, genus, species) %>%
    dplyr::summarise(count = sum(as.numeric(count), na.rm = TRUE), .groups = "drop")

  samples <- dplyr::distinct(sample_keys, campaignid, sample)
  taxa <- dplyr::distinct(summed, family, genus, species)

  # Every sample x every species, 0 where not observed
  count_with_zeros <- tidyr::expand_grid(samples, taxa) %>%
    dplyr::left_join(summed, by = c("campaignid", "sample", "family", "genus", "species")) %>%
    dplyr::mutate(count = dplyr::coalesce(count, 0),
                  scientific_name = paste(genus, species, sep = " ")) %>%
    dplyr::select(campaignid, sample, scientific_name, family, genus, species, count) %>%
    dplyr::left_join(count_metadata, by = c("campaignid", "sample"))

  return(count_with_zeros)
}
