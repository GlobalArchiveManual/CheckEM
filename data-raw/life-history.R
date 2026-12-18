## Code to prepare australia and global life history datasets ----
library(usethis)
library(tidyverse)
library(CheckEM)
library(googlesheets4)

# THIS IS NOT UPDATED IN THE ANNOTATION SCHEMA SCRIPT 5
# australia_life_history <- readRDS("annotation-schema/output/fish/schema/australia_life-history.RDS")
# 
# usethis::use_data(australia_life_history, overwrite = TRUE)

# Manual life history corrections ----
# Family changes in CAAB (extract of 2025-07-14) not yet in the built table
# Read the table in this repo (as written by annotation-schema script 05.1),
# not the installed package, which may be an older version
load("data/australia_life_history.rda")

australia_life_history <- australia_life_history %>%
  dplyr::mutate(family = dplyr::if_else(
    genus %in% "Aulohalaelurus" & species %in% "labiosus", # CAAB 37015029
    "Atelomycteridae", family))

# Meuschenia scabra had no FishBase match when the table was built (FishBase
# then used "scaber"), so it got no length-weight. FishBase now uses scabra
# (SpecCode 13139). Values below are its best ranked study by the rules in
# annotation-schema script 03 (TL, unsexed, n = 88, New South Wales),
# checked on FishBase 2026-12-18.
meuschenia_scabra <- australia_life_history$genus %in% "Meuschenia" &
  australia_life_history$species %in% "scabra"

australia_life_history <- australia_life_history %>%
  dplyr::mutate(
    fb_code = dplyr::if_else(meuschenia_scabra, "13139", fb_code),
    fb_a = dplyr::if_else(meuschenia_scabra, 0.03090, fb_a),
    fb_b = dplyr::if_else(meuschenia_scabra, 2.815, fb_b),
    fb_length_weight_measure = dplyr::if_else(meuschenia_scabra, "TL", fb_length_weight_measure),
    fb_length_weight_source = dplyr::if_else(meuschenia_scabra, "Species specific", fb_length_weight_source),
    # Max length from the CheckEM max length proposals (32 cm TL), approved
    # by Brooke 2026-12-18. The build in annotation-schema script 05.1 picks
    # this up from the form once it is re-run.
    length_max_cm = dplyr::if_else(meuschenia_scabra, 32, length_max_cm),
    length_max_type = dplyr::if_else(meuschenia_scabra, "TL", length_max_type),
    length_max_source = dplyr::if_else(meuschenia_scabra,
                                       "CheckEM max length proposal: No equations exist to convert into FL",
                                       length_max_source))

usethis::use_data(australia_life_history, overwrite = TRUE)

global_life_history <- readRDS("annotation-schema/data/tidy/global_fish.life.history.RDS")

usethis::use_data(global_life_history, overwrite = TRUE)


# designate project-specific cache
options(gargle_oauth_cache = ".secrets")
googlesheets4::gs4_auth()
2

# TODO change these to github repo for Australia LH and synonyms 
# TODO change australian.common.name to common.name
# Read in sheet from googledrive ----
aus_url <- "https://docs.google.com/spreadsheets/d/1SMLvR9t8_F-gXapR2EemQMEPSw_bUbPLcXd3lJ5g5Bo/edit?usp=sharing"

# Synonyms ----
lh_aus_synonyms <- read_sheet(aus_url, sheet = "synonyms_updated") %>%
  distinct() %>%
  clean_names() %>%
  dplyr::filter(!keep %in% "No") %>%
  dplyr::select(-c(comment, keep, reason, source, last_checked, region, scale)) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Dasyatis" & species %in% "kuhlii")) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Dasyatis" & species %in% "leylandi")) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Neotrygon" & species %in% "kuhlii")) %>%
  glimpse()

names(lh_aus_synonyms)

caab_aus_synonyms <- readRDS("annotation-schema/data/staging/caab_synonyms.RDS") %>%
  dplyr::rename(family_correct = family,
                genus_correct = genus, 
                species_correct = species,
                family = synonym.family,
                genus = synonym.genus,
                species = synonym.species) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Dasyatis" & species %in% "kuhlii")) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Dasyatis" & species %in% "leylandi")) %>%
  dplyr::filter(!(family %in% "Dasyatidae" & genus %in% "Neotrygon" & species %in% "kuhlii")) %>%
  dplyr::select(family, genus, species, family_correct, genus_correct, species_correct)

# Manual synonym corrections ----
# Checked against the CAAB extract of 2025-07-14
# (annotation-schema/data/raw/caab_species_20250714.csv) in Dec 2026, when the
# live CAAB site was down. Matching is on family + genus + species, so a row is
# needed for each family a name is annotated under.
manual_aus_synonyms <- tibble::tribble(
  ~family,           ~genus,           ~species,         ~family_correct,   ~genus_correct,   ~species_correct,
  # Emended spelling of P. engelhardi (CAAB 37311115)
  "Serranidae",      "Pseudanthias",   "engelhardorum",  "Serranidae",      "Pseudanthias",   "engelhardi",
  # CAAB 37026003 is non-current and redirects to R. australiae (37026005);
  # true R. laevis is not known from Australia
  "Rhinidae",        "Rhynchobatus",   "laevis",         "Rhinidae",        "Rhynchobatus",   "australiae",
  "Rhynchobatidae",  "Rhynchobatus",   "laevis",         "Rhinidae",        "Rhynchobatus",   "australiae",
  # Parrotfishes are in Labridae (Scarinae) in CAAB 37386006
  "Scaridae",        "Calotomus",      "spinidens",      "Labridae",        "Calotomus",      "spinidens",
  # CAAB moved Aulohalaelurus to Atelomycteridae in Oct 2024 (37015029)
  "Scyliorhinidae",  "Aulohalaelurus", "labiosus",       "Atelomycteridae", "Aulohalaelurus", "labiosus"
  # Not added yet: Dasyatis kuhlii and Neotrygon kuhlii -> Neotrygon australiae.
  # Both are filtered out above on purpose, because Australian "kuhlii" is now
  # N. australiae (WA to Gulf of Carpentaria) or N. trigonoides (Qld, NSW).
)

aus_synonyms <- bind_rows(lh_aus_synonyms, caab_aus_synonyms) %>%
  # Drop the old R. laevis -> R. laevis row (R. laevis is not in the life history)
  dplyr::filter(!(genus_correct %in% "Rhynchobatus" & species_correct %in% "laevis")) %>%
  dplyr::anti_join(manual_aus_synonyms, by = c("family", "genus", "species")) %>%
  bind_rows(manual_aus_synonyms) %>%
  distinct()

test <- aus_synonyms %>%
  group_by(family, genus, species) %>%
  summarise(n = n()) %>%
  dplyr::filter(n > 1)

usethis::use_data(aus_synonyms, overwrite = TRUE)

