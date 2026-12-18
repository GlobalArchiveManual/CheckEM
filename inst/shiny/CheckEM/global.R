# Load shiny packages
library(shiny)
library(shinyalert)
library(shinythemes)
library(shinydashboard)
library(shinyBS)
library(shinyjs)
library(shinyWidgets)
library(DT)
# library(profvis)
library(shinycssloaders)

# Tables
library(rpivotTable)
library(data.table)

# Data manipulation
library(plyr)
library(dplyr)
library(stringr)
library(tidyr)
library(readr)
library(forcats)

# Plotting
library(ggplot2)
library(grid)
library(ggbeeswarm) # NEW 15/07/2022
library(RColorBrewer)# NEW 15/07/2022

# Maps
# library(rgdal)
# library(rgeos)
# library(raster)
library(leaflet)
library(leaflet.minicharts)
library(leafgl)
library(rnaturalearth)

# Global archive functions
library(devtools)
# devtools::install_github('UWAMEGFisheries/GlobalArchive')
# library(GlobalArchive)

# Googlesheets (for now)
library(googlesheets4)

# R markdown
library(rmarkdown)
library(markdown)
library(sf)

library(reactlog) # reactlog::reactlog_enable()


# remotes::install_github("AllanCameron/geomtextpath")
library(geomtextpath)

library(png)
library(cowplot)
library(waiter)

# library(CheckEM)
sf_use_s2(FALSE)

# Load data
source("R/assets.R")

# load("data/all_data.Rdata")
load(ensure_all_data())
# load(CheckEM:::ensure_all_data())


# Code to manually delete cached data and download again
# 
# version <- "1.0.2"
# 
# cached_file <- checkem_asset_path(
#   "data",
#   version,
#   "all_data.Rdata"
# )
# 
# unlink(cached_file, force = TRUE)
# 
# options(timeout = 1800)
# 
# load(
#   ensure_all_data(version = version)
# )

clean_names <- function(dat) {
  old_names <- names(dat)
  
  new_names <- old_names %>%
    gsub("%", "percent", .) %>% # Replace any percent sybmols with the word percent
    make.names(.) %>%
    gsub("[.]+", "_", .) %>% # Replace multiple consecutive underscores with a single underscore
    tolower(.) %>% # Convert to lower case
    gsub("_$", "", .) # Remove trailing underscore, if any
  
  setNames(dat, new_names)
}

# Length-weight helpers ----
# Average the species length-weight values (a, b and the length-length
# conversion all, bll) for each genus or family, used for taxa that have no
# species values (e.g. spp). a is averaged on the log scale. Where a group has
# values for more than one length type, FL is preferred, then TL, then others.
# n_species is how many species values went into the average.
average_lw <- function(lh, group) {
  lh %>%
    dplyr::filter(!is.na(a)) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(c(group, "length_max_type")))) %>%
    dplyr::summarise(a = 10^(mean(log10(a), na.rm = TRUE)),
                     b = mean(b, na.rm = TRUE),
                     all = mean(all, na.rm = TRUE),
                     bll = mean(bll, na.rm = TRUE),
                     n_species = dplyr::n(),
                     .groups = "drop") %>%
    dplyr::mutate(all = dplyr::if_else(is.nan(all), 0, all)) %>%
    dplyr::mutate(bll = dplyr::if_else(is.nan(bll), 1, bll)) %>%
    dplyr::mutate(rank = dplyr::case_when(length_max_type %in% "FL" ~ 1,
                                          length_max_type %in% "TL" ~ 2,
                                          TRUE ~ 3)) %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(group))) %>%
    dplyr::filter(rank == min(rank)) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::select(-rank)
}

# Give each length row an a and b. Uses the species values where the life
# history list has them, otherwise the genus average, otherwise the family
# average. Adds lw_level (Species, Genus average, Family average or Missing)
# and lw_source (where the values come from). Rows with lw_level "Missing"
# have no a and b and are left out of mass.
assign_lw <- function(length, lh) {
  
  # The global list has no length-length conversions or length-weight source
  for (col in c("all", "bll")) {
    if (!col %in% names(lh)) lh[[col]] <- NA_real_
  }
  if (!"fb_length_weight_source" %in% names(lh)) lh$fb_length_weight_source <- NA_character_
  
  lh.species <- lh %>%
    dplyr::filter(!is.na(a))
  
  genus.lw <- average_lw(lh, "genus")
  family.lw <- average_lw(lh, "family")
  
  species.ab <- lh.species %>%
    dplyr::select(-family) %>% # keep the family in the annotations
    dplyr::inner_join(length, ., by = c("genus", "species")) %>%
    dplyr::mutate(lw_level = "Species",
                  lw_source = dplyr::if_else(is.na(fb_length_weight_source),
                                             "FishBase",
                                             paste0("FishBase: ", fb_length_weight_source)))
  
  no.species.ab <- length %>%
    dplyr::anti_join(lh.species, by = c("genus", "species"))
  
  genus.ab <- no.species.ab %>%
    dplyr::inner_join(genus.lw, by = "genus") %>%
    dplyr::mutate(lw_level = "Genus average",
                  lw_source = paste0("Average of ", n_species, " species in ", genus))
  
  family.ab <- no.species.ab %>%
    dplyr::anti_join(genus.lw, by = "genus") %>%
    dplyr::left_join(family.lw, by = "family") %>%
    dplyr::mutate(lw_level = dplyr::if_else(is.na(a), "Missing", "Family average"),
                  lw_source = dplyr::if_else(is.na(a),
                                             "No species, genus or family values",
                                             paste0("Average of ", n_species, " species in ", family)))
  
  dplyr::bind_rows(species.ab, genus.ab, family.ab) %>%
    dplyr::select(-dplyr::any_of("n_species"))
}

# One row per taxon in the length data, saying where its length-weight values
# come from. Missing taxa are listed first because they are left out of mass.
lw_sources <- function(length_ab) {
  length_ab %>%
    dplyr::group_by(family, genus, species, lw_level, lw_source, a, b) %>%
    dplyr::summarise(lengths = sum(number, na.rm = TRUE), .groups = "drop") %>%
    dplyr::mutate(a = signif(a, 4), b = signif(b, 4)) %>%
    dplyr::arrange(factor(lw_level, levels = c("Missing", "Family average", "Genus average", "Species")),
                   family, genus, species) %>%
    dplyr::rename(`Length-weight from` = lw_level, Source = lw_source, `Number measured` = lengths)
}

# CAAB code helpers ----
# Put CAAB codes in one format so they can be compared: remove spaces
# (CAAB writes codes as "37 465089"), a trailing ".0" and scientific
# notation (Excel can save 37465089 as 3.7465089E+07). Blank values become NA.
normalise_caab_code <- function(x) {
  x <- gsub("[[:space:]]", "", as.character(x))
  x[x %in% c("", "NA", "NaN")] <- NA_character_

  sci <- !is.na(x) & grepl("^[0-9.]+[eE][+]?[0-9]+$", x)
  x[sci] <- format(as.numeric(x[sci]), scientific = FALSE, trim = TRUE)

  sub("\\.0+$", "", x)
}

# Annotations where the uploaded CAAB code differs from the code in the
# Australian life history list for the same family, genus and species, one row
# per sample. Rows with no uploaded code, and species without a code in the
# life history, are skipped. Names are compared as uploaded, before synonyms.
find_caab_mismatches <- function(dat, lh, code_col) {

  empty <- tibble::tibble(campaignid = character(), family = character(),
                          genus = character(), species = character(),
                          uploaded_caab_code = character(),
                          life_history_caab_code = character(),
                          number_of_annotations = integer())

  if (is.null(dat) || nrow(dat) == 0 || !code_col %in% names(dat) ||
      !"code" %in% names(lh)) {
    return(empty)
  }

  lh_codes <- lh %>%
    dplyr::distinct(family, genus, species, code) %>%
    dplyr::mutate(life_history_caab_code = normalise_caab_code(code)) %>%
    dplyr::filter(!is.na(life_history_caab_code)) %>%
    dplyr::distinct(family, genus, species, life_history_caab_code)

  dat %>%
    dplyr::mutate(family = as.character(family),
                  genus = as.character(genus),
                  species = as.character(species),
                  uploaded_caab_code = normalise_caab_code(.data[[code_col]])) %>%
    dplyr::filter(!is.na(uploaded_caab_code)) %>%
    dplyr::inner_join(lh_codes, by = c("family", "genus", "species")) %>%
    dplyr::filter(uploaded_caab_code != life_history_caab_code) %>%
    dplyr::mutate(dplyr::across(dplyr::any_of(c("sample", "opcode", "period")), as.character)) %>%
    dplyr::group_by(campaignid, dplyr::across(dplyr::any_of(c("sample", "opcode", "period"))),
                    family, genus, species, uploaded_caab_code, life_history_caab_code) %>%
    dplyr::summarise(number_of_annotations = dplyr::n(), .groups = "drop")
}

# TODO update once I have moved the LH workflow into CHECKEM
schema <- CheckEM::catami %>%
  #read_csv("inst/shiny/CheckEM/data/benthic-annotation-schema-forward-facing.csv", col_types = "c", na = "") %>%
  clean_names() %>%
  dplyr::select(-c(qualifiers)) %>% #parent_caab, 
  dplyr::mutate(scientific = dplyr::case_when(
    !is.na(genus) ~ paste(genus, species)
  ))

dbHeader <- dashboardHeader()
dbHeader$children[[2]]$children <-  tags$a(href='http://mycompanyishere.com',
                                           tags$img(src='https://www.nespmarine.edu.au/sites/default/themes/nespmarine/logo.png',height='60',width='200'))

dbHeader <- dashboardHeader(title = "CheckEM",
                            
                            ## USER GUIDE
                            tags$li(
                              a(
                                img(
                                  src = "user-guide.png",
                                  title = "Open User Guide",
                                  height = "60px"
                                ),
                                href = "https://globalarchivemanual.github.io/CheckEM/articles/manuals/CheckEM_user_guide.html",
                                target = "_blank",
                                rel = "noopener noreferrer",
                                style = "padding-top:10px; padding-bottom:10px;"
                              ),
                              class = "dropdown"
                            ),
                            
                            
                            # tags$li(a(img(src = 'user-guide.png',
                            #               title = "Download User Guide", height = "60px"),
                            #           href = "https://globalarchivemanual.github.io/CheckEM/articles/manuals/CheckEM_user_guide.html", #download = "CheckEM_user_guide.pdf",
                            #         style = "padding-top:10px; padding-bottom:10px;"),
                            # class = "dropdown"),
                            
                            tags$li(a(href = 'https://marineecology.io/',
                                      img(src = 'https://github.com/UWAMEGFisheries/UWAMEGFisheries.github.io/blob/master/images/MEG-white.png?raw=true',
                                          title = "Marine Ecology Group", height = "60px"),
                                     style = "padding-top:10px; padding-bottom:10px;"
                                     ),
                                    class = "dropdown"),
                            
                            tags$li(a(href = 'https://ardc.edu.au/',
                                      img(src = 'ardc.png',
                                          title = "ARDC", height = "60px"),
                                      style = "padding-top:10px; padding-bottom:10px;"
                                      ),
                                    class = "dropdown"),
                            
                            tags$li(a(href = 'https://www.nespmarine.edu.au/',
                                      img(src = 'https://github.com/UWAMEGFisheries/UWAMEGFisheries.github.io/blob/master/images/mac-logo-white-cropped.png?raw=true',
                                          title = "Marine and Coastal Hub", height = "60px"),
                                      style = "padding-top:10px; padding-bottom:10px;"
                                      ),
                                    class = "dropdown"))

# Theme for plotting ----
Theme1 <-    theme_bw() +
  theme( # use theme_get() to see available options
    panel.grid = element_blank(), 
    panel.border = element_blank(), 
    axis.line = element_line(colour = "black"),
    panel.grid.major = element_blank(), 
    panel.grid.minor = element_blank(), 
    legend.background = element_blank(),
    legend.key = element_blank(), # switch off the rectangle around symbols in the legend
    legend.text = element_text(size=12),
    legend.title = element_blank(),
    #legend.position = "top",
    text=element_text(size=12),
    strip.text.y = element_text(size = 12,angle = 0),
    axis.title.x = element_text(vjust = 0.3, size = 12),
    axis.title.y = element_text(vjust = 0.6, angle = 90, size = 12),
    axis.text.y = element_text(size = 12),
    axis.text.x = element_text(size = 12),
    axis.line.x = element_line(colour = "black", size = 0.5,linetype = 'solid'),
    axis.line.y = element_line(colour = "black", size = 0.5,linetype = 'solid'),
    strip.background = element_blank(),
    plot.title = element_text(color = "black", size = 12, face = "bold.italic"))

theme_collapse<-theme(      ## the commented values are from theme_grey
  panel.grid.major = element_line(colour = "white"), ## element_line(colour = "white")
  panel.grid.minor = element_line(colour = "white", size = 0.25), 
  plot.margin = grid::unit(c(0, 0, 0, 0), "in"))

# Leaflet basemap

leaflet_basemap <- function(data = NULL, l_width = NULL, l_height = NULL) {
  leaflet::leaflet(data = data, width = l_width, height = l_height) %>%
    leaflet::addProviderTiles("Esri.WorldImagery", group = "Basemap") %>%
    leaflet::addProviderTiles(
      "OpenStreetMap.Mapnik",
      group = "Basemap",
      options = leaflet::providerTileOptions(opacity = 0.35)
    ) %>%
    # leaflet.extras::addFullscreenControl(pseudoFullscreen = TRUE, position = "bottomright") %>%
    leaflet::addScaleBar(
      position = "bottomleft",
      options = leaflet::scaleBarOptions(
        imperial = FALSE,
        maxWidth = 200
      )
    ) %>%
    leaflet::addMiniMap(toggleDisplay = TRUE, minimized = TRUE)
}

# functions for summarising data on plots ----
se <- function(x) sd(x) / sqrt(length(x))
se.min <- function(x) (mean(x)) - se(x)
se.max <- function(x) (mean(x)) + se(x)

iconSet <- awesomeIconList(
  'Fished' = makeAwesomeIcon(
    icon = 'surf',
    iconColor = 'white',
    markerColor = 'blue'
  ),
  'No-take' = makeAwesomeIcon(
    icon = 'surf',
    iconColor = 'white',
    markerColor = 'green'
  ),
  'Part No-take' = makeAwesomeIcon(
    icon = 'surf',
    iconColor = 'white',
    markerColor = 'yellow'
  )
)

icon.on.land <- awesomeIconList(
  'Land' = makeAwesomeIcon(
    icon = 'surf',
    iconColor = 'white',
    markerColor = 'orange'
  )
)


