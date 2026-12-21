# =============================================================================
# Purpose: Display our lab's community partners from Project Seahorse and ManyNumbers.

# Last Update: August 24, 2026- Added three schools that agreed to display flyers 
# last week to csv file, re-ran Section B for updated map. 

# Author: Nick Mattox

# ****If you find an error, email me with section number and copy+paste entire
# error message****
# =============================================================================

# =============================================================================
# SECTION A: One-time download of map data

# This section downloads the Miami-Dade County boundary and municipality
# boundaries and saves them locally. Only run section A if it is your first time 
# on this device. 
# =============================================================================

# ------------------------------------------------------------
# A1. Load packages needed for downloading map and boundaries
#     and create folder for geographic data
# ------------------------------------------------------------
# A1.1- Load Packages
library(tidyverse)
library(sf)

# A1.2- Create directory
dir.create("Map Data", showWarnings = FALSE)

# -----------------------------------------------------------------------------
# A2. Download Miami-Dade County boundaries using GIS service. 
#     City boundaries use the Census TIGER/Line place file.
# -----------------------------------------------------------------------------
# A2.1- Download Miami Dade County boundaries
miami_dade_url <- paste0(
  "https://gisweb.miamidade.gov/", "arcgis/rest/services/",
  "EnerGov/MD_LandMgtViewer/MapServer/4/", "query?")

# A2.2- Make information readiable for R
miami_dade <- st_read(
  paste0(miami_dade_url, "where=1%3D1", "&outFields=*", "&f=geojson"),
  quiet = TRUE)

# A2.3- Save the Miami-Dade boundary locally
saveRDS( miami_dade, "Map Data/miami_dade_boundary.rds")

# A2.4- Download Florida incorporated-place boundaries and extract zip
place_url <- paste0(
  "https://www2.census.gov/geo/tiger/TIGER2025/",
  "PLACE/tl_2025_12_place.zip")

place_zip <- file.path("Map Data", "florida_places.zip")

download.file(place_url, place_zip, mode = "wb")

# A2.5- Extract the Census place shapefile, create directory, and unzip file
place_dir <- file.path( "Map Data", "florida_places")

dir.create(place_dir, showWarnings = FALSE)

unzip(place_zip, exdir = place_dir)

# A2.6- Read Florida incorporated places
fl_places <- st_read(place_dir, quiet = TRUE)

# -----------------------------------------------------------------------------
# A3. Transform the city (place) boundaries to the Miami-Dade boundary CRS. 
#     Clean up city names and save boundaries locally. The boundaries file is
#     necessary for part B. 
# -----------------------------------------------------------------------------
# A3.1- make sfc_MULTIPOLYGON of places and transformn it to Miami-Dade County CRS
fl_places <- st_transform(fl_places,
  st_crs(miami_dade))

# A3.2- Keep places that intersect Miami-Dade County
municipalities <- st_filter(fl_places, miami_dade, .predicate = st_intersects)

# A3.3- Clean up the municipality names
municipalities <- municipalities %>%
  mutate(municipality = str_remove(NAME, " city$| town$| village$"))

# A3.4- Save place (municipalities) boundaries locally
saveRDS( municipalities, "Map Data/miami_dade_municipalities.rds")

# A3.5- Optional: remove downloaded ZIP
file.remove(place_zip)

# ============================================================
# SECTION B: Create Community Partner Map
#   Reads the saved spatial data, geocodes organization
#   addresses, identifies municipalities with partners, and
#   creates the final map. Run this section whenever a new 
#   organization is added
# ============================================================

# -----------------------------------------------------------------------------
# B1. Load necessary packages and read dataset from Section A to make partners map. 
# -----------------------------------------------------------------------------
# B1.1- Load necessary packages
library(tidyverse)
library(tidygeocoder)
library(sf)
library(ggplot2)

# B1.2- Make sure to set working directory before loading .csv file
# (Session -> Set Working Directory -> To Source File Location)
organizations <- read_csv("Community Partners.csv")

# B1.3- Check the data, should have 3 columns and 37 rows (after last update)
glimpse(organizations)

# -----------------------------------------------------------------------------
# B2. Geocode community partners' addresses and double-check that all are coded
#     before converting to sf/tbl_df/tbl/data.frame  
# -----------------------------------------------------------------------------
# B2.1- Geocode community partner addresses
organizations_geo <- organizations %>%
  geocode( address = Address, method = "osm", lat = latitude, long = longitude)

# B2.2- Double check that all addresses were geocoded and print output
failed_geocodes <- organizations_geo %>%
  filter(is.na(latitude) | is.na(longitude))

print(failed_geocodes) # Tibble should be empty, double check addresses on EnrollNow
# and csv file if any locations are printed here. 

# B2.3- Convert organizations to sf
organizations_sf <- organizations_geo %>%
  filter(
    !is.na(latitude),
    !is.na(longitude)
  ) %>%
  st_as_sf(coords = c("longitude", "latitude"), crs = 4326, remove = FALSE)

# -----------------------------------------------------------------------------
# B3. Read saved map data (Section A) and check CRS for all layers. Check which
#     municipalities contain community partner(s)
# -----------------------------------------------------------------------------
# B3.1- Read rds files for Miami-Dade County and the municipality boundaries
miami_dade <- readRDS("Map Data/miami_dade_boundary.rds")

municipalities <- readRDS("Map Data/miami_dade_municipalities.rds")

# B3.2- Make sure all spatial layers use the same CRS
organizations_sf <- st_transform(organizations_sf,
  st_crs(municipalities))

miami_dade <- st_transform(miami_dade,
  st_crs(municipalities))

# B3.2 Identify municipalities containing partners
partner_intersections <- st_intersects(
  municipalities, organizations_sf)

municipalities <- municipalities %>%
  mutate(has_partner = lengths(partner_intersections) > 0,
    map_group = if_else(has_partner, municipality, "No partner in city")
  )

# B3.3- Check municipality coverage
municipality_summary <- municipalities %>%
  st_drop_geometry() %>%
  select(municipality, has_partner, map_group) %>%
  arrange(desc(has_partner), municipality)

print(municipality_summary) 
# If has_partner is TRUE, city name should be listed in municipality and 
# map_group columns. 
# If has_partner is FALSE, map_group should say No partner in city

# -----------------------------------------------------------------------------
# B4. Take data from B2-B3 to prepare and make full map
# -----------------------------------------------------------------------------
# B4.1- Create a list of partner municipalities
partner_names <- municipalities %>%
  filter(has_partner) %>%
  st_drop_geometry() %>%
  pull(municipality) %>%
  unique() %>%
  sort()

# B4.2- Create colors for partner municipalities. 
partner_colors <- hcl.colors(
  n = length(partner_names), palette = "Dynamic")

names(partner_colors) <- partner_names

# Municipalities without partners are gray.
map_colors <- c(partner_colors, "No partner in city" = "grey85")

# B4.3- Create the map
community_partner_map <- ggplot() +
  # Municipality polygons
  geom_sf(data = municipalities, aes(fill = map_group),
    color = "white", linewidth = 0.6) +
  # Organization locations
  geom_sf(data = organizations_sf, shape = 21, size = 3,
    fill = "black", color = "white", stroke = 0.8) +
  # Municipality colors
  scale_fill_manual(
    name = "Municipality", values = map_colors) +
  # Titles
  labs(
    title = "PLSD Community Partners",
    subtitle = "Miami-Dade County, Florida") +
  # Clean map
  theme_void() +
  theme(
    plot.title = element_text(
      size = 18, face = "bold"),
    plot.subtitle = element_text(
      size = 12),
    legend.title = element_text(
      size = 11, face = "bold"),
    legend.text = element_text(
      size = 9),
    legend.position = "right")


# B4.4- Display the map, use the zoom button on the plot window to properly inspect
community_partner_map

# B4.5- Save the geocoded organization data
write_csv(organizations_geo, "organizations_geocoded.csv")

# B4.5- Save the final map
ggsave(
  "community_partner_map.png",
  plot = community_partner_map,
  width = 10, height = 8, dpi = 300)