library(tidyverse)
library(sf)
library(rnaturalearth)

# Disable spherical S2 geometry so antimeridian edges don't throw polygon errors
sf_use_s2(FALSE)

# Loading current master dataset
meteorite_master <- readRDS("../../data/meteorite_master.rds")

# Loading WGS84 (EPSG:4326) country polygons (including "Antarctica") & marine basins
countries_sf <- ne_countries(scale = "medium", returnclass = "sf") %>%
  select(country_name = name)

marine_sf <- ne_download(
  scale       = "medium",
  type        = "geography_marine_polys",
  category    = "physical",
  returnclass = "sf"
) %>%
  select(marine_name = name)

# Spatially joining only the rows with valid WGS84 coordinates
spatial_lookup <- meteorite_master %>%
  filter(has_coords) %>%
  select(base_name, avg_long, avg_lat) %>%
  st_as_sf(coords = c("avg_long", "avg_lat"), crs = 4326) %>%
  st_join(countries_sf, left = TRUE, largest = TRUE) %>%
  st_join(marine_sf, left = TRUE, largest = TRUE) %>%
  st_drop_geometry() %>%
  mutate(
    is_ocean = is.na(country_name),
    region_name = case_when(
      !is.na(country_name) ~ country_name,              # Country name or "Antarctica"
      !is.na(marine_name)  ~ marine_name,               # Named Ocean / Sea (e.g., "Indian Ocean")
      TRUE                 ~ "Open Ocean (Unclassified)"
    )
  ) %>%
  select(base_name, is_ocean, region_name)

# Merging spatial variables back into the full master table
meteorite_master_enriched <- meteorite_master %>%
  select(-any_of(c("is_ocean", "region_name"))) %>%
  left_join(spatial_lookup, by = "base_name") %>%
  mutate(
    region_name = replace_na(region_name, "Unknown (No Coordinates)")
    # Note: is_ocean remains NA when has_coords == FALSE
  )

# Quick verification summary
meteorite_master_enriched %>%
  count(is_ocean, name = "n_locations") %>%
  print()

saveRDS(meteorite_master_enriched, "../../data/meteorite_master.rds")