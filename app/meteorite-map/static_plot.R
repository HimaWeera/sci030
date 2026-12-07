library(tidyverse)
library(sf)
library(rnaturalearth)
library(ggnewscale)

# Disable spherical S2 geometry so polygon intersections don't trip on antimeridian edges
sf_use_s2(FALSE)

# ------------------------------------------------------------------------------
# Load master data & spatially tag land vs. ocean (WGS84 / EPSG:4326)
# ------------------------------------------------------------------------------

meteorite_master <- readRDS("../../data/meteorite_master.rds")

countries_sf <- ne_countries(scale = "medium", returnclass = "sf") %>%
  select(country_name = name) # Includes "Antarctica"

marine_sf <- ne_download(
  scale       = "medium",
  type        = "geography_marine_polys",
  category    = "physical",
  returnclass = "sf"
) %>%
  select(marine_name = name)

# Converting valid coordinates to sf points & tag country / Antarctica / ocean
tagged_sf <- meteorite_master %>%
  filter(has_coords) %>%
  st_as_sf(coords = c("avg_long", "avg_lat"), crs = 4326, remove = FALSE) %>%
  st_join(countries_sf, left = TRUE, largest = TRUE) %>%
  st_join(marine_sf, left = TRUE, largest = TRUE) %>%
  mutate(
    is_ocean = is.na(country_name),
    region_name = case_when(
      !is.na(country_name) ~ country_name,
      !is.na(marine_name)  ~ marine_name,
      TRUE                 ~ "Open Ocean (Unclassified)"
    )
  )

# ------------------------------------------------------------------------------
# Project to natural Earth & build fast hex grid (Zero coastline slicing)
# ------------------------------------------------------------------------------

map_crs <- st_crs("+proj=natearth +lon_0=0 +datum=WGS84 +units=m +no_defs")

world_map  <- st_transform(countries_sf, map_crs)
points_map <- st_transform(tagged_sf, map_crs)
land_union <- st_union(world_map)

# Adding a lightweight globe outline
globe_outline <- st_bbox(
  c(xmin = -179.9, ymin = -89.9, xmax = 179.9, ymax = 89.9),
  crs = 4326
) %>%
  st_as_sfc() %>%
  st_segmentize(dfMaxLength = 5) %>% # 5 degrees per segment = ~144 points total
  st_transform(map_crs)

# Generating global 300 km hex grid
hex_grid <- st_make_grid(
  globe_outline,
  cellsize    = 300000,
  square      = FALSE,
  what        = "polygons",
  flat_topped = TRUE
) %>%
  st_sf(hex_id = seq_along(.), geometry = .)

# ------------------------------------------------------------------------------
# Sum total specimens per hex cell
# ------------------------------------------------------------------------------

pts_in_hex <- st_join(points_map, hex_grid, join = st_within) %>%
  st_drop_geometry() %>%
  filter(!is.na(hex_id), !is.na(is_ocean)) %>%
  group_by(hex_id, is_ocean) %>%
  summarise(
    n_locations = n(),
    n_entries   = sum(no_in_cluster, na.rm = TRUE),
    .groups     = "drop"
  )

# Joining counts to whole hexes
land_hex_counts <- hex_grid %>%
  inner_join(pts_in_hex %>% filter(!is_ocean), by = "hex_id")

ocean_hex_counts <- hex_grid %>%
  inner_join(pts_in_hex %>% filter(is_ocean), by = "hex_id")

# ------------------------------------------------------------------------------
# Rendering final dual palette hex map (Layered mask)
# ------------------------------------------------------------------------------

fire_palette  <- c("#671515", "#b52a0b", "#e94f13", "#ff8c1a", "#ffc247", "#fff0a6")
hydro_palette <- c("#174b78", "#176da5", "#1596c1", "#42c5df", "#a0e9f2", "#d4f7fa")

p_hex_world <- ggplot() +
  # Layer 1: Ocean meteorite hexes (drawn first so land polygon masks shore overlap)
  geom_sf(
    data      = ocean_hex_counts,
    aes(fill  = n_entries),
    color     = "#0b0c0e",
    linewidth = 0.12
  ) +
  scale_fill_gradientn(
    colours = hydro_palette,
    trans   = "log10",
    name    = "Ocean Specimens (Log10)",
    guide   = guide_colorbar(
      barwidth       = unit(5.5, "cm"),
      barheight      = unit(0.35, "cm"),
      title.position = "top"
    )
  ) +
  
  # Layer 2: Solid landmass (masks any ocean hex spillover onto land)
  geom_sf(
    data      = st_as_sf(land_union),
    fill      = "#1c1f26",
    color     = NA
  ) +
  
  ggnewscale::new_scale_fill() +
  
  # Layer 3: Land meteorite hexes (drawn on top of land)
  geom_sf(
    data      = land_hex_counts,
    aes(fill  = n_entries),
    color     = "#0b0c0e",
    linewidth = 0.12
  ) +
  scale_fill_gradientn(
    colours = fire_palette,
    trans   = "log10",
    name    = "Land Specimens (Log10)",
    guide   = guide_colorbar(
      barwidth       = unit(5.5, "cm"),
      barheight      = unit(0.35, "cm"),
      title.position = "top"
    )
  ) +
  
  # Layer 4: Coastline outline on top
  geom_sf(
    data      = st_as_sf(land_union),
    fill      = NA,
    color     = "#555961",
    linewidth = 0.25
  ) +
  
  # Layer 5: Neon green global frame
  geom_sf(
    data      = globe_outline,
    fill      = NA,
    color     = "#39ff14",
    linewidth = 0.6
  ) +
  
  coord_sf(crs = map_crs, expand = FALSE) +
  theme_void() +
  theme(
    plot.background  = element_rect(fill = "#0b0c0e", color = NA),
    panel.background = element_rect(fill = "#0b0c0e", color = NA),
    plot.margin      = margin(12, 16, 12, 16),
    plot.title       = element_text(color = "#f0f0f0", size = 15, face = "bold", margin = margin(b = 4)),
    plot.subtitle    = element_text(color = "#a0a4ab", size = 10, margin = margin(b = 12)),
    plot.caption     = element_text(color = "#6c7078", size = 8, margin = margin(t = 10)),
    legend.position  = "bottom",
    legend.box       = "horizontal",
    legend.spacing.x = unit(1.2, "cm"),
    legend.title     = element_text(color = "#d0d4dc", size = 9, face = "bold"),
    legend.text      = element_text(color = "#a0a4ab", size = 8)
  ) +
  labs(
    title    = "Global Meteorite Landings: Hex-Grid Land & Ocean Density",
    subtitle = "Total recovered specimens (including clusters) | Natural Earth equal-area projection",
    caption  = "Source: NASA Meteorite Landings / The Meteoritical Society"
  )

# Run garbage collection to free any lingering buffers
gc()
print(p_hex_world)

ggsave("../../docs/meteorite_hex_world.png", p_hex_world, width = 12, height = 6.8, dpi = 300)
