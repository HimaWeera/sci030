library(tidyverse)

# -------------------------- Helper Functions ----------------------------------

# Classifying a single recclass token

classify_token <- function(x) {
  x_clean <- str_to_lower(str_trim(x))
  case_when(
    is.na(x_clean) | x_clean == "" | str_detect(x_clean, "unknown|relict")                     ~ "unknown",
    
    str_detect(x_clean, "iron|pallasite|mesosiderite")                                         ~ "iron_stony",
    
    str_detect(x_clean, "achondrite|martian|lunar|eucrite|diogenite|howardite|ureilite|
               aubrite|acapulcoite|lodranite|winonaite|angrite|brachinite|shergottite|
               nakhlite|chassignite")                                                          ~ "achondrite",
    
    str_detect(x_clean, "^(h|l|ll|oc)[0-9/\\?\\-~\\s]") | x_clean %in% c("h", "l", "ll", "oc") ~ "ord_chondrite",
    
    str_detect(x_clean, "^(c|e|r|k)[a-z0-9/\\?\\-~\\s]") | x_clean %in% c("c", "e", "r", "k")  ~ "carb_enstatite",
    
    TRUE                                                                                       ~ "other"
  )
}

# -------------------------- Handling Data -------------------------------------

# Loading data and converting null location placeholders to NA

meteorites_raw <- read_csv("../../data/Meteorite_Landings.csv") %>%
  mutate(
    is_null_coords = (reclat == 0 & reclong == 0) | is.na(reclat) | is.na(reclong),
    clean_lat = if_else(is_null_coords, NA_real_, reclat),
    clean_long = if_else(is_null_coords, NA_real_, reclong),
    clean_year = if_else(year > 2026, NA_real_, year) # Flagging 2101 typo as NA
  )

# Stripping trailing identifiers: bracketed, letter+digits, digits

meteorites_tagged <- meteorites_raw %>%
  mutate(
    base_name = name %>%
      str_remove_all("\\s*\\([^)]*\\)") %>%                                     # (...)
      str_remove("\\s+[A-Za-z]?[0-9]{2,6}[A-Za-z]*$") %>%                       # X##### or ###, ####, #####, ######
    str_trim(),
    
    # Flagging if the name actually had a trailing sequence code stripped
    had_suffix = (base_name != str_trim(name))
  )

# Expanding recommended classes (recclass) and counting distinct composition families per cluster

class_counts_by_cluster <- meteorites_tagged %>%
  select(id, base_name, recclass) %>%
  separate_longer_delim(recclass, delim = "/") %>%
  mutate(bucket = classify_token(recclass)) %>%
  distinct(id, base_name, bucket) %>%
  count(base_name, bucket) %>%
  pivot_wider(
    names_from   = bucket,
    values_from  = n,
    values_fill  = 0,
    names_prefix = "n_"
  )

# Ensuring all 6 composition columns exist even if a subset has 0 matches (sanity check)

expected_cols <- c("n_ord_chondrite", "n_carb_enstatite", "n_iron_stony", 
                   "n_achondrite", "n_other", "n_unknown")
for (col in expected_cols) {
  if (!col %in% names(class_counts_by_cluster)) {
    class_counts_by_cluster[[col]] <- 0L
  }
}

# Building the master cluster/meteorite table

meteorite_master <- meteorites_tagged %>%
  group_by(base_name) %>%
  summarise(
    # Cluster size & structure
    no_in_cluster   = n(),
    is_cluster      = no_in_cluster > 1,
    
    # Chemical preservation status (Valid vs. Relict)
    valid_count     = sum(nametype == "Valid", na.rm = TRUE),
    relict_count    = sum(nametype == "Relict", na.rm = TRUE),
    
    # Discovery circumstance (Witnessed Fell vs. Found later)
    fell_count      = sum(fall == "Fell", na.rm = TRUE),
    found_count     = sum(fall == "Found", na.rm = TRUE),
    
    # Time-based summary (min_year used for chronological slider ordering)
    min_year        = suppressWarnings(min(clean_year, na.rm = TRUE)),
    median_year     = median(clean_year, na.rm = TRUE),
    max_year        = suppressWarnings(max(clean_year, na.rm = TRUE)),
    
    # Mass statistics (ignoring missing/0g entries for averages so NaN doesn't skew)
    valid_mass_n    = sum(!is.na(`mass (g)`) & `mass (g)` > 0),
    total_mass_g    = sum(`mass (g)`, na.rm = TRUE),
    avg_mass_g      = mean(`mass (g)`[`mass (g)` > 0], na.rm = TRUE),
    max_mass_g      = suppressWarnings(max(`mass (g)`, na.rm = TRUE)),
    
    # Spatial summary (WGS84 decimal degrees, ignoring (0,0) null placeholders)
    valid_coord_n   = sum(!is_null_coords),
    avg_lat         = mean(clean_lat, na.rm = TRUE),
    avg_long        = mean(clean_long, na.rm = TRUE),
    
    # Keep a sample of raw recclass strings for reference in the detail card
    raw_class_sample = paste(head(unique(na.omit(recclass)), 3), collapse = ", "),
    .groups          = "drop"
  ) %>%
  mutate(
    # Clean Inf / NaN edge cases
    min_year   = if_else(is.infinite(min_year), NA_real_, min_year),
    max_year   = if_else(is.infinite(max_year), NA_real_, max_year),
    avg_mass_g = if_else(is.nan(avg_mass_g), NA_real_, avg_mass_g),
    max_mass_g = if_else(is.infinite(max_mass_g), NA_real_, max_mass_g),
    avg_lat    = if_else(is.nan(avg_lat), NA_real_, avg_lat),
    avg_long   = if_else(is.nan(avg_long), NA_real_, avg_long),
    
    # Categorical filter flags for Shiny UI buttons
    majority_status = case_when(
      valid_count > relict_count ~ "Chemically Intact (Valid)",
      relict_count > valid_count ~ "Weathered (Relict)",
      TRUE                       ~ "Equal / Unknown"
    ),
    fall_category = case_when(
      fell_count > 0 & found_count == 0 ~ "Fell Only",
      found_count > 0 & fell_count == 0 ~ "Found Only",
      fell_count > 0 & found_count > 0  ~ "Mixed (Fell & Found)",
      TRUE                              ~ "Unknown"
    ),
    has_coords = valid_coord_n > 0
  ) %>%
  left_join(class_counts_by_cluster, by = "base_name") %>%
  
  # Order chronologically by earliest known year (min_year) for the slider index
  arrange(min_year, base_name) %>%
  mutate(chrono_rank = row_number())

# Saving cleaned master table for Shiny / plotting
saveRDS(meteorite_master, "../../data/meteorite_master.rds")

