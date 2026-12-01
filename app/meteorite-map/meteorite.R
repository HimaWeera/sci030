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

# Ensuring all 6 composition columns exist even if a subset has 0 matches

expected_cols <- c("n_ord_chondrite", "n_carb_enstatite", "n_iron_stony", 
                   "n_achondrite", "n_other", "n_unknown")
for (col in expected_cols) {
  if (!col %in% names(class_counts_by_cluster)) {
    class_counts_by_cluster[[col]] <- 0L
  }
}















# Grouping into clusters (vertical compression but horizontal expansion..)

meteorite_clusters <- meteorites_tagged %>%
  group_by(base_name) %>%
  summarise(
    no_in_cluster   = n(),
    is_cluster      = no_in_cluster > 1,
    valid_coord_n   = sum(!is_null_coords),
    avg_lat         = mean(clean_lat, na.rm = TRUE),
    avg_long        = mean(clean_long, na.rm = TRUE),
    min_year        = suppressWarnings(min(clean_year, na.rm = TRUE)),
    max_year        = suppressWarnings(max(clean_year, na.rm = TRUE)),
    total_mass_g    = sum(`mass (g)`, na.rm = TRUE),
    avg_mass_g      = mean(`mass (g)`, na.rm = TRUE),
    
    # Top 3 recclasses inside this cluster (e.g., "L6 (412), H5 (289), L5 (190)")
    top_classes     = paste(
      names(sort(table(recclass), decreasing = TRUE))[1:min(3, n_distinct(recclass))],
      collapse = ", "
    ),
    .groups = "drop"
  ) %>%
  mutate(
    
    # Clean Inf/-Inf when all years in a group were NA
    min_year = if_else(is.infinite(min_year), NA_real_, min_year),
    max_year = if_else(is.infinite(max_year), NA_real_, max_year)
  )
















