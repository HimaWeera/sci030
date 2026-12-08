library(tidyverse)

# Loading manual audit CSV & master table
audit_df <- read_csv("../../data-raw/wikimedia_audit.csv", show_col_types = FALSE)
meteorite_master <- readRDS("../../data/meteorite_master.rds")

# 2. False-positive names flagged during the audit
false_positives <- c(
  "Answer", "Aurora", "California", "Dayton", "Franklin",
  "Grassland", "Hunter", "Meadow", "New York", "Park",
  "Portugal", "Saline"
)

# Filtering to verified matches
wikimedia_verified <- audit_df %>%
  filter(
    keep_match == TRUE,
    !is.na(base_name),
    !str_to_lower(base_name) %in% str_to_lower(false_positives)
  ) %>%
  distinct(base_name, .keep_all = TRUE) %>%
  select(
    base_name,
    wiki_file_title = file_title,
    thumb_url,
    image_url
  )

cat("Verified meteorite photos ready to join:", nrow(wikimedia_verified), "\n")

# Join into meteorite_master.rds
meteorite_master_updated <- meteorite_master %>%
  # Remove old image columns if re-running
  select(-any_of(c("has_image", "wiki_file_title", "thumb_url", "image_url"))) %>%
  left_join(wikimedia_verified, by = "base_name") %>%
  mutate(has_image = !is.na(thumb_url))

saveRDS(meteorite_master_updated, "data/meteorite_master.rds")