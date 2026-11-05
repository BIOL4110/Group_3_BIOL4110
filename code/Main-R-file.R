## load in data, change name
morph.data <- read.csv("data/raw/MAPS_explorer_results_2026-10-20 13-19-34/IBP-MAPS-data-exploration-temporal_results.csv")

## select for only productivity, species, year, BCR, N
library(dplyr)
productivity <- morph.data %>% 
  select("BCR","Year", "CommonName", "ScientificName", "SPEC", "N_individuals", starts_with("ri")) %>%
  rename_with(~ gsub("ri", "productivity", .x, fixed = T))

# join data
processed_data <- productivity %>%
  filter(BCR == 4 | BCR == 14) %>%
  left_join(BCRtemps, productivity, by = c("BCR", "Year" = "year")) %>%
  na.omit()

# save to disk
write.csv(processed_data, file = "data/clean/processed_data.csv", row.names = F)
