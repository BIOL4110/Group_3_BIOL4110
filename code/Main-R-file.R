## load in data
morph.data <- read.csv("data/raw/MAPS_explorer_results_2026-10-20 13-19-34/IBP-MAPS-data-exploration-temporal_results.csv")
# load table with BCR names so that we can join them later
BCRnames <- read.csv("data/raw/MAPS_explorer_results_2026-10-20 13-19-34/IBP-MAPS-data-exploration-results.csv")

## select for only productivity, species, year, BCR, N
library(dplyr)
productivity <- morph.data %>% 
  select("BCR","Year", "CommonName", "ScientificName", "SPEC", "N_individuals", starts_with("ri")) %>%
  rename_with(~ gsub("ri", "productivity", .x, fixed = T))

# join data
processed_data <- productivity %>%
  filter(BCR == 4 | BCR == 14) %>%
  left_join(BCRtemps, productivity, by = c("BCR", "Year" = "year")) %>%
  na.omit() %>% # remove NA
  left_join(BCRnames[1:2], warbler, by = "BCR") %>% #add BCR names
  mutate(BCR = as.character(BCR)) %>%
  relocate(BCR_name, .after = BCR) %>%
  group_by(BCR) %>% #add year over year changes in temperature column
  mutate(delta_t = mean_temp - lag(mean_temp),
         delta_tmin = mean_min_temp - lag(mean_min_temp),
         delta_tmax = mean_max_temp - lag(mean_max_temp),
         delta_productivity = productivity.med - lag(productivity.med))

# save to disk
write.csv(processed_data, file = "data/clean/processed_data.csv", row.names = F)
