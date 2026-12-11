## load in data
morph.data <- read.csv("data/raw/IBP-MAPS-data-exploration-temporal_results.csv")

## select for only productivity, species, year, BCR, N
library(dplyr)
productivity <- morph.data %>% 
  select("BCR","Year", "CommonName", "ScientificName", "SPEC", "N_individuals", starts_with("ri")) %>%
  rename_with(~ gsub("ri", "productivity", .x, fixed = T))

write.csv(productivity, file = "data/clean/YRWAproductivity.csv", row.names = F)

# load BCR temperature mean data
BCRtemps <- read.csv("data/clean/ERA5summary.csv")

# convert to Celcius
BCRtemps <- BCRtemps %>%
  mutate(mean_temp_C = mean_temp - 273.15)

# join data
processed_data <- productivity %>%
  left_join(BCRtemps, productivity, by = c("BCR", "Year")) %>%
  na.omit() %>% # remove NA
  mutate(BCR = as.character(BCR)) %>%
  group_by(BCR) %>% #add year over year changes in temperature column
  mutate(delta_t = mean_temp - lag(mean_temp),
         delta_productivity = productivity.med - lag(productivity.med))

# save to disk
write.csv(processed_data, file = "data/clean/processed_data.csv", row.names = F)

# saving session info
capture.output(sessionInfo(), file = "docs/02-session_info.txt")
