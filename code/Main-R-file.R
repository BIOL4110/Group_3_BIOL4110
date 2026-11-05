## load in data, change name
morph.data <- IBP_MAPS_data_exploration_temporal_results


## select for only productivity, species, year, BCR, N
library(dplyr)
productivity <- morph.data |> select("BCR", 
                                     "Year", 
                                     "CommonName", 
                                     "ScientificName",
                                     "SPEC", 
                                     "N_individuals", 
                                     starts_with("ri")) %>%
  rename_with(~ gsub("ri", "productivity", .x, fixed = T))

processed_data <- productivity %>%
  filter(BCR == 4 | BCR == 14) %>%
  left_join(BCRtemps, productivity, by = c("BCR", "Year" = "year"))

write.csv(processed_data, file = "processed_data.csv")