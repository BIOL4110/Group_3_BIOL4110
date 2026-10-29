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
                                     starts_with("ri"))

