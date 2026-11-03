library(sf)
library(dplyr)
library(weathercan)
library(mapview)

Canadastations <- stations() %>%
  filter(interval == "month")

# convert stations to shapefile
Canadastationssf <- st_as_sf(Canadastations, coords = c("lon", "lat"), crs = 4269)

# load BCR shapefile
BCRboundaries <- read_sf("bcr_terrestrial_shape/BCR_Terrestrial/BCR_Terrestrial_master.shp")
plot(BCRboundaries["BCR"])

# filter to BCR 4 and 14
BCRboundaries4_14 <- BCRboundaries %>%
  filter(BCR == 4 | BCR == 14)

# weather stations intersecting with BCR 4 and 14
stations <- st_intersection(Canadastationssf, BCRboundaries4_14)
mapview(BCRboundaries4_14)+
  mapview(stations) +
  mapview(Canadastationssf)

# list of stations for weathercan
stationlist <- stations$station_id

# download monthly data from weathercan between 1992 and 2017 for May to August
data <- weather_dl(station_ids = stationlist, start = "1992-01-01", "2017-12-31", interval = "month", months = 5:8)

# creating summary of each station by year
summary <- data %>%
  group_by(station_id, year, station_name, prov, lat, lon) %>%
  summarise(spring_temp = mean(mean_temp, na.rm = T))

# creating summary for each year
temp_means <- data %>%
  group_by(year, station_id, prov, lat, lon) %>%
  summarise(mean_temp = mean(mean_temp, na.rm = T),
            mean_max_temp = mean(mean_max_temp, na.rm = T),
            mean_min_temp = mean(mean_min_temp, na.rm = T))

# joining table with information about BCR to temp_means
temp_means_BCR <- temp_means %>%
  left_join(stations, temp_means, by = "station_id")

# summary of temps for BCR by year
BCRtemps <- temp_means_BCR %>%
  group_by(year, BCR) %>%
  summarise(mean_temp = mean(mean_temp, na.rm = T),
            mean_max_temp = mean(mean_max_temp, na.rm = T),
            mean_min_temp = mean(mean_min_temp, na.rm = T))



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

