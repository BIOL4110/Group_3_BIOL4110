# packages ----
library(sf)
library(dplyr)
library(mapview)
library(tidync)
library(ecmwfr)
library(tidyverse)
library(terra)

# downloading data ----
# SET API KEY FIRST
# create ECMWF account https://cds.climate.copernicus.eu/
# get API key in profile
# use wf_set_key()

request <- list(
  dataset_short_name = "reanalysis-era5-land-monthly-means",
  product_type = "monthly_averaged_reanalysis",
  variable = "2m_temperature",
  year = 1992:2018,
  month = c("05", "06", "07", "08"),
  time = "00:00",
  data_format = "netcdf",
  download_format = "unarchived", # "zip" or "unarchived"
  area = c(70, -165, 20, -50),
  target = "ERA5data"
)

file <- wf_request(request = request, 
                   transfer = T,
                   path = "data/raw")

# matching points to BCR ----
tidync("data/raw/ERA5data.nc")

ERA5 <- hyper_tibble("data/raw/ERA5data.nc")

# convert ERA5 to shapefile
ERA5sf <- st_as_sf(ERA5, coords = c("longitude", "latitude"), crs = 4269)

# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")
plot(BCRboundaries["BCR"])

# filter to only BCRs with yellow rumped warblers present
warblerBCRboundaries <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32))

# create SpatVector of warblerBCRboundaries
BCR_vect <- vect(warblerBCRboundaries)

# create 2 column df of longitude and latitude for extract()
ERA5xy <- ERA5 %>%
  select(longitude, latitude)

# extract values from BCR_vect matching ERA5xy
terradatadf <- extract(BCR_vect, ERA5xy)

# create id column for merging
ERA5$id.y <- 1:nrow(ERA5)

# merging ERA5 with terradatadf
terramerged <- merge(ERA5, terradatadf, by = "id.y")

# filtering out points outside of warblerBCRboundaries
terradatafinal <- terramerged %>%
  filter(!is.na(BCR))

# testing that points are correctly matched ----
# creating subset of data for performance reasons
terrasf_subset <- terradatafinal %>%
  sample_frac(0.002) %>%
  filter(BCR == 4)

# converting to sf
terrasf_subset <- st_as_sf(terrasf_subset, coords = c("longitude", "latitude"), crs = 4269)

# visualising to make sure points are matched
mapview(terrasf_subset["t2m"]) +
  mapview(warblerBCRboundaries["BCR"])

# summarising data ----
# separating year month and day from valid_time
terradatafinal <- terradatafinal %>%
  separate(valid_time, into = c("Year", "Month", "Day"), sep = "-", remove = F)

# saving to disk
write.csv(terradatafinal, file = "data/raw/processedERA5data.csv", row.names = F)

# creating summary for each year and BCR
summary <- terradatafinal %>%
  group_by(Year, BCR, BCRNAME) %>%
  summarise(mean_temp = mean(t2m, na.rm = T))

# saving summary to disk
write.csv(summary, file = "data/clean/ERA5summary.csv", row.names = F)

# saving session info
capture.output(sessionInfo(), file = "docs/01-session_info.txt")
