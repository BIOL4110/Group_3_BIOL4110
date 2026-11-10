library(sf)
library(dplyr)
library(weathercan)
library(mapview)
library(tidync)
library(ecmwfr)
library(tidyverse)
library(data.table)

# SET API KEY FIRST
# create ECMWF account https://cds.climate.copernicus.eu/
# get API key in profile
# use wf_set_key()

request <- list(
  dataset_short_name = "reanalysis-era5-land-monthly-means",
  product_type = "monthly_averaged_reanalysis",
  variable = "2m_temperature",
  year = 1992:2018,
  month = c("04", "05", "06", "07", "08"),
  time = "00:00",
  data_format = "netcdf",
  download_format = "unarchived", # "zip" or "unarchived"
  area = c(70, -165, 20, -50),
  target = "ERA5data"
)

file <- wf_request(request = request, 
                   transfer = T,
                   path = "data/raw")

tidync("data/raw/ERA5data.nc")

ERA5 <- hyper_tibble("data/raw/ERA5data.nc")

ERA5DT <- setDT(ERA5)

ERA51x1 <- ERA5 %>%
  mutate(longitude = floor(longitude),
         latitude = floor(latitude)) %>%
  group_by(longitude, latitude, valid_time) %>%
  summarise(t2m = mean(t2m))

# convert stations to shapefile
ERA5sf <- st_as_sf(ERA5, coords = c("longitude", "latitude"), crs = 4269)
ERA5sf <- st_as_sf(ERA51x1, coords = c("longitude", "latitude"), crs = 4269)


# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")
plot(BCRboundaries["BCR"])
 

# filtering to BCRs where yellow rumped warblers are present and subsetting
# creating bounding box for each subset
BCR_warbler_bbox <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32)) %>%
  split(.$BCR) %>%
  imap(~st_bbox(.x))

# bringing each bounding box into R environment
list2env(BCR_warbler_bbox, envir = .GlobalEnv)

# converting list of bounds to matrix
bboxmtx <- list2DF(BCR_warbler_bbox)

rownames(bboxmtx) <- c("xmin", "ymin", "xmax", "ymax")

# transposing bboxmtx so that xmin, ymin, etc are columns
bboxmtx <- t(bboxmtx)

# convert to data.frame
bboxdf <- as.data.frame(bboxmtx)

# convert to data.table
ERA51x1DT <- setDT(ERA51x1)

# convert to sf
ERA51x1sf <- st_as_sf(ERA51x1, coords = c("longitude", "latitude"), crs = 4269)


BCRlist <- c(4, 5, 6, 9, 10, 14, 15, 16, 32)

for (i in 1:nrow(bboxdf)) {
  bounds <- st_bbox(c(xmin = bboxdf$xmin[i], ymin = bboxdf$ymin[i], xmax = bboxdf$xmax[i], ymax = bboxdf$ymax[i]))
  
  cropped <- st_crop(ERA51x1sf, bounds)
  
  assign(paste0("BCR_", BCRlist[i]), cropped)
  
}




# ERA5 data intersecting with BCRs
tempdata <- st_intersection(ERA5sf, BCR_warbler)
mapview(BCRboundaries4_14)+
  mapview(stations) +
  mapview(Canadastationssf)

# creating summary of each station by year
summary <- weathercan_data %>%
  group_by(station_id, year, station_name, prov, lat, lon) %>%
  summarise(spring_temp = mean(mean_temp, na.rm = T))

# creating summary for each year
temp_means <- weathercan_data %>%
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
