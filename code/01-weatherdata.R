library(sf)
library(dplyr)
library(weathercan)
library(mapview)
library(tidync)
library(ecmwfr)
library(tidyverse)
library(data.table)
library(terra)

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


# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")
plot(BCRboundaries["BCR"])
 
################# attempts at using sf ----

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
  
  cropped <- st_crop(ERA5sf, bounds)
  
  assign(paste0("BCR_", BCRlist[i]), cropped)
  
}

# ERA5 data intersecting with BCRs
BCRnames <- paste0("BCR_", BCRlist)

# creating shapefile for each BCR
BCR_warbler <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32)) %>%
  split(.$BCR)

# bringing each shapefile into R environment also overwriting bounding boxes cause theyre no longer needed
list2env(BCR_warbler, envir = .GlobalEnv)

for (i in BCRlist) {
  bcrname <- paste0("BCR_", i)
  sfname <- paste0(i)
  
  BCRsf <- st_intersection(get(print(bcrname)), get(print(sfname)))
  
  assign(paste0("ERA5_BCR_", i), BCRsf)
  
}

################## Using terra ----

# filter to only BCRs with yellow rumped warblers present
warblerBCRboundaries <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32))

# convert ERA5 data and BCR boundaries to SpatVector class objects for terra
ERA5BCRterra <- vect(ERA5, geom = c("longitude", "latitude"), crs = st_crs(ERA5sf)$wkt)
BCRterra <- vect(warblerBCRboundaries)

# extract values for each point
terradata <- extract(BCRterra, ERA5BCRterra)

# create id column for merging
ERA5$id.y <- 1:nrow(ERA5)

# merging 
terramerged <- merge(ERA5, terradata, by = "id.y")

# filtering out points outside of warblerBCRboundaries
terradatafinal <- terramerged %>%
  filter(!is.na(BCR))

# converting to sf
terrasf <- st_as_sf(terradatafinal, coords = c("longitude", "latitude"), crs = 4269)

# testing that everythings correct with subset of data
terratest5 <- terradatafinal %>%
  sample_frac(0.002) %>%
  filter(BCR == 32)

terrasftest5 <- st_as_sf(terratest5, coords = c("longitude", "latitude"), crs = 4269)

mapview(terrasftest5["t2m"]) +
  mapview(warblerBCRboundaries["BCR"])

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
