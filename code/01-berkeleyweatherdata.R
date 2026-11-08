library(sf)
library(dplyr)
library(mapview)
library(tidync)
library(data.table)
library(tidyverse)

# load data
berkeley <- hyper_tibble("data/raw/North_America_TAVG_Gridded_1deg.nc")

# convert to data.table
berkeleyDT <- setDT(berkeley)

# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")
plot(BCRboundaries["BCR"])

# filtering to BCRs where yellow rumped warblers are present
BCR_warbler <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32))
plot(BCR_warbler["BCR"])

# create bounding box around BCRs and filter points outside
bbox <- st_bbox(BCR_warbler)
berkeleyDT <- berkeleyDT[longitude >= bbox["xmin"] & longitude <= bbox["xmax"] &
                                latitude >= bbox["ymin"] & latitude <= bbox["ymax"]]

# filter data, separate year and month
berkeley_BCR <- berkeleyDT %>%
  filter(time >= 1992 & time <= 2018) %>%
  mutate(time = as.character(time)) %>%
  separate(time, into = c("Year", "Month"), sep = 4, remove = F) %>%
  mutate(Month = as.double(Month) * 12 + 0.5) %>%
  filter(Month >= 5 & Month <= 8) %>%
  setDT()

# convert to shapefile
berkeley_BCRsf <- st_as_sf(berkeley_BCR, coords = c("longitude", "latitude"), crs = 4269)
st_make_valid(berkeley_BCRsf)
st_make_valid(BCR_warbler)
# disable planar geometry
sf_use_s2(F)
# points intersecting BCRs
tempdata <- st_intersection(berkeley_BCRsf, BCR_warbler)

# convert to DT
tempdataDT <- setDT(tempdata)

# creating summary for each year and BCR
temp_means <- tempdataDT %>%
  group_by(Year, BCR, BCRNAME) %>%
  summarise(mean_temp = mean(temperature, na.rm = T))

write.csv(temp_means, file = "data/clean/temp_means.csv", row.names = F)
