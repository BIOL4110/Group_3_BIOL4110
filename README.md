# Group_3_BIOL4110
## Repository for group 3's work
### Group Members: Emma Bennett (1214633), Simon Fernandes (1211835), Sachin Gautamadasa (1229969), Finn Gerulath (1272832), Grant Rice (1231806)

### Project Description
Our project, [Hot and Bothered](Section1-Group3-FinalReport.pdf), investigates the relationship between climate change and the reproductive productivity of Yellow-rumped Warblers across nine Bird Conservation Regions (BCRs) in North America. We specifically examine both year-over-year temperature change and mean breeding-season temperature in relation to reproductive productivity, respectively. Our fingings suggest a positive association between temperature and reproductive productivity in the studied populations.

### Data Sources: 
- Productivity data: Monitoring Avian Productivity and Survivorship (MAPS) from [The Institute for Bird Populations](https://ibp-maps-data-exploration-tool.org/app/maps).

- Citation: The Institute for Bird Populations. (2023). MAPS Data Exploration Tool: Processed MAPS data.
Version 1.0. The Institute for Bird Populations. [https://ibp-maps-data-exploration-tool.org](https://ibp-maps-data-exploration-tool.org)

- Temperature data: ERA5-Land Monthly Averaged dataset from [Copernicus Climate Change Service (C3S)](https://cds.climate.copernicus.eu/datasets/reanalysis-era5-land-monthly-means?tab=overview).

- Citation: Copernicus Climate Change Service. (2019). ERA5-Land monthly averaged data from 1950 to
present [Data set]. Copernicus Climate Change Service (C3S) Climate Data Store (CDS).
[https://doi.org/10.24381/CDS.68D2BB30](https://doi.org/10.24381/CDS.68D2BB30)

- [Link](https://zenodo.org/records/25031135?token=eyJhbGciOiJIUzUxMiJ9.eyJpZCI6IjNlN2E3NTZkLTYyMmYtNGY1NS1iZTk5LWI0ZTMyZmFmN2M5ZiIsImRhdGEiOnt9LCJyYW5kb20iOiI3NzNiNTA4ZjNmOGU0ZWViYTc3OGJhNWJmMjgyZTEwYiJ9.oy7eZOqSYjIHO-3dw0ffUIgUOVidefahBETcp6rtrpqW76OuohpHXOmWp4T3OGPyUgbdtTcqOj96_7aQOtmtPQ)
to filtered ERA5 dataset too big for github.


### Packages needed: 
- library(sf)
- library(dplyr)
- library(mapview)
- library(tidync)
- library(ecmwfr)
- library(tidyverse)
- library(terra)
- library(ggplot2)
- library(ggtext)
- library(broom)
- library(stringr)
- library(visreg)
- library(patchwork)
- library(easystats)
- library(ggeffects)


### Scripts to run, in order: 
1. [01-weatherdata.R](code/01-weatherdata.R)
2. [02-merge-data.R](code/02-merge-data.R)
3. [03-analysis_and_figures.R](code/03-analysis_and_figures.R)

