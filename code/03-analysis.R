library(ggplot2)
library(ggtext)
library(dplyr)
library(tidyverse)
library(broom)
library(stringr)
library(visreg)
library(patchwork)
library(sf)

# load data
data <- read.csv("data/clean/processed_data.csv")

# Plotting BCRs ----
# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")

# filter to only BCRs with yellow rumped warblers present
warblerBCRboundaries <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32))

BCRNAMElist <- unique(data$BCRNAME)

sf_use_s2(F)

# merge unused BCRs and crop out land past 180 degrees west so the plot isnt unnecessarily wide
BCRboundaries_map <- BCRboundaries %>%
  mutate(BCR = ifelse(BCRNAME %in% BCRNAMElist, as.character(BCR), NA),
         BCRNAME = ifelse(BCRNAME %in% BCRNAMElist, BCRNAME, NA)) %>%
  group_by(BCRNAME) %>%
  summarise() %>%
  st_crop(xmin = -180, xmax = 80, ymin = 0, ymax = 90)

# plot
BCR_map <- BCRboundaries_map %>% 
  ggplot(aes(fill = BCRNAME)) +
  scale_fill_discrete(name = "BCR Name", labels = c(BCRNAMElist, "Other")) +
  geom_sf() +
  theme(legend.key.size = unit(0.6, "cm"),
        legend.text = element_text(size = 8),
        legend.direction = "horizontal",
        legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 3))

# save BCR plot
ggsave(filename = "BCRmap.jpg", plot = BCR_map, path = "output/figures/", width = 11, height = 8.5)



######## plotting data ----

# change BCR to character instead of numeric, BCRNAME to title case and appending BCR # to BCRNAME
data <- data %>%
  mutate(BCR = as.character(BCR),
         BCRNAME = paste0(str_to_title(BCRNAME), " (BCR ", BCR, ")"))

# fitting gamma glm with log link for H1 and H2 because productivity cannot be <0
delta_t_glm <- glm(productivity.med ~ delta_t + BCRNAME + Year, family = Gamma(link = log), data)
summary(delta_t_glm)

tidy(delta_t_glm, conf.int = T)

deltat_table <- tidy(delta_t_glm, conf.int = T) %>%
  select(term, estimate, p.value, conf.low, conf.high) %>%
  mutate(estimate = as.numeric(exp(estimate)),
         conf.low = as.numeric(exp(conf.low)),
         conf.high = as.numeric(exp(conf.high))) %>%
  rename(Slope = estimate,
         "p-value" = p.value,
         "5% confidence interval" = conf.low,
         "95% confidence interval" = conf.high)

write.csv(deltat_table, file = "output/tables/deltat_glm_output.csv", row.names = F)

# fitting gamma glm with log link for H3 because productivity cannot be <0
mean_temp_glm <- glm(productivity.med ~ mean_temp_C + BCRNAME + Year, family = Gamma(link = log), data)
summary(mean_temp_glm)
glance(mean_temp_glm)
tidy(mean_temp_glm, conf.int = T)

write.csv(meantemp_table, file = "output/tables/meantemp_glm_output.csv", row.names = F)

######## visreg plots
# https://journal.r-project.org/articles/RJ-2017-046/index.html
# delta_t glm plots ----
# plot of delta_t_glm output for each BCR
visreg_BCR_deltat_glm_plot <- visreg(delta_t_glm, "delta_t", by = "BCRNAME", scale = "response") +
  facet_wrap(~BCRNAME) +
  labs(x = "Year over year change in temperature (°C)", y = "Median productivity (juveniles/adult)") +
  geom_point(size = 1) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)",
       title = "B")

# save
ggsave(filename = "glm_visreg_BCR_deltat.jpg", plot = visreg_BCR_deltat_glm_plot, path = "output/figures/", width = 11, height = 8.5)

# plot of overall delta_t_glm output
visreg_deltat_glm_plot <- visreg(delta_t_glm, "delta_t", scale = "response") +
  geom_point(size = 1) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)",
       title = "A")

# save
ggsave(filename = "glm_visreg_deltat.jpg", plot = visreg_deltat_glm_plot, path = "output/figures/", width = 11, height = 8.5)

# combine previous 2 plots
glm_combined_deltat <- visreg_BCR_deltat_glm_plot + visreg_deltat_glm_plot + plot_layout(, design = "222
                                                                                                   111
                                                                                                   111")
# save
ggsave(filename = "combined_glm_deltat.jpg", plot = glm_combined_deltat, path = "output/figures/", width = 15, height = 12)

# mean_temp glm plots ----
# plot of mean_temp_glm output for each BCR
visreg_BCR_temp_glm_plot <- visreg(mean_temp_glm, "mean_temp_C", by = "BCRNAME", scale = "response") +
  facet_wrap(~BCRNAME, scales = "free_x") +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)") +
  geom_point(alpha = 0.25) +
  theme_bw()

# save
ggsave(filename = "glm_visreg_BCR_t.jpg", plot = visreg_BCR_temp_glm_plot, path = "output/figures/", width = 11, height = 8.5)

# plot of overall mean_temp_glm output
visreg_temp_glm_plot <- visreg(mean_temp_glm, "mean_temp_C", scale = "response") +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)") +
  geom_point(alpha = 0.25) +
  theme_bw()

# save
ggsave(filename = "glm_visreg_t.jpg", plot = visreg_temp_glm_plot, path = "output/figures/", width = 11, height = 8.5)


BCR_mean_temp_plot <- data %>%
  ggplot(aes(mean_temp_C, productivity.med)) +
  geom_point() +
  facet_wrap(~BCRNAME, scales = "free_x") +
  geom_smooth(method = lm)

data %>%
  group_by(BCRNAME) %>%
  ggplot(aes(Year, mean_temp_C, colour = BCRNAME)) +
  geom_point() +
  geom_smooth(method = lm)
