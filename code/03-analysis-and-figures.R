library(ggplot2)
library(ggtext)
library(dplyr)
library(tidyverse)
library(broom)
library(stringr)
library(visreg)
library(patchwork)
library(sf)
library(easystats)
library(ggeffects)

# load data
data <- read.csv("data/clean/processed_data.csv")

######## models ----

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
tidy(mean_temp_glm, conf.int = T)

write.csv(meantemp_table, file = "output/tables/meantemp_glm_output.csv", row.names = F)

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



######## visreg plots
# https://journal.r-project.org/articles/RJ-2017-046/index.html
# model fit tests deltat ----
# plot of delta_t_glm output for each BCR partial residuals
visreg_BCR_deltat_plot <- visreg(delta_t_glm, "delta_t", by = "BCRNAME", scale = "response") +
  facet_wrap(~BCRNAME) +
  labs(x = "Year over year change in temperature (°C)", y = "Median productivity (juveniles/adult)") +
  geom_point(size = 1) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0), axis.title = element_text(size = 15)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)")

# save
ggsave(filename = "visreg_deltat_BCR.jpg", plot = visreg_BCR_deltat_plot, path = "output/figures/", width = 11, height = 8.5)

# plot of overall delta_t_glm output partial residuals
visreg_deltat_plot <- visreg(delta_t_glm, "delta_t", scale = "response") +
  geom_point(size = 1) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)")

# save
ggsave(filename = "visreg_deltat.jpg", plot = visreg_deltat_plot, path = "output/figures/", width = 11, height = 8.5)

# combine previous 2 plots
glm_combined_deltat <- visreg_BCR_deltat_plot + visreg_deltat_plot + plot_layout(, design = "222
                                                                                                   111
                                                                                                   111")
# save
ggsave(filename = "combined_visreg_deltat.jpg", plot = glm_combined_deltat, path = "output/figures/", width = 15, height = 12)

# model fit tests mean temp ----
# plot of mean_temp_glm output for each BCR
visreg_BCR_temp_plot <- visreg(mean_temp_glm, "mean_temp_C", by = "BCRNAME", scale = "response") +
  facet_wrap(~BCRNAME, scales = "free") +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)") +
  geom_point(data = data, aes(mean_temp_C, productivity.med), alpha = 0.25) +
  theme_bw()

# save
ggsave(filename = "visreg_temp_BCR.jpg", plot = visreg_BCR_temp_plot, path = "output/figures/", width = 11, height = 8.5)

# plot of overall mean_temp_glm output
visreg_temp_plot <- visreg(mean_temp_glm, "mean_temp_C", scale = "response", partial = F) +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)") +
  geom_point(size = 1) +
  theme_bw()

# save
ggsave(filename = "visreg_temp.jpg", plot = visreg_temp_plot, path = "output/figures/", width = 11, height = 8.5)


# plotting data -------
# delta_t overall
overall_deltat_prediction <- estimate_means(delta_t_glm, by = "delta_t", length = 100)

deltat_overall <- overall_deltat_prediction %>%
  ggplot(aes(delta_t, Mean)) +
  geom_ribbon(aes(ymin = CI_low, ymax = CI_high), alpha = 0.4, fill = "cyan4", colour = "cyan4") +
  geom_line() +
  geom_point(data = data, aes(delta_t, productivity.med), alpha = 0.6) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)")

# save
ggsave(filename = "deltat_overall.jpg", plot = deltat_overall, path = "output/figures/", width = 11, height = 8.5)

# delta_t by BCR
BCR_deltat_prediction <- estimate_expectation(delta_t_glm, by = c("delta_t", "BCRNAME"), length = 100)

deltat_BCR <- BCR_deltat_prediction %>%
  ggplot(aes(delta_t, Predicted)) +
  facet_wrap(~BCRNAME) +
  geom_ribbon(aes(ymin = CI_low, ymax = CI_high), alpha = 0.4, fill = "cyan4", colour = "cyan4") +
  geom_line() +
  geom_point(data = data, aes(delta_t, productivity.med), alpha = 0.6) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Year over year change in temperature (°C)",
       y = "Median productivity (juveniles/adult)")

# save
ggsave(filename = "deltat_BCR.jpg", plot = deltat_BCR, path = "output/figures/", width = 11, height = 8.5)


# mean_temp overall
overall_temp_prediction <- estimate_means(mean_temp_glm, by = "mean_temp_C", length = 100)

temp_overall <- overall_temp_prediction %>%
  ggplot(aes(mean_temp_C, Mean)) +
  geom_ribbon(aes(ymin = CI_low, ymax = CI_high), alpha = 0.4, fill = "cyan4", colour = "cyan4") +
  geom_line() +
  geom_point(data = data, aes(mean_temp_C, productivity.med), alpha = 0.6) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12)) +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)")

# save
ggsave(filename = "temp_overall.jpg", plot = temp_overall, path = "output/figures/", width = 11, height = 8.5)

# mean_temp by BCR
BCR_temp_prediction <- estimate_expectation(mean_temp_glm, by = c("mean_temp_C", "BCRNAME"), length = 100)

temp_BCR <- BCR_temp_prediction %>%
  ggplot(aes(mean_temp_C, Predicted)) +
  facet_wrap(~BCRNAME, scale = "free_x") +
  geom_ribbon(aes(ymin = CI_low, ymax = CI_high), alpha = 0.4, fill = "cyan4", colour = "cyan4") +
  geom_line() +
  geom_point(data = data, aes(mean_temp_C, productivity.med), alpha = 0.6) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12),
        strip.text = element_text(size = 10)) +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)")

ggsave(filename = "temp_BCR.jpg", plot = temp_BCR, path = "output/figures/", width = 11, height = 8.5)

# alternative
temp_BCR2 <- data %>%
  ggplot(aes(mean_temp_C, productivity.med, colour = BCRNAME)) +
  geom_point() +
  geom_smooth(method = glm, method.args = list(family = Gamma(link = log))) +
  theme_bw() +
  theme(plot.caption = element_markdown(hjust = 0),
        axis.title = element_text(size = 15), axis.text = element_text(size = 12),
        strip.text = element_text(size = 10)) +
  labs(x = "Mean May-August temperature (°C)", y = "Median yearly productivity (juveniles/adult)")

ggsave(filename = "temp_BCR2.jpg", plot = temp_BCR2, path = "output/figures/", width = 11, height = 8.5)

