library(ggplot2)
library(ggtext)
library(dplyr)
library(tidyverse)
library(broom)
library(stringr)
library(visreg)
library(patchwork)

# load data
data <- read.csv("data/clean/processed_data.csv")

# change BCR to character instead of numeric
data <- data %>%
  mutate(BCR = as.character(BCR))


delta_t_mdl <- lm(productivity.med ~ delta_t + BCRNAME + Year, data)
summary(delta_t_mdl)
glance(delta_t_mdl)
tidy(delta_t_mdl, conf.int = T)
plot(delta_t_mdl)

temp_mdl <- lm(productivity.med ~ mean_temp_C + BCRNAME + Year, data)
summary(temp_mdl)


delta_t_productivity_mdl <- lm(delta_productivity ~ delta_t + BCRNAME + Year, data)
summary(delta_t_productivity_mdl)


delta_t_glm <- glm(productivity.med ~ delta_t + BCRNAME + Year, family = Gamma(link = log), data)
summary(delta_t_glm)
glance(delta_t_glm)
tidy(delta_t_glm, conf.int = T)
plot(delta_t_glm)



# https://journal.r-project.org/articles/RJ-2017-046/index.html
visreg_delta_t_glm_plot <- visreg(delta_t_glm, "delta_t", by = "BCRNAME", scale = "response", overlay = T) +
  facet_wrap(~BCRNAME)
visreg_delta_t_plot <- visreg(delta_t_mdl, "delta_t", by = "BCRNAME", scale = "response", overlay = T) +
  facet_wrap(~BCRNAME)

visreg_temp_plot <- visreg(temp_mdl, "mean_temp_C", by = "BCRNAME", scale = "response", overlay = T) +
  facet_wrap(~BCRNAME) +
  theme_classic()



# delta t vs productivity facet wrap
BCR_delta_tplot <- data %>%
  ggplot(aes(delta_t, productivity.med))+
  geom_point() +
  geom_smooth(method = lm) +
  geom_vline(aes(xintercept = 0), linetype = 2) +
  facet_wrap(~BCRNAME) +
  theme_classic()

delta_tplot <- data %>%
  ggplot(aes(delta_t, productivity.med))+
  geom_point() +
  geom_smooth(method = lm) +
  geom_vline(aes(xintercept = 0), linetype = 2) +
  theme_classic()

BCR_delta_tplot + delta_tplot

p2 <- data %>%
  ggplot(aes(mean_temp_C, productivity.med)) +
  geom_point() +
  geom_smooth(method = lm)

p1 + p2

data %>%
  group_by(BCRNAME) %>%
  ggplot(aes(Year, mean_temp_C, colour = BCRNAME)) +
  geom_point() +
  geom_smooth(method = lm)

# Plotting BCR
# load BCR shapefile
BCRboundaries <- read_sf("data/raw/BCR_Terrestrial/BCR_Terrestrial_master.shp")

# filter to only BCRs with yellow rumped warblers present
warblerBCRboundaries <- BCRboundaries %>%
  filter(BCR %in% c(4, 5, 6, 9, 10, 14, 15, 16, 32))

BCRNAMElist <- unique(data$BCRNAME)

sf_use_s2(F)

BCRboundaries_map <- BCRboundaries %>%
  mutate(BCR = ifelse(BCR %in% BCRlist, as.character(BCR), NA),
         BCRNAME = ifelse(BCRNAME %in% BCRNAMElist, BCRNAME, NA)) %>%
  group_by(BCRNAME) %>%
  summarise() %>%
  st_crop(xmin = -180, xmax = 80, ymin = 0, ymax = 90)


BCRboundaries_map %>% 
  ggplot(aes(fill = BCRNAME)) +
  scale_fill_discrete(name = "BCR Name", labels = c(str_to_title(BCRNAMElist), "Other")) +
  geom_sf() +
  theme(legend.key.size = unit(0.6, "cm"),
        legend.text = element_text(size = 8),
        legend.direction = "horizontal",
        legend.position = "bottom") +
  guides(fill = guide_legend(nrow = 3))

ggsave(filename = "BCRmap.jpg", path = "output/figures/", width = 11, height = 8.5)
