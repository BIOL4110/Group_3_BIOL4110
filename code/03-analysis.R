library(ggplot2)
library(ggtext)
library(dplyr)
library(tidyverse)
library(broom)
library(stringr)

data <- read.csv("data/clean/processed_data.csv")

data <- data %>%
  mutate(BCR = as.character(BCR))

delta_t_mdl <- lm(productivity.med ~ delta_t + BCRNAME + Year, data)
delta_t_mdl2 <- lm(productivity.med ~ delta_t * BCRNAME + Year, data)
temp_mdl <- lm(productivity.med ~ mean_temp + BCRNAME + Year, data)


AIC(delta_t_mdl2, delta_t_mdl, delta_t_productivity_mdl, temp_mdl)

delta_t_productivity_mdl <- lm(delta_productivity ~ delta_t + BCRNAME + Year, data)


summary(temp_mdl)

summary(delta_t_mdl)
tidy(delta_t_mdl)
tidy(delta_t_mdl, conf.int = T)
augment <- augment(delta_t_mdl)
glance(delta_t_mdl)
coef(delta_t_mdl)

summary(delta_t_mdl2)

summary(delta_t_productivity_mdl)



# delta t vs delta productivity facet wrap
data %>%
  ggplot(aes(delta_t, delta_productivity))+
  geom_point() +
  geom_smooth(method = lm) +
  geom_hline(aes(yintercept = 0), linetype = 2) +
  geom_vline(aes(xintercept = 0), linetype = 2) +
  facet_wrap(~BCRNAME) +
  theme_classic()

# delta t vs productivity facet wrap
data %>%
  ggplot(aes(delta_t, productivity.med))+
  geom_point() +
  geom_smooth(method = lm) +
  geom_vline(aes(xintercept = 0), linetype = 2) +
  facet_wrap(~BCRNAME) +
  theme_classic()

# delta t vs delta productivity
data %>%
  ggplot(aes(delta_t, delta_productivity))+
  geom_point() +
  geom_smooth(method = lm)

# delta t vs productivity
data %>%
  ggplot(aes(delta_t, productivity.med))+
  geom_point() +
  geom_smooth(method = lm)

data %>%
  ggplot(aes(Year, productivity.med)) +
  geom_point() +
  geom_smooth(method = lm)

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
