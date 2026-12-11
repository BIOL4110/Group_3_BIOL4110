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

# other models tested
delta_t_glm1 <- glm(productivity.med ~ delta_t, family = Gamma(link = log), data)
delta_t_glm2 <- glm(productivity.med ~ delta_t + BCRNAME, family = Gamma(link = log), data)
delta_t_glm3 <- glm(productivity.med ~ delta_t + Year, family = Gamma(link = log), data)
delta_t_glm4 <- glm(productivity.med ~ delta_t + BCRNAME + Year + productivity.sd, family = Gamma(link = log), data)

# list of models
deltatmodels <- list(delta_t_glm,delta_t_glm1, delta_t_glm2, delta_t_glm3, delta_t_glm4)

# extracting model formulas for table
deltatformulas <- map(deltatmodels, formula) %>%
  as.character()

# creating AIC table for delta_t models
deltat_AIC <- AIC(delta_t_glm,delta_t_glm1, delta_t_glm2, delta_t_glm3, delta_t_glm4) %>%
  select(-df) %>%
  rownames_to_column(var = "model") %>%
  mutate(formula = deltatformulas,
         ΔAIC = AIC - min(AIC)) %>%
  relocate(formula, .after = model) %>%
  arrange(ΔAIC)

# saving
write.csv(deltat_AIC, file = "output/tables/deltat_AIC.csv", row.names = F)

# comparing model performance
deltatcompare <- compare_performance(delta_t_glm,delta_t_glm1, delta_t_glm2, delta_t_glm3, delta_t_glm4, rank = T)

# saving
write.csv(deltatcompare, file = "output/tables/deltat_comparison.csv", row.names = F)

# check assumptions
deltat_check <- plot(check_model(delta_t_glm))

# saving
ggsave(filename = "deltat_check.jpg", plot = deltat_check, path = "output/figures/", width = 11, height = 8.5, dpi = 600)

# model summary
summary(delta_t_glm)
# tidy model output
tidy(delta_t_glm, conf.int = T)

deltat_table <- tidy(delta_t_glm, conf.int = T) %>%
  select(term, estimate, p.value, conf.low, conf.high) %>%
  mutate(estimate = as.numeric(exp(estimate)),
         conf.low = as.numeric(exp(conf.low)),
         conf.high = as.numeric(exp(conf.high))) %>%
  rename("exp(β)" = estimate,
         "p-value" = p.value,
         "5% confidence interval" = conf.low,
         "95% confidence interval" = conf.high)

write.csv(deltat_table, file = "output/tables/deltat_glm_output.csv", row.names = F)

# fitting gamma glm with log link for H3 because productivity cannot be <0
mean_temp_glm <- glm(productivity.med ~ mean_temp_C + BCRNAME + Year, family = Gamma(link = log), data)

# other models tested
mean_temp_glm1 <- glm(productivity.med ~ mean_temp_C, family = Gamma(link = log), data)
mean_temp_glm2 <- glm(productivity.med ~ mean_temp_C + BCRNAME, family = Gamma(link = log), data)
mean_temp_glm3 <- glm(productivity.med ~ mean_temp_C + Year, family = Gamma(link = log), data)
mean_temp_glm4 <- glm(productivity.med ~ mean_temp_C + BCRNAME + Year + productivity.sd, family = Gamma(link = log), data)

# list of models
meantempmodels <- list(mean_temp_glm,mean_temp_glm1, mean_temp_glm2, mean_temp_glm3, mean_temp_glm4)

# extracting model formulas for table
meantempformulas <- map(meantempmodels, formula) %>%
  as.character()

# creating AIC table for mean_temp models
meantemp_AIC <- AIC(mean_temp_glm,mean_temp_glm1, mean_temp_glm2, mean_temp_glm3, mean_temp_glm4) %>%
  select(-df) %>%
  rownames_to_column(var = "model") %>%
  mutate(formula = meantempformulas,
         ΔAIC = AIC - min(AIC)) %>%
  relocate(formula, .after = model) %>%
  arrange(ΔAIC)

# saving
write.csv(meantemp_AIC, file = "output/tables/mean_temp_AIC.csv", row.names = F)

# comparing model performance
meantemp_compare <- compare_performance(mean_temp_glm,mean_temp_glm1, mean_temp_glm2, mean_temp_glm3, mean_temp_glm4, rank = T)

# saving
write.csv(meantemp_compare, file = "output/tables/mean_temp_comparison.csv", row.names = F)

# check assumptions
mean_temp_check <- plot(check_model(mean_temp_glm))

# saving
ggsave(filename = "mean_temp_check.jpg", plot = mean_temp_check, path = "output/figures/", width = 11, height = 8.5, dpi = 600)

# model summary
summary(mean_temp_glm)
tidy(mean_temp_glm, conf.int = T)

# tidy model output
mean_temp_table <- tidy(mean_temp_glm, conf.int = T) %>%
  select(term, estimate, p.value, conf.low, conf.high) %>%
  mutate(estimate = as.numeric(exp(estimate)),
         conf.low = as.numeric(exp(conf.low)),
         conf.high = as.numeric(exp(conf.high))) %>%
  rename("exp(β)" = estimate,
         "p-value" = p.value,
         "5% confidence interval" = conf.low,
         "95% confidence interval" = conf.high)

# saving
write.csv(mean_temp_table, file = "output/tables/meantemp_glm_output.csv", row.names = F)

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


# saving session info
capture.output(sessionInfo(), file = "docs/03-session_info.txt")

