library(tidyverse)
library(ggplot2)
library(tidyr)
library(broom)

getwd()

data <- read.csv("data/global_urban_heat_island_2015_2025.csv")

print(length(unique(data$city)))
#50 cities
print(length(unique(data$country)))
# 28 countries

# conducting a 2 stage comparison with temp anomaly and heat mortality

vars <- c("tree_canopy_pct", "ndvi_mean", "impervious_pct", "pop_density_km2")

#stage 1: variables predicting temp anomaly, standardized
data_std <- data %>%
  mutate(across(all_of(c(vars, "lst_anomaly_c")), ~ as.numeric(scale(.))))

anomaly_model <- lm(
  lst_anomaly_c ~ tree_canopy_pct + ndvi_mean + impervious_pct + pop_density_km2, data_std
)

#stage 2: clean data so that there is one row per city, standardized across cities

city_std <- data %>%
  group_by(city, country) %>%
  summarise(
    heat_mortality_per_100k = mean(heat_mortality_per_100k, na.rm = TRUE),
    across(all_of(c(vars, "lst_anomaly_c")), ~mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  #standardize all predictors for fair comparison(diff scales before)
  mutate(across(c(vars, "lst_anomaly_c"),
                ~ as.numeric(scale(.))
))

mortality_model <- lm(
  heat_mortality_per_100k ~ tree_canopy_pct + ndvi_mean + impervious_pct + pop_density_km2,
  city_std)


summary(anomaly_model)$coefficients
#impervious has the strongest driver
summary(mortality_model)$coefficients
#tree canopy has the biggest impact, marginally signifcant

#testing tree_canopy without ndvi_mean since they overlap
mortality_model_no_v <- lm(
  heat_mortality_per_100k ~ tree_canopy_pct + impervious_pct + pop_density_km2,
  city_std)
summary(mortality_model_no_v)$coefficients
#this shows a much smaller p-value which reveals the overlap
cor(city_std$tree_canopy_pct, city_std$ndvi_mean)
#cor is 0.95 so they share 90.25% variance so I will be dropping ndvi_mean

#NEW CODE WITH NDVI DROPPED

vars <- c("tree_canopy_pct", "impervious_pct", "pop_density_km2")
anomaly_model <- lm(
  lst_anomaly_c ~ tree_canopy_pct + impervious_pct + pop_density_km2, data_std
)

city_std <- data %>%
  group_by(city, country) %>%
  summarise(
    heat_mortality_per_100k = mean(heat_mortality_per_100k, na.rm = TRUE),
    across(all_of(c(vars, "lst_anomaly_c")), ~mean(.x, na.rm = TRUE)),
    .groups = "drop"
  ) %>%
  mutate(across(c(vars, "lst_anomaly_c"),
                ~ as.numeric(scale(.))
  ))

mortality_model <- lm(
  heat_mortality_per_100k ~ tree_canopy_pct + impervious_pct + pop_density_km2,
  city_std)
summary(mortality_model)
summary(anomaly_model)

#plot standardized slopes 
tidy(mortality_model, conf.int = TRUE) %>%
  filter(term != "(Intercept)") %>%
  mutate(
    label = recode(
      term, 
      tree_canopy_pct = "Tree Canopy (%)",
      pop_density_km2 = "Population Density (per km²)",
      impervious_pct  = "Impervious Surface (%)"
      ),
    label = reorder(label, abs(estimate))) %>%
  ggplot(aes(x = estimate, y = label)) +
  geom_vline(xintercept = 0, linetype = "dashed", color = "black") +
  geom_pointrange(aes(xmin = conf.low, xmax = conf.high)) +
  #adding a label to each indicator
  geom_text(aes(label = round(estimate,2)), vjust= -0.9, size = 3.5) +
  labs(
    title = "City-Level Predictors of Heat Mortality",
    subtitle = "Change in heat mortality per 100k per +1 SD across cities (95% CI)",
    x = "Standardized Effect on Heat Mortality per 100k",
    y = NULL
  ) +
  theme_minimal()

confint(mortality_model)




