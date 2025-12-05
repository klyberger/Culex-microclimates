library(tidyverse)
library(lubridate)
library(patchwork)
library(viridis)
library(nlme)

hobos <- read_csv("all_hobos_trimmed.csv")
weather <- read_csv("all_weather.csv")
species_canopy <- read_csv("species_canopy.csv")

# Step 1: Merge Data
hobos_hourly <- hobos %>%
  mutate(
    Date_Time = as.POSIXct(Date_Time, tz = "UTC", format = "%Y-%m-%d %H:%M:%S %Z"),
    Date_Hour = floor_date(Date_Time, unit = "hour")
  ) %>%
  rename(Temperature_hobo = Temperature) %>%
  group_by(hobo_number, Site_Number, Date_Hour) %>%
  summarise(
    Temperature_hobo = mean(Temperature_hobo, na.rm = TRUE),
    .groups = "drop"
  )

weather <- weather %>%
  mutate(
    Date_Time = as.POSIXct(Date_Time, format = "%Y-%m-%dT%H:%M", tz = "UTC"),
    Date_Hour = floor_date(Date_Time, unit = "hour")
  ) %>%
  rename(Temperature_weather = Temperature)

# Merge
merged <- inner_join(hobos_hourly, weather,
                     by = c("hobo_number","Date_Hour"))
merged <- inner_join(merged, species_canopy,
                     by = c("hobo_number"))

merged <- merged %>%
  mutate(Site_index = as.numeric(str_extract(Site_Number, "\\d+"))) %>%
  arrange(Site_index, hobo_number, Date_Hour)

merged$hobo_number <- as.factor(merged$hobo_number)
merged$species <- as.factor(merged$species)

# Step 2: Statistics
# 1. Average temperatures and their difference
avg_temp_summary <- merged %>%
  group_by(hobo_number, Site_Number, species) %>%
  summarise(
    avg_temp_hobo = mean(Temperature_hobo, na.rm = TRUE),
    avg_temp_weather = mean(Temperature_weather, na.rm = TRUE),
    temp_difference = avg_temp_hobo - avg_temp_weather,
    .groups = "drop"
  )

mean(avg_temp_summary$temp_difference)
sd(avg_temp_summary$temp_difference)

# 2. Exceedance summaries for HOBO and Weather loggers (using merged data)
exceedance_summary <- merged %>%
  filter(!is.na(therm_max)) %>%
  group_by(hobo_number, Site_Number, species) %>%
  summarise(
    hobo_total_obs = sum(!is.na(Temperature_hobo)),
    hobo_exceedances = sum(Temperature_hobo > therm_max, na.rm = TRUE),
    hobo_percent_exceeding = 100 * hobo_exceedances / hobo_total_obs,
    
    weather_total_obs = sum(!is.na(Temperature_weather)),
    weather_exceedances = sum(Temperature_weather > therm_max, na.rm = TRUE),
    weather_percent_exceeding = 100 * weather_exceedances / weather_total_obs,
    .groups = "drop"
  )

# 3. Model
model <- lme (
  Temperature_hobo ~ Temperature_weather * percent_cover + species,
  random = ~1 | hobo_number,
  data = merged,
  weights = varExp(form = ~ fitted(.)))

summary(model)

#centered temp version
center_val <- median(merged$Temperature_weather, na.rm=TRUE)  
merged$T_weather_c <- merged$Temperature_weather - center_val

model_centered <- nlme::lme(Temperature_hobo ~ T_weather_c * percent_cover + species,
                            random = ~1 | hobo_number,
                            data = merged,
                            weights = varExp(form = ~ fitted(.)))
summary(model_centered)
# plot(fitted(model), resid(model))
# qqnorm(resid(model))
# qqline(resid(model))

# set species in newdat to the reference level:
species_levels <- levels(merged$species)
ref_species <- species_levels[1]  

# construct newdata: sequence of macro temps and a few cover levels
temp_range <- seq(min(merged$Temperature_weather, na.rm=TRUE),
                  max(merged$Temperature_weather, na.rm=TRUE),
                  length.out = 120)

newdat <- expand.grid(
  Temperature_weather = temp_range,
  percent_cover = c(0, 1),     # open, mid, full cover
  species = factor(ref_species, levels = species_levels)
)

# population-level predictions (level = 0 -> fixed effects only)
# predict.lme uses the 'level' argument, not re.form
newdat$pred <- predict(model, newdata = newdat, level = 0)


# Step 3: Visualizations
# Line Graph
hobo_list <- unique(merged$hobo_number)
plot_list <- list()

for (hobo_id in hobo_list[1:3]) {
  data_subset <- merged %>% filter(hobo_number == hobo_id)
  
  therm_max <- data_subset$therm_max[1]
  
  p <- ggplot(data_subset, aes(x = Date_Hour)) +
    geom_line(aes(y = Temperature_hobo, color = "HOBO"), size = 1, alpha = 1) +
    geom_line(aes(y = Temperature_weather, color = "Weather Station"), size = 1, alpha = 1) +
    geom_hline(yintercept = therm_max, linetype = "dashed", color = "black") +
    scale_color_manual(
      name = "Source",
      values = c("HOBO" = "#2166AC", "Weather Station" = "#B2182B"),
      labels = c("Microclimate", "Macroclimate")
    ) +
    labs(
      x = "Date",
      y = "Temperature (°C)"
    ) +
    theme_minimal(base_size = 14) +
    theme(legend.position = "bottom")
  
  plot_list[[as.character(hobo_id)]] <- p
}

print(plot_list[[10]])
ggsave("hobo_11.png", plot_list[[10]], width = 4, height = 3, dpi = 300, bg = "white")
print(plot_list[[18]])
ggsave("hobo_19.png", plot_list[[18]], width = 4, height = 3, dpi = 300, bg = "white")
# # Combine all plots into one figure
# combined_plot <- wrap_plots(plot_list, ncol = 3)
# print(combined_plot)
#END LINE PLOT

# Canopy Scatter Plot
species_shapes <- c("Cxq" = 21, "Cxt" = 22)

scatter_plot <- ggplot(merged, aes(x = Temperature_weather, y = Temperature_hobo)) +
  geom_point(aes(shape = species, fill = percent_cover, color = percent_cover),  size = 1, alpha = 0.4) +
  scale_shape_manual(values = species_shapes,
  labels = c(
    "Cxq" = expression(italic("Cx. quinquefasciatus")),
    "Cxt" = expression(italic("Cx. tarsalis"))
  )) +
  scale_fill_viridis_c( direction = -1,name = "Canopy cover") +
  scale_color_viridis_c( direction = -1,guide = "none")+
  geom_line(data = newdat,
            aes(x = Temperature_weather,
                y = pred,
                color = percent_cover,
                group = percent_cover),
            size = 1.2) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "black", linewidth = 1) +
  labs(
    x = "Macroclimate (°C)",
    y = "Microclimate (°C)",
    shape = "Species",
    #title = "Paired HOBO logger vs Weather station temperatures\nColored by Canopy Cover"
  ) +
  theme_minimal(base_size = 14) +
  theme(legend.position = "right")
print(scatter_plot)
# END SCATTER PLOT ONE

#Barplot of mean hours exceedance per day by species and source
# Load and reshape data, dividing by 7 for per-day exceedance
dfb <- exceedance_summary %>%
  mutate(
    hobo_hours_per_day = (hobo_exceedances / 2) / 7,     # HOBO: convert to hours, then per day
    weather_hours_per_day = weather_exceedances / 7      # Weather: already hours, then per day
  ) %>%
  select(Site_Number, species, hobo_hours_per_day, weather_hours_per_day)

data_long <- dfb %>%
  pivot_longer(
    cols = c(hobo_hours_per_day, weather_hours_per_day),
    names_to = "source",
    values_to = "hours_exceed_per_day"
  ) %>%
  mutate(
    source = if_else(source == "hobo_hours_per_day", "HOBO", "Weather"),
    species_source = paste(species, source)
  )

# Summarize for barplot by species and source
summary_bar <- data_long %>%
  group_by(species, source) %>%
  summarize(
    mean_exceed = mean(hours_exceed_per_day, na.rm = TRUE),
    se_exceed = sd(hours_exceed_per_day, na.rm = TRUE) / sqrt(n()),
    .groups = "drop"
  ) %>%
  mutate(
    species_source = paste(species, source)
  )

# Barplot grouped by species/source
bar_plot <- ggplot(summary_bar, aes(x = species_source, y = mean_exceed, fill = species)) +
  geom_col(width = 0.7, color = "black", size= 0.3) +
  geom_errorbar(aes(ymin = mean_exceed - se_exceed, ymax = mean_exceed + se_exceed),
                width = 0.2, color = "black") +
  scale_fill_manual(
  values = c("Cxt" = "#6e4f61", "Cxq" = "#59637d"),
  labels = c(
    "Cxt" = expression(italic("Cx. tarsalis")),
    "Cxq" = expression(italic("Cx. quinquefasciatus"))
  )) +
  scale_x_discrete(
  labels = c(
    "Cxq HOBO"    = "Microclimate",
    "Cxq Weather" = "Macroclimate",
    "Cxt HOBO"    = "Microclimate",
    "Cxt Weather" = "Macroclimate"
  ))+
  labs(
    x = NULL,
    y = "Mean hours exceedance per day",
    #title = "Mean Daily Hours Exceedance by Species and Source",
    fill = "Species"
  ) +
  theme_bw() +
  theme(legend.position = "right")
# END BARPLOT

dfl <- dfl %>%
  mutate(
    Date_Hour = as.POSIXct(Date_Hour, tz = "UTC"),
    hour = hour(Date_Hour),
    temp_diff = Temperature_weather - Temperature_hobo
  )

summary_df <- dfl %>%
  group_by(hour) %>%
  summarise(
    mean_diff = mean(temp_diff, na.rm = TRUE),
    sd_diff = sd(temp_diff, na.rm = TRUE),
    n = sum(!is.na(temp_diff)),
    se_diff = sd_diff / sqrt(n),
    .groups = "drop"
  )

line_plot <- ggplot(summary_df, aes(x = hour, y = mean_diff)) +
  geom_ribbon(
    aes(ymin = mean_diff - se_diff, ymax = mean_diff + se_diff),
    fill = "grey70",
    alpha = 0.4
  ) +
  geom_line(color = "#8c1539", linewidth = 1) +
  geom_point(size = 2, color = "#8c1539") +
  scale_x_continuous(breaks = 0:23) +
  labs(
    x = "Hour of day",
    y = "Mean temperature difference\n(Macroclimate - Microclimate, °C)",
    #title = "Hourly temperature difference (Weather Station vs. HOBO Sensor)"
  ) +
  theme_minimal(base_size = 14)

ggsave("hobo_weather_scatter_canopy.png", scatter_plot, width = 8, height = 4, dpi = 300, bg = "white")
ggsave("bar_plot_exceedance_per_day.png", bar_plot, width = 6, height = 3, dpi = 300, bg = "white")
ggsave("weather_hobo_temp_difference_hourly.png", line_plot, width = 8, height = 4, bg = "white")

