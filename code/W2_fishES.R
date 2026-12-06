#W2_fishES
#library
library(tidyverse)
library(readxl)

#Housekeeping
rm(list = ls())

#Load files, four dataset
catch1 <- read_excel(here::here("data/estuary_catch_log.xlsx"), sheet = "Lower_ross")
catch2 <- read_excel("data/estuary_catch_log.xlsx", sheet = 2)
catch3 <- read_excel("data/estuary_catch_log.xlsx", sheet = 3)
catch4 <- read_excel("data/estuary_catch_log.xlsx", sheet = 4)
#bind rows
catch_data <- bind_rows(catch1, catch2, catch3, catch4)
#clean
rm(catch1, catch2, catch3, catch4)
#check
catch_data
head(catch_data)
glimpse(catch_data)
str(catch_data)
#check what we have(four sites, four species)
catch_data |> 
  distinct(site)
catch_data |> 
  distinct(species)

#Load metadata
metadata <- read_csv("data/estuary_metadata.csv")
#Fix site name in metadata and catch_data
catch_data <- catch_data |>
  mutate(
    site = str_to_lower(str_trim(site)),
    site = str_replace_all(site, " ", "_")) |> 

  # Convert all chr to fct
  mutate(across(where(is.character), as_factor)
  )
metadata <- metadata |>
  mutate(
    site_name = str_to_lower(str_trim(site_name)),
    site_name = str_replace_all(site_name, " ", "_")) |> 
  # Convert all chr to fct
  mutate(across(where(is.character), as_factor)
  )
#Load species_dictionary
species_dict <- read_csv("data/species_dictionary.csv")
# Check
head(species_dict)
#CHeck the species name for dictionary and catchdata
catch_data |> 
  distinct(species)
species_dict |>
  distinct(common_name)
#fix species name for catchdata
catch_data <- catch_data |>
  mutate(
    species = str_to_lower(str_trim(species)),
    species = str_replace_all(species, " ", "_")
  )
#combine common name and scientific name
catch_data <- catch_data |>
  mutate(common_name = species) |>
  left_join(species_dict, by = join_by(common_name))
#combine sonde and catchdata
source(here::here("code/diw_sensor.R"))
catch_data_final <- catch_data |>
  left_join(metadata, by = join_by(site == site_name)) |>
  left_join(sensor_daily, by = join_by(site, date))
#Make no catch day be zero
catch_data_final <- 
  catch_data_final |> 
  complete(
    nesting(site, date, 
            # lat, lon, 
            zone, mean_temp, mean_salinity, mean_turbidity),
    scientific_name
  ) |>
  mutate(
    # Convert the resulting NA counts to 0
    count = coalesce(count, 0)
  )
#salinity
# table for sd and mean
sal_sum <- 
  catch_data_final |>
  group_by(zone) |>
  summarise(
    # sem_salinity = sd(mean_salinity) / sqrt(n()),
    sd_salinity = sd(mean_salinity, na.rm = TRUE),
    median_salinity = median(mean_salinity, na.rm = TRUE),
    .groups = "drop"
  )

# make a plot
sal_sum |> 
  ggplot(aes(x = zone, y = median_salinity)) +
  geom_point() +
  geom_errorbar(aes(ymin = median_salinity - sd_salinity, ymax = median_salinity + sd_salinity), width = 0.2) +
  theme_minimal() +
  labs(#title = "Median Salinity by Zone with Standard Deviation Error Bars",
    x = "Zone",
    y = "Median Salinity (ppt)")

#Turbility
turb_sum <- 
  catch_data_final |>
  group_by(zone) |>
  summarise(
    sd_turbidity = sd(mean_turbidity, na.rm = TRUE),
    median_turbidity = median(mean_turbidity, na.rm = TRUE),
    .groups = "drop"
  )

turb_sum |>
  ggplot(aes(x = zone, y = median_turbidity)) +
  geom_point() +
  geom_errorbar(aes(ymin = median_turbidity - sd_turbidity, ymax = median_turbidity + sd_turbidity), width = 0.2) +
  theme_minimal() +
  labs(#title = "Median Turbidity by Zone with Standard Deviation Error Bars",
    x = "Zone",
    y = "Median Turbidity (NTU)")

#Temperture
temp_sum <- 
catch_data_final |>
  group_by(zone) |>
  summarise(
    sd_temperature = sd(mean_temp, na.rm = TRUE),
    median_temperature = median(mean_temp, na.rm = TRUE),
    .groups = "drop"
  )

temp_sum |>
  ggplot(aes(x = zone, y = median_temperature)) +
  geom_point() +
  geom_errorbar(aes(ymin = median_temperature - sd_temperature, ymax = median_temperature + sd_temperature), width = 0.2) +
  theme_minimal() +
  labs(#title = "Median Temperature by Zone with Standard Deviation Error Bars",
    x = "Zone",
    y = "Median Temperature (°C)")

#| fig-cap: "Salinity Gradient across zones. Ross River Estuary System, Townsville, NQ, Australia May 2026."

sal_sum |> 
  ggplot(aes(x = zone, y = median_salinity)) +
  geom_point() +
  geom_errorbar(aes(ymin = median_salinity - sd_salinity, ymax = median_salinity + sd_salinity), width = 0.2) +
  theme_minimal() +
  labs(#title = "Median Salinity by Zone with Standard Deviation Error Bars",
    x = "Zone",
    y = "Median Salinity (ppt)")

fish_stats <- catch_data_final |>
  group_by(zone, scientific_name) |>
  summarise(
    mean_catch = mean(count),
    sem_catch = sd(count) / sqrt(n()),
    .groups = "drop"
  )

fish_stats |> 
  ggplot(aes(x = zone, y = mean_catch, fill = scientific_name)) +
  geom_line(group = 1) +
  # add in points from master data
  geom_point(data = catch_data_final, aes(x = zone, y = count),
             position = position_jitter(width = 0.2), alpha = 0.2, size = 1, inherit.aes = FALSE) + 
  geom_point(position = "dodge", size = 4, pch = 23) +
  # SE pretty narrow, potentially not worth plotting but let's viewer see that included
  geom_errorbar(aes(ymin = mean_catch - sem_catch, ymax = mean_catch + sem_catch), 
                position = position_dodge(0.9), width = 0.2) + 
  facet_wrap(~ scientific_name, scales = "fixed") +
  theme_minimal() +
  theme(
    strip.text = element_text(face = "italic", size = 10, colour = "grey20"), # spp names in italic
    # legend.position = "bottom"
    legend.position = "none" # legend unnecessary
  ) +
  labs(
    #title = "Predatory Fish Abundance across Estuarine Salinity Gradients", # default ggplot title appears on top
    #subtitle = "Ross River Estuary System, May 2026",
    x = "Spatial Zone",
    # scientific label for y axis of n day -1 use regex to get superscript
    y = expression("Abundance (n day"^-1*")"),
    #  y = "Daily abundance (n day^-1)"
    y = "Abundance (per day)"
  )
