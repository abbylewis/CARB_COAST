#### DETAILS ####
# Written by Abby Lewis
# Fall 2026

# ============================================================
# Load packages and data
# ============================================================

library(dataRetrieval)
library(tidyverse)
source(here::here("02_Code", "R", "asl_style.R"))

usgs_data <- read_csv(here::here("01b_Compiled_Data", "continuous_USGS_data.csv"))
usgs_discrete <- read_csv(here::here("01b_Compiled_Data", "discrete_USGS_data.csv"))

metadata <- read_csv(
  here::here("01b_Compiled_data", "Ameriflux_metadata.csv"),
  col_types = "c"
) %>%
  group_by(USGS_CODE) %>%
  summarize(label = paste0(
    unique(USGS_CODE), "\n",
    paste0(unique(SITE_ID), collapse = "\n")
  )) %>%
  mutate(USGS_CODE = paste0("USGS-", USGS_CODE))

# https://api.waterdata.usgs.gov/ogcapi/v0/collections/parameter-codes/items
parameters <- c(
  "00010" = "Water temp.", # ºC
  "62600" = "Water level elevation (ft)",
  "00480" = "Salinity",
  "00630" = "Nitrate plus nitrite",
  "00095" = "Sp. cond.",
  "00065" = "Gage height"
)

# ============================================================
# Plot
# ============================================================

parameter_lookup <- tibble(
  parameter_code = names(parameters),
  parameter_name = unname(parameters)
)

cont <- usgs_data %>%
  mutate(parameter_code = as.character(parameter_code)) %>%
  left_join(parameter_lookup, by = "parameter_code") %>%
  left_join(metadata, by = c("monitoring_location_id" = "USGS_CODE")) %>%
  filter(!is.na(label)) %>%
  ggplot(aes(x = time, y = value)) +
  geom_line() +
  facet_grid(
    parameter_name ~ label,
    scales = "free_y"
  ) +
  theme_asl +
  theme(axis.title.x = element_blank())

ggsave(plot = cont, here::here("03_Figures", "cont_USGS_data.png"), width = 10, height = 5)

usgs_discrete %>%
  mutate(Result_Characteristic = factor(
    Result_Characteristic,
    levels = c(
      "Inorganic nitrogen (nitrate and nitrite)",
      "Nitrate",
      "Specific conductance",
      "Temperature, water"
    ),
    labels = c("NO2+NO3", "NO3", "Sp. cond.", "Water temp.")
  )) %>%
  left_join(metadata, by = c("Location_Identifier" = "USGS_CODE")) %>%
  ggplot(aes(x = Activity_StartDate, y = Result_Measure)) +
  geom_line() +
  facet_grid(Result_Characteristic ~ label, scales = "free_y") +
  theme_asl

ggsave(here::here("03_Figures", "discrete_USGS_data.png"), width = 8, height = 5)
