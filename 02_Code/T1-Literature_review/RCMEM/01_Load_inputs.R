
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES ####
remotes::install_github(
  "PecanProject/pecan",
  ref = "data.water",
  subdir = "modules/data.water",
  dependencies = TRUE
)

library(PEcAn.data.water)

#### LOAD DATA ####
metadata <- read_csv(
  here::here("01b_Compiled_data", "Ameriflux_metadata.csv")
)

#### IDENTIFY NEAREST GAUGE ####
with_noaa <- findNearestNoaaGauge(metadata, site_lat = "LOCATION_LAT", site_lon = "LOCATION_LONG")

#### LOAD SCENARIOS ####
scenario_output <- generateFullTidalScenario(
  station_id = unique(with_noaa$gauge_id),
  run_hindcast = T,
  run_forecast = F,
  hindcast_start = 1980,
  forecast_start = 2026,
  forecast_end = 2027,
  scenario = c("ssp126", "ssp245", "ssp370"),
  target_quantile = c(0.25, 0.5, 0.75),
  include_lt_tidal_const = T,
  datum_start_year = 1980,
  datum_end_year = 2025)

curves <- with_noaa %>%
  select(SITE_ID, gauge_id) %>%
  dplyr::left_join(scenario_output$scenario_curves, relationship = "many-to-many")

datums <- with_noaa %>%
  select(SITE_ID, gauge_id) %>%
  dplyr::left_join(scenario_output$tidal_datums_summarized, relationship = "many-to-many")

