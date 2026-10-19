
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES AND PLOTTING FUNCTIONS ####

library(tidyverse)
# GGplot theme for this project
source(here::here("02_Code", "R", "asl_style.R"))
# Custom plotting function
source(here::here("02_Code", "R", "plot_ts_all_sites.R"))


#### LOAD DATA ####

# Metadata
metadata <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv"), 
                     col_types = "c") %>%
  arrange(-LOCATION_LAT)

# Calibration and validation
cal_val <- read_csv(
  here::here("01b_Compiled_data", "calibration_validation_PEPRMT_filled.csv"))

# Identify sites with NEE data
sites_with_data <- metadata$SITE_ID[
  metadata$SITE_ID %in% cal_val$SITE_ID[!is.na(cal_val$NEE_umol_m2_s)]
]

# Limit data to sites with NEE data
comb <- cal_val %>%
  mutate(SITE_ID = factor(SITE_ID,levels = sites_with_data))

metadata <- metadata %>%
  mutate(SITE_ID = factor(SITE_ID,levels = sites_with_data)) %>%
  filter(!is.na(SITE_ID))

# Identify dates with calibration/validation data
dates <- comb %>%
  filter(!is.na(NEE_umol_m2_s)) %>%
  group_by(SITE_ID) %>%
  summarize(start_date = min(Date, na.rm = TRUE), 
            end_date = max(Date, na.rm = TRUE),
            .groups = "drop")


#### PLOT FLUXES ####

gpp <- plot_ts_all_sites(comb, dates, "GPP_umol_m2_s",
  expression(Daily ~ mean ~ GPP ~ (µmol ~ m^2 ~ s^-1)))

reco <- plot_ts_all_sites(comb, dates, "RECO_umol_m2_s",
  expression(Daily ~ mean ~ R[eco] ~ (µmol ~ m^2 ~ s^-1)))

ch4 <- plot_ts_all_sites(comb, dates, "CH4_nmol_m2_s",
  expression(Daily ~ mean ~ CH[4] ~ flux ~ (nmol ~ m^2 ~ s^-1)))

all_gases <- patchwork::wrap_plots(gpp, reco, ch4)

ggsave(plot = all_gases, file = here::here("03_Figures", "all_gases.png"), 
       width = 8, height = 7)


#### PLOT AMERIFLUX DRIVERS ####

AT <- plot_ts_all_sites(comb, dates, "AirTemp_C", "Air temperature (ºC)")

SW <- plot_ts_all_sites(comb, dates, "SW_W_m2", 
                    expression(Shortwave ~ radiation ~ (W ~ m^-2)))

WTD <- plot_ts_all_sites(comb, dates, "WTD_m", "Water table depth (m)", 
                     zero_line = TRUE)

COND <- plot_ts_all_sites(comb, dates, "Conductivity_uS_cm", 
                      expression(Conductivity ~ (µS ~ cm^-1)))

driver_fig <- patchwork::wrap_plots(AT, SW, WTD, COND, nrow = 1)

ggsave(plot = driver_fig, file = here::here("03_Figures", "driver_fig.png"), 
       width = 11, height = 7)


#### PLOT USGS DRIVERS ####

comb_usgs <- comb %>%
  left_join(metadata)

gage <- plot_ts_all_sites(comb_usgs, dates, "GageHeight_ft_USGS", 
                      expression(Gage ~ height ~ (ft)), metadata = metadata, 
                      usgs_label = TRUE, usgs_backup = c("US-Dmg"))

sal <- plot_ts_all_sites(comb_usgs, dates, "Salinity_ppt_USGS", 
                     expression(Salinity ~ (ppt)), metadata = metadata, 
                     usgs_label = TRUE, 
                     usgs_backup = c("US-Dmg", "US-Tw1", "US-Tw4", "US-Tw5"))

sp_cond <- plot_ts_all_sites(comb_usgs, dates, "SpCond_uS_cm_USGS", 
                         expression(Specific ~ conductivity ~ (µS ~ cm^-1)), 
                         metadata = metadata, usgs_label = TRUE, 
                         usgs_backup = c("US-Dmg", "US-Tw1", "US-Tw4", "US-Tw5"))

no3 <- plot_ts_all_sites(comb_usgs, dates, "Nitrate_mg_L_USGS", 
                     expression(Nitrate ~ (mg ~ L^-1)), metadata = metadata, 
                     usgs_label = TRUE, point = TRUE, 
                     usgs_backup = c("US-Dmg", "US-Tw1", "US-Tw4", "US-Tw5"))

usgs_driver_fig <- patchwork::wrap_plots(
  gage, sal, sp_cond, no3, nrow = 1)

ggsave(
  plot = usgs_driver_fig,
  file = here::here("03_Figures", "USGS_driver_fig.png"),
  width = 11,
  height = 7
)
