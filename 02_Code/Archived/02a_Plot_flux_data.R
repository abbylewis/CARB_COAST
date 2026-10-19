#### DETAILS ####
# Written by Abby Lewis
# Fall 2026

#### LOAD PACKAGES ####
library(tidyverse)
source(here::here("02_Code", "R", "asl_style.R"))

#### LOAD DATA ####
metadata <- read_csv(
  here::here("01b_Compiled_data", "Ameriflux_metadata.csv"),
  col_types = "c"
) %>%
  arrange(-LOCATION_LAT)
sites <- unique(metadata$SITE_ID)

comb <- read_csv(here::here("01b_Compiled_data", "Combined_flux_data.csv")) %>%
  mutate(SITE_ID = factor(SITE_ID,
    levels = sites
  ))

base <- read_csv(here::here("01b_Compiled_data", "Ameriflux_BASE_CH4.csv")) %>%
  mutate(SITE_ID = factor(SITE_ID,
    levels = sites
  ))
fn_ch4 <- read_csv(here::here("01b_Compiled_data", "Ameriflux_FN_CH4.csv")) %>%
  mutate(SITE_ID = factor(SITE_ID,
    levels = sites
  ))

#### PLOT ####
ch4_with_error_codes <- base %>%
  mutate(FCH4_SSITC_TEST = factor(FCH4_SSITC_TEST)) %>%
  ggplot(aes(x = Date, y = FCH4, color = FCH4_SSITC_TEST)) +
  geom_point() +
  ylab(expression(CH[4] ~ flux ~ (nmol ~ m^2 ~ s^-1))) +
  facet_wrap(~SITE_ID, ncol = 2) +
  theme_asl +
  theme(axis.title.x = element_blank())

ggsave(plot = ch4_with_error_codes, file = here::here("03_Figures", "ch4_with_error_codes.png"), width = 5, height = 8)

daily_mean_base_ch4 <- base %>%
  ggplot(aes(x = Date, y = FCH4)) +
  geom_line() +
  ylab(expression(Daily ~ mean ~ CH[4] ~ flux ~ (nmol ~ m^2 ~ s^-1))) +
  theme_asl +
  facet_wrap(~SITE_ID, ncol = 2) +
  theme(axis.title.x = element_blank())

ggsave(plot = daily_mean_base_ch4, file = here::here("03_Figures", "daily_mean_base_ch4.png"), width = 5, height = 8)

comb_plot <- patchwork::wrap_plots(ch4_with_error_codes, daily_mean_base_ch4)
ggsave(plot = comb_plot, file = here::here("03_Figures", "ch4_comb.png"), width = 8, height = 8)

daily_mean_fn_ch4 <- fn_ch4 %>%
  ggplot(aes(x = Date, y = FCH4_F)) +
  geom_line() +
  ylab(expression(Daily ~ mean ~ CH[4] ~ flux ~ (nmol ~ m^2 ~ s^-1))) +
  theme_asl +
  facet_wrap(~SITE_ID, ncol = 2, drop = F) +
  theme(axis.title.x = element_blank())

ggsave(plot = daily_mean_fn_ch4, file = here::here("03_Figures", "daily_mean_fn_ch4.png"), width = 5, height = 4)

gpp <- comb %>%
  ggplot(aes(x = Date, y = GPP_DT_VUT_MEAN)) +
  geom_line() +
  ylab(expression(Daily ~ mean ~ GPP ~ (µmol ~ m^2 ~ s^-1))) +
  theme_asl +
  facet_wrap(~SITE_ID, ncol = 2, drop = F) +
  theme(axis.title.x = element_blank())

reco <- comb %>%
  ggplot(aes(x = Date, y = RECO_DT_VUT_MEAN)) +
  geom_line() +
  ylab(expression(Daily ~ mean ~ R[eco] ~ (µmol ~ m^2 ~ s^-1))) +
  theme_asl +
  facet_wrap(~SITE_ID, ncol = 2, drop = F) +
  theme(axis.title.x = element_blank())

part_co2 <- patchwork::wrap_plots(gpp, reco)
ggsave(plot = part_co2, file = here::here("03_Figures", "partitioned_co2.png"), width = 8, height = 6)

all_gases <- patchwork::wrap_plots(gpp, reco, daily_mean_fn_ch4)
ggsave(plot = all_gases, file = here::here("03_Figures", "all_gases.png"), width = 8, height = 6)

vars <- c(
  "TA_F",
  "SW_IN_F",
  "WTD",
  "VPD_F",
  "P_F",
  "PA_F",
  "WS_F",
  "COND_WATER"
)

driver_fig <- comb %>%
  select(Date, SITE_ID, all_of(vars)) %>%
  pivot_longer(
    cols = all_of(vars),
    names_to = "var_name",
    values_to = "value"
  ) %>%
  ggplot(aes(x = Date, y = value)) +
  geom_line() +
  facet_grid(var_name ~ SITE_ID, scales = "free_y", drop = F) +
  theme_asl +
  labs(
    x = "Date",
    y = NULL
  ) +
  scale_x_date(breaks = as.Date(c("2015-01-01", "2025-01-01")), date_labels = "%Y")

ggsave(plot = driver_fig, here::here("03_Figures", "driver_fig.png"), width = 10, height = 6)
