
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026

#### LOAD PACKAGES ####

library(tidyverse)


#### LOAD DATA ####

flux <- read_csv(here::here("01b_Compiled_data", "Combined_flux_data.csv"))
usgs_data <- read_csv(here::here("01b_Compiled_Data", "combined_daily_USGS_data.csv"))
evi <- read_csv(here::here("01b_Compiled_Data", "EVI_timeseries.csv"))
metadata <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv"),
                     col_types = "c") %>%
  pivot_longer(c(USGS_CODE, USGS_CODE_BACKUP),
               names_to = "TYPE",
               values_to = "USGS_CODE") %>%
  mutate(TYPE = recode_values(TYPE,
                              "USGS_CODE"~"USGS_primary",
                              "USGS_CODE_BACKUP"~"USGS_secondary")) %>%
  filter(!is.na(USGS_CODE)) %>%
  mutate(USGS_CODE = paste0("USGS-", USGS_CODE)) %>%
  select(SITE_ID, USGS_CODE, TYPE)


#### DEFINE VARIABLE NAMES ####

unit_dictionary <- tibble::tribble(
  ~Variable,               ~label_figure,         ~label_df,            ~var_type,
  "NEE_VUT_REF",             "NEE",                 "NEE_umol_m2_s",      "co2",
  "GPP_DT_VUT_MEAN",         "GPP",                 "GPP_umol_m2_s",      "co2",
  "RECO_DT_VUT_MEAN",        "RECO",                "RECO_umol_m2_s",     "co2",
  "NEE_VUT_REF_JOINTUNC",    "NEE uncertainty",     "NEE_JOINTUNC",       "co2",
  "NEE_VUT_REF_DAY_JOINTUNC","NEE unc. (day)",      "NEE_DT_JOINTUNC",    "co2",
  "NEE_VUT_USTARUNC",        "NEE unc. (ustar)",    "NEE_USTARUNC",       "co2",
  "FCH4_F",                  "CH4",                 "CH4_nmol_m2_s",      "ch4",
  "FCH4_F_UNCERTAINTY",      "CH4 uncertainty",     "CH4_UNC",            "ch4",
  "TA_F",                    "TA",                  "AirTemp_C",          "af_driver",
  "SW_IN_F",                 "SW",                  "SW_W_m2",            "af_driver",
  "VPD_F",                   "VPD",                 "VPD_hPa",            "af_driver",
  "WTD",                     "WTD (AmeriFlux)",     "WTD_m",              "WT",
  "Gage height (ft)",        "Gage height (USGS)",  "GageHeight_ft_USGS", "WT",
  "WaterTemp_C",             "Water temp.",         "WaterTemp_C",        "WT",
  "COND_WATER",              "Cond. (AmeriFlux)",   "Conductivity_uS_cm", "sal",
  "Salinity (ppt)",          "Sal. (USGS)",         "Salinity_ppt_USGS",  "sal",
  "Sp. cond. (uS/cm)",       "Cond. (USGS)",        "SpCond_uS_cm_USGS",  "sal",
  "Specific conductance (uS/cm)","Cond. (USGS)",    "SpCond_uS_cm_USGS",  "sal",
  "Nitrate (mg/L)",          "Nitrate (USGS)",      "Nitrate_mg_L_USGS",  "no3",
  "EVI",                     "EVI",                 "EVI",                "evi"
)


#### FORMAT EVI ####

evi_formatted <- evi %>%
  rename(value_continuous = EVI_predicted,
         value_discrete = EVI_observed) %>%
  mutate(Variable = "EVI") %>%
  select(SITE_ID, Date, Variable, value_discrete, value_continuous) %>%
  mutate(Variable = factor(Variable,
                           levels = rev(unit_dictionary$Variable),
                           labels = rev(unit_dictionary$label_df))) %>%
  filter(!is.na(Variable))


#### FORMAT USGS DATA ####

usgs_long <- usgs_data %>%
  mutate(unit_of_measure = replace_na(unit_of_measure, "no unit reported"),
         Variable = paste0(parameter_name, " (", unit_of_measure, ")")) %>%
  select(SITE_ID, Date, Variable, value_discrete, value_continuous, USGS_CODE) %>%
  left_join(metadata) %>%
  mutate(Variable = factor(Variable,
                           levels = rev(unit_dictionary$Variable),
                           labels = rev(unit_dictionary$label_df))) %>%
  filter(!is.na(Variable))


#### COMBINE FLUX + USGS + EVI DATA ####

all_data <- flux %>%
  pivot_longer(-c(SITE_ID, Date), values_to = "value_continuous", names_to = "Variable") %>%
  mutate(Variable = factor(Variable,
                           levels = rev(unit_dictionary$Variable),
                           labels = rev(unit_dictionary$label_df))) %>%
  filter(!is.na(Variable)) %>%
  bind_rows(usgs_long) %>%
  bind_rows(evi_formatted)


#### CREATE COMPLETE SITE × DATE × VARIABLE GRID ####

complete_data <- flux %>%
  group_by(SITE_ID) %>%
  filter(!is.na(NEE_VUT_REF)) %>%
  summarize(start_date = min(Date, na.rm = TRUE),
            end_date = max(Date, na.rm = TRUE),
            .groups = "drop") %>%
  rowwise() %>%
  mutate(Date = list(seq.Date(start_date, end_date, by = "day"))) %>%
  unnest(Date) %>%
  select(SITE_ID, Date) %>%
  cross_join(all_data %>% distinct(Variable))


#### SUMMARIZE DAILY MEANS ####

means <- all_data %>%
  group_by(SITE_ID, TYPE, Date, Variable) %>%
  summarize(continuous = mean(value_continuous, na.rm = T),
            discrete = mean(value_discrete, na.rm = T),
            n_continuous = sum(!is.na(value_continuous)),
            n_discrete = sum(!is.na(value_discrete)),
            .groups = "drop")


#### DEAL WITH SITES THAT HAVE A BACKUP GAGE ####

sites_to_check <- unique(metadata$SITE_ID[metadata$TYPE == "USGS_secondary"])
usgs_vars <- unique(usgs_long$Variable)

# Overall it looks like data from the secondary gage are better for US-Dmg
means %>%
  filter(SITE_ID == "US-Dmg",
         Variable %in% usgs_vars) %>%
  ggplot(aes(x = Date, color = TYPE))+
  geom_line(aes(y = continuous))+
  geom_point(aes(y = discrete))+
  facet_wrap(~Variable, scales = "free_y")

means %>%
  filter(SITE_ID == "US-Dmg",
         Variable %in% usgs_vars) %>%
  rowwise() %>%
  mutate(value = mean(c(continuous, discrete), na.rm = T)) %>%
  select(-continuous, -discrete, -n_continuous, -n_discrete) %>%
  pivot_wider(names_from = TYPE, values_from = value) %>%
  ggplot(aes(x = USGS_primary, y = USGS_secondary))+
  geom_point()+
  facet_wrap(~Variable, scales = "free")

# TW1, 4, and 5: slightly higher water level at the primary gage, 
#  but otherwise similar
means %>%
  filter(SITE_ID == "US-Tw1",
         Variable %in% usgs_vars) %>%
  ggplot(aes(x = Date, color = TYPE))+
  geom_line(aes(y = continuous))+
  geom_point(aes(y = discrete))+
  facet_wrap(~Variable, scales = "free_y")

means %>%
  filter(SITE_ID == "US-Tw1",
         Variable %in% usgs_vars) %>%
  rowwise() %>%
  mutate(value = mean(c(continuous, discrete), na.rm = T)) %>%
  select(-continuous, -discrete, -n_continuous, -n_discrete) %>%
  pivot_wider(names_from = TYPE, values_from = value) %>%
  ggplot(aes(x = USGS_primary, y = USGS_secondary))+
  geom_abline()+
  geom_point()+
  facet_wrap(~Variable, scales = "free")

means_with_chosen_gages <- means %>%
  filter(
    is.na(TYPE) |
      # Always use the secondary gage at US-Dmg
      (SITE_ID == "US-Dmg" & TYPE == "USGS_secondary") |
      # Use primary gage for gage height at Tw, but secondary for everything else
      (grepl("US-Tw", SITE_ID) & Variable == "Gage height (ft)" & 
         TYPE == "USGS_primary") |
      (grepl("US-Tw", SITE_ID) & Variable != "Gage height (ft)" & 
         TYPE == "USGS_secondary") |
      # For the rest, use the primary
      (!grepl("Dmg|Tw", SITE_ID) & TYPE == "USGS_primary"))


#### JOIN TO COMPLETE DATE GRID ####

all_data_presence <- complete_data %>%
  left_join(means_with_chosen_gages %>% select(-TYPE), by = c("SITE_ID", "Date", "Variable")) %>%
  mutate(present_continuous = if_else(coalesce(n_continuous, 0) > 0, "present", "not present"),
         present_discrete = if_else(coalesce(n_discrete, 0) > 0, "present", "not present"))

all_data_means <- complete_data %>%
  left_join(means_with_chosen_gages, by = c("SITE_ID", "Date", "Variable")) %>%
  group_by(SITE_ID, Date, Variable) %>%
  summarize(value = mean(c(continuous, discrete), na.rm = T)) %>%
  filter(!is.na(Variable)) %>%
  pivot_wider(names_from = Variable, values_from = value) %>%
  select(SITE_ID, Date, unit_dictionary$label_df)

write_csv(all_data_means,
          here::here("01b_Compiled_data", "calibration_validation_PEPRMT.csv"))


#### GET READY TO PLOT ####

final <- all_data_presence %>%
  mutate(Variable = factor(Variable,
                           levels = rev(unit_dictionary$label_df),
                           labels = rev(unit_dictionary$label_figure)),
         Var_type = recode_values(Variable,
                                  from = rev(unit_dictionary$label_figure),
                                  to = rev(unit_dictionary$var_type)),
         Var_type = factor(Var_type, 
                           levels = unique(rev(unit_dictionary$var_type)))) %>%
  filter(!is.na(Variable)) %>%
  mutate(group = ifelse(grepl("hsm|srr|tw1|tw5", SITE_ID, ignore.case = T),
                        "group1",
                        ifelse(grepl("tw4|myb", SITE_ID, ignore.case = T),
                               "group2",
                               "group3")))

saveRDS(final,
        here::here("01b_Compiled_data", "calibration_validation_data_presence.rds"))
