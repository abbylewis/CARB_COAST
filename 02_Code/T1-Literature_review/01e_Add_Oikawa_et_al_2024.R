
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026

#### LOAD PACKAGES ####

library(tidyverse)
source(here::here("02_Code", "R", "asl_style.R"))


#### LOAD DATA ####

cal_val <- read_csv(
  here::here("01b_Compiled_data", "calibration_validation_PEPRMT.csv"))

oikawa <- read_csv(
  here::here("01a_Raw_data", "Oikawa_et_al_2024", "All_sites_master.csv")) %>%
  mutate(SITE_ID = replace_values(site_char,
                                  "US_EDN"~"US-EDN",
                                  "US_SRR"~"US-Srr"))

metadata <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv"), 
                     col_types = "c")


#### FORMAT TO JOIN ####

oikawa_to_join <- oikawa %>%
  filter(SITE_ID %in% cal_val$SITE_ID) %>%
  mutate(Date = as.Date(paste0(Year,"-01-01")) + days(DOY_disc - 1)) %>%
  select(SITE_ID, Date, TA_C, WTD_cm, PAR_umol_m2_day, Salinity_daily_ave_ppt, 
         NO3_mg_L, Reco_gC_m2_day, EVI)

comp <- cal_val %>%
  left_join(oikawa_to_join) %>%
  filter(SITE_ID %in% c("US-Srr", "US-EDN"))


#### PLOT ####

# Temperature looks pretty good
comp %>%
  ggplot(aes(x = AirTemp_C, y = TA_C))+
  geom_abline()+
  geom_point()+
  facet_wrap(~SITE_ID)+
  theme_asl

comp %>%
  ggplot(aes(x = Date))+
  geom_line(aes(y = AirTemp_C, color = "AmeriFlux")) +
  geom_line(aes(y = TA_C, color = "Oikawa et al. (2024)"))+
  facet_wrap(~SITE_ID, scales = "free_x")+
  theme_asl

# PAR is similar between the few but there are a few extreme values in 
#  Oikawa et al. (2024). Also SW needs to be converted to PAR
comp %>%
  ggplot(aes(x = PAR_umol_m2_day, y = SW_W_m2))+
  geom_point()+
  facet_wrap(~SITE_ID)+
  theme_asl

comp %>%
  ggplot(aes(x = Date))+
  geom_line(aes(y = SW_W_m2, color = "AmeriFlux")) +
  geom_line(aes(y = PAR_umol_m2_day, color = "Oikawa et al. (2024)"))+
  facet_wrap(~SITE_ID, scales = "free_x")+
  theme_asl

# WTD is bafflingly bad, especially at US-Srr
p <- comp %>%
  ggplot(aes(x = WTD_cm, y = WTD_m*100))+
  geom_abline()+
  geom_point()+
  facet_wrap(~SITE_ID)+
  theme_asl

plotly::ggplotly(p)

p <- comp %>%
  filter(SITE_ID == "US-Srr") %>%
  ggplot(aes(x = Date))+
  geom_line(aes(y = WTD_m*100, color = "AmeriFlux")) +
  geom_line(aes(y = WTD_cm, color = "Oikawa et al. (2024)"))+
  geom_line(aes(y = GageHeight_ft_USGS*20-550, color = "USGS"))+
  facet_wrap(~SITE_ID, scales = "free_x")+
  theme_asl

p <- comp %>%
  filter(SITE_ID == "US-Srr") %>%
  ggplot(aes(x = Date))+
  geom_line(aes(y = RECO_umol_m2_s, color = "Reco_gC_m2_day")) +
  geom_line(aes(y = WTD_cm, color = "Oikawa et al. (2024)"))+
  geom_line(aes(y = WTD_m*100, color = "AmeriFlux")) +
  facet_wrap(~SITE_ID, scales = "free_x")+
  theme_asl

comp %>%
  mutate(yday = yday(Date)) %>%
  filter(SITE_ID == "US-Srr") %>%
  ggplot(aes(x = RECO_umol_m2_s, y = WTD_m, color = yday))+
  geom_point()+
  geom_smooth(method = "lm")+
  facet_wrap(~SITE_ID, scales = "free_x")+
  theme_asl

plotly::ggplotly(p)

# Okay, we'll need to deal with the issues above at some point, but for now I'm
#  moving on


#### FILL GAPS ####


#### FORMAT OIKAWA DATA ####

# Map AmeriFlux and Oikawa sites to their USGS gages
gage_lookup <- metadata %>%
  filter(!is.na(USGS_CODE)) %>%
  distinct(SITE_ID, USGS_CODE)

oikawa_gage <- oikawa_to_join %>%
  inner_join(gage_lookup, by = "SITE_ID") %>%
  mutate(WTD_m_Oikawa = WTD_cm / 100,
         Salinity_Oikawa = Salinity_daily_ave_ppt,
         Nitrate_Oikawa = NO3_mg_L,
         EVI_Oikawa = EVI) %>%
  select(USGS_CODE, Date, WTD_m_Oikawa, Salinity_Oikawa, Nitrate_Oikawa, EVI_Oikawa)


#### FILL GAPS ####

cal_val_filled <- cal_val %>%
  left_join(gage_lookup, by = "SITE_ID") %>%
  left_join(oikawa_gage, by = c("USGS_CODE", "Date")) %>%
  mutate(Salinity_ppt_USGS = coalesce(Salinity_ppt_USGS, Salinity_Oikawa),
         Nitrate_mg_L_USGS = coalesce(Nitrate_mg_L_USGS, Nitrate_Oikawa),
         EVI = coalesce(EVI, EVI_Oikawa),
         WTD_m = coalesce(WTD_m, WTD_m_Oikawa)) %>%
  select(-USGS_CODE, -WTD_m_Oikawa, -Salinity_Oikawa, -Nitrate_Oikawa, -EVI_Oikawa)

write_csv(cal_val_filled,
          here::here("01b_Compiled_data", "calibration_validation_PEPRMT_filled.csv"))


#### UPDATE DATA PRESENCE ####

# Identify variables that were filled from Oikawa
oikawa_presence <- cal_val_filled %>%
  select(SITE_ID, Date, Salinity_ppt_USGS, Nitrate_mg_L_USGS, WTD_m, EVI) %>%
  pivot_longer(-c(SITE_ID, Date),
               names_to = "Variable",
               values_to = "value") %>%
  filter(!is.na(value)) %>%
  mutate(Variable = recode(Variable,
                           "Salinity_ppt_USGS" = "Sal. (USGS)",
                           "Nitrate_mg_L_USGS" = "Nitrate (USGS)",
                           "WTD_m" = "WTD (AmeriFlux)")) %>%
  distinct(SITE_ID, Date, Variable) %>%
  mutate(present_continuous = "present")

# Update existing presence flags
final <- readRDS(here::here("01b_Compiled_data",
                            "calibration_validation_data_presence.rds")) 

# Preserve variable factor levels
variable_levels <- levels(final$Variable)
var_type_levels <- levels(final$Var_type)

final <- final %>%
  left_join(oikawa_presence,
            by = c("SITE_ID", "Date", "Variable"),
            suffix = c("", "_oikawa")) %>%
  mutate(present_continuous = if_else(!is.na(present_continuous_oikawa),
                                      present_continuous_oikawa,
                                      present_continuous),
         Variable = factor(Variable, levels = variable_levels)) %>%
  select(-present_continuous_oikawa)

saveRDS(final,
        here::here("01b_Compiled_data",
                   "calibration_validation_data_presence_filled.rds"))
