
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES ####

library(tidyverse)
source(here::here("02_Code", "R", "asl_style.R"))


#### UTILITIES ####

load_base <- function(file) {
  site <- str_extract(file, "US-[a-z|A-Z]+[1-9]*")
  out <- read_csv(file, show_col_types = F, skip = 2) %>%
    mutate(SITE_ID = site)
}

load_FN <- function(file, slash = F) {
  site <- str_extract(file, "US-[a-z|A-Z]+[1-9]*")
  if (slash) site <- gsub("/", "", str_extract(file, "/US-[a-z|A-Z]+[1-9]*/"))
  out <- read_csv(file, show_col_types = F) %>%
    mutate(SITE_ID = site)
}

load_meta <- function(file) {
  site <- str_extract(file, "US-[a-z|A-Z]+[1-9]*")
  meta <- readxl::read_xlsx(file)
  
  if (site == "US-Myb") {
    meta <- meta %>%
      filter(!VARIABLE_GROUP == "GRP_LOCATION" | GROUP_ID == "86657")
  }
  
  out <- meta %>%
    filter(VARIABLE_GROUP %in% c("GRP_HEADER", "GRP_LOCATION", "GRP_SITE_DESC")) %>%
    select(all_of(c("SITE_ID", "VARIABLE", "DATAVALUE"))) %>%
    pivot_wider(names_from = VARIABLE, values_from = DATAVALUE) %>%
    select(-any_of(c("LOCATION_DATE_START")))
}


#### FLUXNET DATA ####
# Note that this doesn't contain CH4

# All files
files_FN <- list.files(here::here("01a_Raw_data", "AmeriFlux", "FluxNet"),
                       recursive = T, pattern = ".csv",
                       full.names = T)

flux_data <- files_FN[grepl("FLUXMET_DD", files_FN)] %>%
  map(load_FN) %>%
  bind_rows()

flux_data_clean <- flux_data %>%
  mutate(Date = as.Date(as.character(TIMESTAMP), format = "%Y%m%d"),
         across(where(is.numeric), ~ na_if(.x, -9999))) %>%
  mutate(NEE_VUT_USTARUNC = (NEE_VUT_84 - NEE_VUT_16)/2) %>%
  select(SITE_ID, Date, NEE_VUT_REF, NEE_VUT_REF_JOINTUNC, 
         RECO_DT_VUT_MEAN, GPP_DT_VUT_MEAN, NEE_VUT_USTARUNC, 
         NEE_VUT_REF_DAY_JOINTUNC, TA_F, SW_IN_F, VPD_F, PA_F, WS_F, 
         LE_F_MDS, P_F, PA_F)

write_csv(flux_data_clean, here::here("01b_Compiled_data", "Ameriflux_FN.csv"))


#### FLUXNET CH4 DATA ####

# All files
files_FN_CH4 <- c(
  list.files(here::here("01a_Raw_data", "AmeriFlux", "US-EKH_US-EKN_US-EKP _FCH4_gapfilled"),
             recursive = T, pattern = "FCH4_halfhourly.csv",
             full.names = T),
  list.files(here::here("01a_Raw_data", "AmeriFlux", "CADelta_SFBay_FCH4_gapfilled"),
             recursive = T, pattern = "FCH4_halfhourly.csv",
             full.names = T)
)

flux_data_FN_CH4 <- files_FN_CH4 %>%
  map(load_FN, slash = T) %>%
  bind_rows()

flux_data_FN_CH4_clean <- flux_data_FN_CH4 %>%
  mutate(Date = as.Date(DATETIME_START, format = "%YY-%M-%D %H:%M:%S")) %>%
  group_by(Date, SITE_ID) %>%
  summarize(FCH4_F = mean(FCH4_F, na.rm = T),
            FCH4_F_UNCERTAINTY = mean(FCH4_F_UNCERTAINTY, na.rm = T))

flux_data_FN_CH4_clean %>%
  group_by(SITE_ID) %>%
  summarize(min = min(Date),
            max = max(Date))

write_csv(flux_data_FN_CH4_clean,
          here::here("01b_Compiled_data", "Ameriflux_FN_CH4.csv"))


#### BASE DATA ####

files_BASE <- list.files(here::here("01a_Raw_data", "AmeriFlux", "BASE"),
                         recursive = T, pattern = ".csv",
                         full.names = T)

base_data <- files_BASE %>%
  map(load_base) %>%
  bind_rows()

base_data_clean <- base_data %>%
  mutate(TIMESTAMP_START = as.POSIXct(as.character(TIMESTAMP_START), format = "%Y%m%d%H%M"),
         TIMESTAMP_END = as.POSIXct(as.character(TIMESTAMP_END), format = "%Y%m%d%H%M"),
         across(where(is.numeric), ~ na_if(.x, -9999)))

base_data_export <- base_data_clean %>%
  select(SITE_ID, TIMESTAMP_START, TIMESTAMP_END, FCH4, FCH4_SSITC_TEST) %>%
  mutate(Date = as.Date(TIMESTAMP_START)) %>%
  filter(!is.na(Date)) %>%
  group_by(Date, SITE_ID) %>%
  summarize(FCH4 = mean(FCH4, na.rm = T),
            FCH4_SSITC_TEST = paste0(unique(FCH4_SSITC_TEST), collapse = "-"))

write_csv(base_data_export, here::here("01b_Compiled_data", "Ameriflux_BASE_CH4.csv"))


#### WATER LEVEL ####
# There are six columns that contain WTD
base_data_clean %>%
  select(contains("WTD"))

# Order of preference:
# 1. Use WTD if available
# 2. Otherwise, use WTD_1_1_1
# 3. Otherwise, use WTD_PI_F_1_1_1
# 4. Otherwise, use WTD_PI_F
# 5. Otherwise, use WTD_2_1_1
# 6. Otherwise, use WTD_PI_F_2_1_1

# There are two columns that contain COND_WATER
base_data_clean %>%
  select(contains("COND_WATER"))

#Zero values are not real, will remove in the next step
base_data_clean %>%
  filter(!is.na(COND_WATER_1_1_1)) %>%
  ggplot(aes(x = TIMESTAMP_START, y = COND_WATER_1_1_1))+
  geom_line()+
  facet_wrap(~SITE_ID)

# There are 14 columns that contain TW. We'll use TW_1_1_1, 
#  which matches conductivity
base_data_clean %>%
  select(contains("TW"))


#### COMBINED ####

wl <- base_data_clean %>%
  select(SITE_ID, TIMESTAMP_START, contains("WTD"), contains("COND_WATER"), TW_1_1_1) %>%
  mutate(Date = as.Date(TIMESTAMP_START)) %>%
  filter(!is.na(Date)) %>%
  group_by(SITE_ID, Date) %>%
  summarize(across(everything(), ~ mean(.x, na.rm = T))) %>%
  rowwise() %>%
  mutate(WTD = ifelse(is.na(WTD), WTD_1_1_1, WTD),
         WTD = ifelse(is.na(WTD), WTD_PI_F_1_1_1, WTD),
         WTD = ifelse(is.na(WTD), WTD_PI_F, WTD),
         WTD = ifelse(is.na(WTD), WTD_2_1_1, WTD),
         WTD = ifelse(is.na(WTD), WTD_PI_F_2_1_1, WTD),
         COND_WATER_1_1_1 = ifelse(COND_WATER_1_1_1 == 0, NA, COND_WATER_1_1_1),
         COND_WATER_1_1_2 = ifelse(COND_WATER_1_1_2 == 0, NA, COND_WATER_1_1_2),
         COND_WATER = mean(c(COND_WATER_1_1_1, COND_WATER_1_1_2), na.rm = T),
         WaterTemp_C = TW_1_1_1,
         ) %>%
  select(SITE_ID, Date, WTD, COND_WATER, WaterTemp_C)

wl %>%
  filter(!is.na(WaterTemp_C)) %>%
  ggplot(aes(x = Date, y= WaterTemp_C))+
  geom_line()+
  facet_wrap(~SITE_ID)

comb_data <- flux_data_FN_CH4_clean %>%
  full_join(flux_data_clean) %>%
  full_join(base_data_export) %>%
  left_join(wl) %>%
  select(SITE_ID, Date, NEE_VUT_REF, 
         NEE_VUT_REF_JOINTUNC, NEE_VUT_REF_DAY_JOINTUNC, NEE_VUT_USTARUNC,
         GPP_DT_VUT_MEAN, RECO_DT_VUT_MEAN, FCH4, FCH4_F, FCH4_F_UNCERTAINTY,
         TA_F, SW_IN_F, WTD, VPD_F, LE_F_MDS, P_F, WS_F, PA_F, 
         COND_WATER, WaterTemp_C) %>%
  mutate(across(where(is.numeric), ~ na_if(.x, NaN)))

p <- flux_data %>%
  filter(NEE_VUT_REF_DAY_JOINTUNC == -9999,
         !NEE_VUT_REF == -9999)
  
p %>%
  select(where(~ all(is.na(.x) | .x == -9999)))

# Sometimes random uncertainty is -9999, which messes with joint uncertainty

write_csv(comb_data, here::here("01b_Compiled_data", "Combined_flux_data.csv"))

sum_stats <- comb_data %>%
  group_by(SITE_ID) %>%
  summarize(across(-Date,
                   list(mean = ~ mean(.x, na.rm = TRUE),
                        median = ~ median(.x, na.rm = TRUE),
                        n = ~ sum(!is.na(.x)),
                        missing = ~ sum(is.na(.x)),
                        min = ~ min(.x, na.rm = TRUE),
                        max = ~ max(.x, na.rm = TRUE))) ) %>%
  pivot_longer(-SITE_ID,
               names_to = c("variable", "statistic"),
               names_sep = "_(?=[^_]+$)",
               values_to = "value") %>%
  pivot_wider(names_from = variable, values_from = value) %>%
  mutate(across(-c(SITE_ID, statistic),
                ~ if_else(statistic %in% c("n", "missing"),
                          round(.x),
                          signif(.x, 2))))

write_csv(sum_stats, here::here("01b_Compiled_data", "Summary_stats.csv"))


#### METADATA ####

files_meta <- list.files(here::here("01a_Raw_data", "AmeriFlux", "BASE"),
                         recursive = T, pattern = ".xlsx",
                         full.names = T)

metadata <- files_meta %>%
  map(load_meta) %>%
  bind_rows()

manual <- read_csv(here::here("01a_Raw_data", "AmeriFlux", "Metadata_manual.csv"))

date_range <- comb_data %>%
  group_by(SITE_ID) %>%
  summarize(date_start = min(Date, na.rm = T),
            date_end = max(Date, na.rm = T))

meta_comb <- metadata %>%
  full_join(manual) %>%
  left_join(date_range) %>%
  mutate(LOCATION_LAT = ifelse(!is.na(LAT_MANUAL), LAT_MANUAL, LOCATION_LAT),
         LOCATION_LONG = ifelse(!is.na(LON_MANUAL), LON_MANUAL, LOCATION_LONG)) %>%
  select(-any_of(c("LON_MANUAL", "LAT_MANUAL")))

write_csv(meta_comb, here::here("01b_Compiled_data", "Ameriflux_metadata.csv"))
