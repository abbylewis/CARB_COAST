
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026

#### LOAD PACKAGES AND DATA ####

library(dataRetrieval)
library(tidyverse)

metadata <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv"),
                     col_types = "c") %>%
  filter(!is.na(date_start)) %>%
  mutate(date_start = as.Date(date_start),
         date_end = as.Date(date_end)) %>%
  pivot_longer(c(USGS_CODE, USGS_CODE_BACKUP),
               names_to = "TYPE",
               values_to = "USGS_CODE") %>%
  filter(!is.na(USGS_CODE))


#### PARAMETERS ####

# https://api.waterdata.usgs.gov/ogcapi/v0/collections/parameter-codes/items
parameters <- c(
  "00010", # water temperature (ºC)
  "62600", # water level elevation above NGVD 1929, corrected for barometric pressure, feet
  "00480", # salinity
  "00630", # nitrate plus nitrite (unfiltered)
  "00631", # nitrate plus nitrite (filtered)
  "00618", # nitrate (filtered)
  "71850", # nitrogen (unfiltered as NO3)
  "71851", # nitrate (unfiltered)
  "00095", # specific conductance
  "00065"  # gage height
)


#### HELPER FUNCTIONS ####

extract_usgs_metadata <- function(usgs_code) {
  read_waterdata_monitoring_location(monitoring_location_number = usgs_code) %>%
    mutate(altitude = as.numeric(altitude))
}

extract_usgs_data <- function(usgs_id, parameters, time) {
  read_waterdata_continuous(monitoring_location_id = usgs_id,
                            parameter_code = parameters,
                            time = time)
}

extract_usgs_discrete <- function(usgs_id, date_start, date_end) {
  read_waterdata_samples(monitoringLocationIdentifier = usgs_id,
                         activityStartDateLower = date_start,
                         activityStartDateUpper = date_end)
}


#### GET FULL DATE RANGE NEEDED FOR EACH USGS SITE ####

usgs_ranges <- metadata %>%
  filter(!is.na(USGS_CODE)) %>%
  group_by(USGS_CODE) %>%
  summarise(date_start = min(date_start, na.rm = TRUE),
            date_end = max(date_end, na.rm = TRUE),
            .groups = "drop")


#### SPLIT EACH USGS SITE INTO YEARLY INTERVALS ####

usgs_years <- usgs_ranges %>%
  rowwise() %>%
  mutate(year = list(seq(year(date_start), year(date_end)))) %>%
  unnest(year) %>%
  ungroup() %>%
  mutate(interval_start = pmax(date_start, as.Date(paste0(year, "-01-01"))),
         interval_end = pmin(date_end, as.Date(paste0(year, "-12-31"))),
         time = paste0(interval_start, "T00:00:00Z/", interval_end, "T23:59:59Z"),
         monitoring_location_id = paste0("USGS-", USGS_CODE))


#### DOWNLOAD USGS DATA ####

# Commented out because this drains API limit
#
# rawContinuousData <- usgs_years %>%
#   pmap_dfr(
#     \(USGS_CODE,
#       date_start,
#       date_end,
#       year,
#       interval_start,
#       interval_end,
#       time,
#       monitoring_location_id) {
#
#       message("Downloading USGS-", USGS_CODE,
#               " | ", interval_start, " to ", interval_end)
#
#       extract_usgs_data(usgs_id = monitoring_location_id,
#                         parameters = parameters,
#                         time = time)
#     }
#   )
#
# write_csv(rawContinuousData %>%
#             select(monitoring_location_id, time, value,
#                    unit_of_measure, parameter_code),
#           here::here("01b_Compiled_Data", "continuous_USGS_data.csv"))
#
#rawDiscreteData <- usgs_ranges %>%
#  pmap_dfr(
#    \(USGS_CODE, date_start, date_end) {
#      message("Downloading USGS-", USGS_CODE, " | ", date_start, " to ", date_end)
#      
#      extract_usgs_discrete(usgs_id = paste0("USGS-", USGS_CODE),
#                            date_start = date_start,
#                            date_end = date_end) %>%
#        mutate(across(everything(), as.character))
#    }
#  )
#
#discrete_export <- rawDiscreteData %>%
#  select(Location_Identifier, Activity_StartDate, Activity_StartTime, Activity_StartTimeZone,
#         Result_Characteristic, Result_CharacteristicUserSupplied, Result_MethodSpeciation,
#         Result_Measure, Result_MeasureUnit, USGSpcode) %>%
#  filter(USGSpcode %in% as.numeric(parameters))
#
#write_csv(discrete_export,
#          here::here("01b_Compiled_Data", "discrete_USGS_data.csv"))
#

#### PROCESS AND COMBINE TO DAILY MEAN ####

usgs_data <- read_csv(here::here("01b_Compiled_Data", "continuous_USGS_data.csv"))
usgs_discrete <- read_csv(here::here("01b_Compiled_Data", "discrete_USGS_data.csv"))

# https://api.waterdata.usgs.gov/ogcapi/v0/collections/parameter-codes/items
parameters <- c(
  "00010" = "Water temp.", # ºC
  "62600" = "Water level elevation (ft)",
  "00480" = "Salinity",
  "00630" = "Nitrate plus nitrite (unfiltered)",
  "00095" = "Sp. cond.",
  "00065" = "Gage height",
  "00631" = "Nitrate plus nitrite (filtered)",
  "00618" = "Nitrate (filtered)",
  "71851" = "Nitrate (unfiltered)"
)

parameter_lookup <- tibble(parameter_code = names(parameters),
                           parameter_name = unname(parameters))

metadata_sum <- metadata %>%
  mutate(USGS_CODE = paste0("USGS-", USGS_CODE)) %>%
  select(USGS_CODE, SITE_ID)

cont_daily <- usgs_data %>%
  mutate(parameter_code = as.character(parameter_code),
         Date = as.Date(time)) %>%
  left_join(parameter_lookup, by = "parameter_code") %>%
  rename(USGS_CODE = monitoring_location_id) %>%
  left_join(metadata_sum, by = "USGS_CODE", relationship = "many-to-many") %>%
  filter(!is.na(SITE_ID)) %>%
  group_by(SITE_ID, unit_of_measure, parameter_code, parameter_name, Date, USGS_CODE) %>%
  summarize(value_continuous = mean(value, na.rm = T))

discrete_daily <- usgs_discrete %>%
  mutate(Date = as.Date(Activity_StartDate),
         parameter_code = formatC(USGSpcode, width = 5, format = "d", flag = "0"),
         parameter_name = Result_Characteristic) %>%
  rename(USGS_CODE = Location_Identifier,
         unit_of_measure = Result_MeasureUnit,
         value = Result_Measure) %>%
  left_join(metadata_sum, by = "USGS_CODE", relationship = "many-to-many") %>%
  filter(!is.na(SITE_ID)) %>%
  group_by(SITE_ID, unit_of_measure, parameter_code, parameter_name, Date, USGS_CODE) %>%
  summarize(value_discrete = mean(value, na.rm = T))

daily_comb <- cont_daily %>%
  full_join(discrete_daily)

write_csv(daily_comb,
          here::here("01b_Compiled_Data", "combined_daily_USGS_data.csv"))
