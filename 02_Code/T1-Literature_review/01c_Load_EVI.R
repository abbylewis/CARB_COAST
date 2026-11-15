#### DETAILS ####
# Written by Abby Lewis
# Fall 2026
# Match AmeriFlux sites to NWI wetland polygons

#### LOAD PACKAGES ####

library(tidyverse)
library(sf)
#install.packages("earthdatalogin")
#install.packages("rstac")
source(here::here("02_Code", "R", "get_EVI_HLS.R"))
source(here::here("02_Code", "R", "FitDoubleLogBeck.R"))

# Output directory
output_dir <- here::here("01b_Compiled_data","HLS_EVI")
dir.create(output_dir, recursive = TRUE, showWarnings = FALSE)

#### LOAD DATA ####

# AmeriFlux sites
data <- read_csv(
  here::here("01b_Compiled_data", "Ameriflux_metadata.csv")
) %>%
  mutate(USGS_CODE = as.character(USGS_CODE)) %>%
  st_as_sf(
    coords = c("LOCATION_LONG", "LOCATION_LAT"),
    crs = 4326
  )

# HUC-8 codes for the seven focal areas
focal_huc8 <- c(
  "18060015",
  "18050004",
  "18050001",
  "18070201",
  "18040003",
  "18070106",
  "18020163"
)

# NWI wetland types to retain
wetland_types <- c(
  "Estuarine and Marine Wetland",
  "Freshwater Emergent Wetland",
  "Freshwater Forested/Shrub Wetland",
  "Estuarine and Marine Deepwater",
  "Lake",
  "Freshwater Pond",
  "Riverine"
)

# Load and combine NWI wetland polygons
wetlands <- map_dfr(
  focal_huc8,
  ~ st_read(
    here::here(
      "01a_Raw_data",
      "Wetland_parcels",
      paste0("HU8_", .x, "_Watershed"),
      paste0("HU8_", .x, "_Wetlands.shp")
    ),
    quiet = TRUE
  ) %>%
    #filter(WETLAND_TY %in% wetland_types) %>%
    mutate(focal_huc8 = .x)
) %>%
  st_transform(st_crs(data)) %>%
  st_make_valid() %>%
  filter(!st_is_empty(geometry)) %>%
  select(focal_huc8, WETLAND_TY)

#### MATCH AMERIFLUX SITES TO WETLAND PARCELS ####

# Identify wetland polygons intersecting each site
site_wetlands <- st_join(
  wetlands,
  data %>% select(SITE_ID),
  join = st_intersects,
  left = FALSE
)

# Count matching wetland polygons per site
site_wetlands %>%
  st_drop_geometry() %>%
  count(SITE_ID, name = "n_wetland_polygons") %>%
  arrange(desc(n_wetland_polygons))

# Identify sites without a matching wetland polygon
data %>%
  filter(!SITE_ID %in% site_wetlands$SITE_ID)

#### GET HLS EVI FOR ALL SITES ####

# Get unique site IDs
site_ids <- unique(site_wetlands$SITE_ID)

# Track processing results
processing_log <- tibble(
  SITE_ID = character(),
  year = integer(),
  status = character(),
  message = character()
)

# Process one site at a time
for (site in site_ids) {
  
  # Get site polygon (first matching polygon)
  roi <- terra::vect(
    site_wetlands %>%
      filter(SITE_ID == site) %>%
      slice(1)
  )
  
  # Get site date range
  site_dates <- data %>%
    st_drop_geometry() %>%
    filter(
      SITE_ID == site,
      !is.na(date_start),
      !is.na(date_end)
    )
  
  if (nrow(site_dates) == 0) next
  
  start_site <- min(site_dates$date_start)
  end_site <- max(site_dates$date_end)
  
  years <- seq(
    lubridate::year(start_site),
    lubridate::year(end_site)
  )
  
  # Process one year at a time
  for (year in years) {
    
    output_file <- file.path(
      output_dir,
      paste0("HLS_EVI_", site, "_", year, ".csv")
    )
    
    # Skip files that have already been processed
    if (file.exists(output_file)) {
      
      message("Skipping ", site, " - ", year, ": file exists")
      
      processing_log <- bind_rows(
        processing_log,
        tibble(
          SITE_ID = site,
          year = as.integer(year),
          status = "skipped",
          message = "File already exists"
        )
      )
      
      next
    }
    
    start_date <- max(
      start_site,
      as.Date(paste0(year, "-01-01"))
    )
    
    end_date <- min(
      end_site,
      as.Date(paste0(year, "-12-31"))
    )
    
    message("Processing ", site, " - ", year)
    
    # Run HLS function
    result <- tryCatch({
      
      get_HLS_EVI(
        edl_username = Sys.getenv("edl_username"),
        edl_password = Sys.getenv("edl_password"),
        roi = roi,
        start_date = start_date,
        end_date = end_date
      )
      
    }, error = function(e) e)
    
    # Handle failed site-years
    if (inherits(result, "error")) {
      
      message("FAILED: ", conditionMessage(result))
      
      processing_log <- bind_rows(
        processing_log,
        tibble(
          SITE_ID = site,
          year = as.integer(year),
          status = "failed",
          message = conditionMessage(result)
        )
      )
      
      next
    }
    
    # Add site and year identifiers
    result <- result %>%
      mutate(
        SITE_ID = site,
        year = as.integer(year)
      )
    
    # Export results
    if (nrow(result) > 0) {
      
      # Write temporary file before final export
      temp_file <- tempfile(
        pattern = paste0("HLS_EVI_", site, "_"),
        tmpdir = output_dir,
        fileext = ".csv"
      )
      
      readr::write_csv(result, temp_file)
      
      file.rename(temp_file, output_file)
      
      message("Saved: ", output_file)
      
      status <- "success"
      
    } else {
      
      message("No observations returned")
      
      status <- "empty"
    }
    
    processing_log <- bind_rows(
      processing_log,
      tibble(
        SITE_ID = site,
        year = as.integer(year),
        status = status,
        message = ""
      )
    )
  }
}

hls_evi <- list.files(
  output_dir,
  pattern = "^HLS_EVI_.*\\.csv$",
  full.names = TRUE
) %>%
  map_dfr(read_csv) %>%
  mutate(id = paste(SITE_ID, year, sep = "_"))

curve_params <- hls_evi %>%
  distinct(id) %>%
  pull(id) %>%
  map_dfr(~ calc_curve(.x, hls_evi, method = "Beck"))

pred_df_beck <- data.frame(doy = rep(1:365)) |>
  cross_join(hls_evi %>%
               distinct(id) %>%
               select(id)) %>%
  dplyr::full_join(curve_params |>
                      tidyr::pivot_wider(names_from = param_name,
                                         values_from = c(param_value, stdError))) |>
  dplyr::mutate(pred = param_value_mn + (param_value_mx - param_value_mn) *
                  (1/(1 + exp(-param_value_rsp * (doy - param_value_sos))) +
                     1/(1 + exp(param_value_rau * (doy - param_value_eos))))) |>
  dplyr::left_join(hls_evi |> dplyr::rename(doy = img_doy)) |>
  dplyr::mutate(method = "Beck",
                Date = as.Date(paste0(sub("_","",str_extract(id, "_[0-9]+")),"-01-01"))+ 
                  lubridate::days(doy-1),
                SITE_ID = sub("_[0-9]+", "", id)) |>
  rename(EVI_predicted = pred,
         EVI_observed = evi) |>
  select(SITE_ID, Date, EVI_predicted, EVI_observed)

write.csv(pred_df_beck,
          here::here("01b_Compiled_data", "EVI_timeseries.csv"))

pred_df_beck %>%
  ggplot(aes(x = yday(Date), color = as.factor(year(Date))))+
  geom_line(aes(y = EVI_predicted))+
  geom_point(aes(y = EVI_observed))+
  facet_wrap(~SITE_ID, scales = "free_x")
