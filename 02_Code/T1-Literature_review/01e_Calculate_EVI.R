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

site_ids <- unique(site_wetlands$SITE_ID)
site_ids <- site_ids[2:length(site_ids)]

hls_evi <- map_dfr(site_ids, function(site) {
  
  roi <- terra::vect(
    site_wetlands %>%
      filter(SITE_ID == site) %>%
      slice(1)
  )
  
  site_dates <- data %>%
    st_drop_geometry() %>%
    filter(SITE_ID == site)
  
  years <- seq(
    lubridate::year(min(site_dates$date_start)),
    lubridate::year(max(site_dates$date_end))
  )
  
  map_dfr(years, function(year) {
    
    start_date <- max(
      min(site_dates$date_start),
      as.Date(paste0(year, "-01-01"))
    )
    
    end_date <- min(
      max(site_dates$date_end),
      as.Date(paste0(year, "-12-31"))
    )
    
    message("Processing ", site, " - ", year)
    
    get_HLS_EVI(
      edl_username = Sys.getenv("edl_username"),
      edl_password = Sys.getenv("edl_password"),
      roi = roi,
      start_date = start_date,
      end_date = end_date
    ) %>%
      mutate(
        SITE_ID = site,
        year = year
      )
    
  })
  
})

write_csv(
  hls_evi, 
  here::here("01b_Compiled_data", "EVI_allSites.csv"))

hls_evi %>%
  ggplot(aes(x = Date, y = evi)) +
  geom_point()
