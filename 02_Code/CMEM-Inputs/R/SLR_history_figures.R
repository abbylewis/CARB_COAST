# Sea-Level Rise History
library(PEcAn.data.water)
library(sf)
library(ggmap)
library(rnaturalearth)
library(rnaturalearthdata)

CA_lt_gauges <- PEcAn.data.water::noaa_us_gauge_info %>% 
  filter(state == "CA")

CA_lt_datum <- PEcAn.data.water::long_term_tidal_constituents %>% 
  mutate(station_id = as.character(station_id)) %>% 
  semi_join(CA_lt_gauges %>% rename(station_id = noaa_id))

CA_lt_datum <- PEcAn.data.water::annual_compiled_datums %>% 
  mutate(station_id = as.character(station_id)) %>% 
  semi_join(CA_lt_gauges %>% rename(station_id = noaa_id))

min(year(CA_lt_gauges$startDate))
mean(year(CA_lt_gauges$startDate))

CA_lt_gauge_scenarios <- PEcAn.data.water::generateFullTidalScenario(
  station_id = CA_lt_gauges$noaa_id,
  run_hindcast = T,
  run_forecast = F,
  hindcast_start = year(CA_lt_gauges$startDate),
  forecast_start = 2026,
  include_lt_tidal_const = T,
  scenario = "ssp245",
  confidence_level = "medium",
  target_quantile = 0.5
)

all_scenario_info <- CA_lt_gauge_scenarios[[1]] |>
  distinct(gauge_id, scenario_name, confidence, quantile)

MSL_list <- list()
amp_list <- list()

MHW_names <- c("HHA", "HHS", "HH", "LH")
MLW_names <- c("LLA", "LLS", "LL", "HL")
common_names = c("annual", "spring", "daily larger", "daily smaller")

for (i in 1:nrow(all_scenario_info)) {
  
  temp_scenario_info <- all_scenario_info[i,]
  
  MSL_temp <- CA_lt_gauge_scenarios[[1]] |>
    semi_join(temp_scenario_info)
  
  temp_MHW <- MSL_temp |>
    select(gauge_id, scenario_name,confidence,quantile, MHW_names)
  
  #  names(temp_MHW) <- MHW_names
  
  temp_MHW <- temp_MHW |>
    mutate(year = MSL_temp$year) |>
    pivot_longer(names_to = "flood level",
                 values_to = "higher_flood",
                 -c(year,gauge_id, scenario_name,confidence,quantile)) |>
    mutate(`flood level` = recode(`flood level`, 
                                  "HHA" =  "annual",
                                  "HHS" = "spring", 
                                  "HH" = "daily larger", 
                                  "LH"= "daily smaller"))
  
  temp_MLW <- MSL_temp |>
    select(gauge_id, scenario_name,confidence,quantile,MLW_names)
  
  # names(temp_MLW) <- MLW_names
  
  temp_MLW <- temp_MLW |>
    mutate(year = MSL_temp$year) |>
    pivot_longer(names_to = "flood level",
                 values_to = "lower_flood",
                 -c(year, gauge_id, scenario_name,confidence,quantile)) |>
    mutate(`flood level` = recode(`flood level`, 
                                  "LLA" =  "annual",
                                  "LLS" = "spring", 
                                  "LL" = "daily larger", 
                                  "HL"= "daily smaller"))
  
  amp_comp <- temp_MHW |>
    left_join(temp_MLW)
  
  amp_list[[i]] <- amp_comp
  MSL_list[[i]] <- MSL_temp
  
}

MSL_vis <- bind_rows(MSL_list)
amp_vis <- bind_rows(amp_list)


MSL_vis <- MSL_vis |>
  left_join(CA_lt_gauges %>% rename(gauge_id = noaa_id, gauge_name = noaa_name))
amp_vis <- amp_vis |>
  left_join(CA_lt_gauges %>% rename(gauge_id = noaa_id, gauge_name = noaa_name))

ggplot(MSL_vis) +
  geom_ribbon(data=amp_vis,
              aes(x = year,
                  ymin = lower_flood,
                  ymax = higher_flood,
                  group = `flood level`,
                  col = `flood level`),
              # alpha = 0.5, 
              fill = NA) +
  geom_line(aes(x = year, y = meanSeaLevel)) +
  # geom_point(aes(x = year, y = meanSeaLevel)) +
  facet_wrap(.~reorder(gauge_name, -longitude, median)) +
  theme(axis.text.x = element_text(angle = 45, hjust=1)) +
  # ggtitle("Los Angeles - Flooding Scenarios by RCP and probability") +
  ylab("Water Level (cm; NAVD88)") +
  theme_minimal()
ggsave("figs/SLR Hindcast Scenarios.jpg", height = 7, width = 7)

projcrs <- "+proj=longlat +datum=WGS84 +no_defs +ellps=WGS84 +towgs84=0,0,0"

sites <- st_as_sf(CA_lt_gauges, coords = c("longitude", "latitude"), 
                  crs = projcrs)
sites_aea <- st_transform(sites, crs = "+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0")
sites_aea2 <- do.call(rbind, st_geometry(sites_aea)) %>% 
  as_tibble() %>% setNames(c("x","y")) %>%
  mutate(lab = "NOAA tide gauges")

b <- st_bbox(sites_aea)

map.world <- map_data("world")
map.na <- filter(map.world, region %in% c("USA", "Mexico", "Canada"))
map.sf <- ne_countries(scale = 'medium', type = 'map_units',
                       returnclass = 'sf')
map.na.sf <- map.sf[map.sf$continent == 'North America',]
map.na.sf.aea <- st_transform(map.na.sf, 
                              crs = "+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0") 

map_figure <- ggplot(map.na.sf.aea) + 
  geom_sf(color="black", size=0.25, fill="grey") +
  geom_point(data = sites_aea2, 
             aes(x=x, y=y, shape = lab, fill = lab),
             size=5) +
  scale_shape_manual(values=24) +
  scale_fill_manual(values = "gold") +
  ylab(NULL) +
  xlab(NULL) +
  coord_sf(xlim = c(b["xmin"]-50000, b["xmax"]), ylim = c(b["ymin"], b["ymax"]),
           crs="+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0") +
  # ggtitle("Long-term NOAA tide gauges") +
  theme_minimal() +
  theme(
    # legend.position = c(0.45,0.65),
    legend.spacing.y = unit(0.05, "cm"),
    legend.margin = margin(0,0,0,0, unit="cm"),
    legend.title = element_blank()
  )

(map_figure)
ggsave("figs/Tide gauge map.jpg", height = 7, width = 4.25)
