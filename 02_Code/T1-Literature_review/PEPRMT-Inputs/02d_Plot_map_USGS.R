#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES ####

library(tidyverse)
library(sf)
library(ggspatial)
library(cowplot)
library(rnaturalearth)
library(dataRetrieval)


#### LOAD DATA ####

# California boundary
states <- rnaturalearth::ne_states(
  country = "United States of America",
  returnclass = "sf"
)

california <- states %>%
  filter(name == "California")

# HUC-8 watersheds
huc8 <- st_read(
  here::here("01a_Raw_data", "HU_watersheds", "Shape", "WBDHU8.shp"),
  quiet = TRUE
)

# AmeriFlux sites
data <- read_csv(
  here::here("01b_Compiled_data", "Ameriflux_metadata.csv")
) %>%
  mutate(USGS_CODE = as.character(USGS_CODE)) %>%
  st_as_sf(
    coords = c("LOCATION_LONG", "LOCATION_LAT"),
    crs = 4326
  )


#### DEFINE FOCAL AREAS ####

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

map_groups <- list(
  c("18060015", "18060002"),
  c("18050004"),
  c("18050001"),
  c("18070201", "18070106", "18070203"),
  c("18040003"),
  c("18020163")
)


#### LOAD WETLAND DATA ####

# Wetland parcels for each focal area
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
    filter(WETLAND_TY %in% c(
      "Estuarine and Marine Wetland",
      "Freshwater Emergent Wetland",
      "Freshwater Forested/Shrub Wetland",
      "Estuarine and Marine Deepwater",
      "Lake",
      "Freshwater Pond",
      "Riverine"
    )) %>%
    mutate(focal_huc8 = .x)
)


#### PROCESS SPATIAL DATA ####

# Restrict watersheds to California
huc8_ca <- huc8 %>%
  st_transform(st_crs(california)) %>%
  st_intersection(california)

# Select focal watersheds
huc8_focal <- huc8_ca %>%
  filter(huc8 %in% focal_huc8)

# Transform to California Albers
ca_crs <- 3310

california <- st_transform(california, ca_crs)
huc8_ca <- st_transform(huc8_ca, ca_crs)
huc8_focal <- st_transform(huc8_focal, ca_crs)
wetlands <- st_transform(wetlands, ca_crs)
data <- st_transform(data, ca_crs)


#### RETRIEVE USGS GAUGE LOCATIONS ####

# Get unique USGS gauge codes paired with AmeriFlux sites
usgs_codes <- data %>%
  st_drop_geometry() %>%
  filter(!is.na(USGS_CODE), USGS_CODE != "") %>%
  distinct(USGS_CODE) %>%
  pull(USGS_CODE)

# Retrieve gauge locations
usgs_raw <- map_dfr(
  usgs_codes,
  ~ dataRetrieval::read_waterdata_monitoring_location(
    monitoring_location_id = paste0("USGS-", .x)
  )
)

# Standardize station IDs and transform coordinates
usgs <- usgs_raw %>%
  mutate(
    USGS_CODE = str_remove(monitoring_location_id, "^USGS-")
  ) %>%
  st_as_sf() %>%
  st_transform(ca_crs)

# Report gauge codes that were not returned
missing_gauges <- setdiff(usgs_codes, usgs$USGS_CODE)

if (length(missing_gauges) > 0) {
  warning(
    "Could not retrieve coordinates for these USGS_CODE values: ",
    paste(missing_gauges, collapse = ", ")
  )
}


#### CREATE TOWER-TO-GAUGE LINES ####

# Store tower and gauge geometries as list-columns for joining
tower_lookup <- data %>%
  st_drop_geometry() %>%
  mutate(tower_geometry = as.list(st_geometry(data))) %>%
  select(SITE_ID, USGS_CODE, tower_geometry)

gauge_lookup <- usgs %>%
  st_drop_geometry() %>%
  mutate(gauge_geometry = as.list(st_geometry(usgs))) %>%
  select(USGS_CODE, gauge_geometry)

# Match each tower to its paired gauge
tower_gauge_pairs <- tower_lookup %>%
  filter(!is.na(USGS_CODE), USGS_CODE != "") %>%
  left_join(gauge_lookup, by = "USGS_CODE") %>%
  filter(!map_lgl(gauge_geometry, is.null))

# Create straight lines connecting each tower and gauge
tower_gauge_lines <- tower_gauge_pairs %>%
  mutate(
    geometry = map2(
      tower_geometry,
      gauge_geometry,
      ~ st_cast(st_nearest_points(.x, .y), "LINESTRING")[[1]]
    )
  ) %>%
  select(SITE_ID, USGS_CODE, geometry) %>%
  st_as_sf(
    sf_column_name = "geometry",
    crs = ca_crs
  )


#### IDENTIFY SITES IN FOCAL AREAS ####

# Assign each AmeriFlux tower to its focal watershed, if applicable
data_focal <- st_join(
  data,
  huc8_focal %>% select(huc8),
  left = TRUE
)

# Assign each gauge to the focal watersheds it intersects
usgs_focal <- st_join(
  usgs,
  huc8_focal %>% select(huc8),
  left = FALSE
)


#### DEFINE WETLAND COLORS ####

wetland_colors <- c(
  "Estuarine and Marine Wetland" = "#3d7d6a",
  "Freshwater Emergent Wetland" = "#b6ccb6",
  "Freshwater Forested/Shrub Wetland" = "#4b5249",
  "Lake" = "#b4cad1",
  "Freshwater Pond" = "#cce0e0",
  "Riverine" = "#c1dce3",
  "Estuarine and Marine Deepwater" = "#bdd6ff"
)


#### PLOT FOCAL AREAS ####

plot_focal <- function(huc_codes) {
  
  huc <- huc8_focal %>%
    filter(huc8 %in% huc_codes)
  
  sites_huc <- data_focal %>%
    filter(huc8 %in% huc_codes)
  
  # Include gauges paired with towers in the selected watersheds
  gauges_huc <- usgs %>%
    filter(USGS_CODE %in% sites_huc$USGS_CODE)
  
  lines_huc <- tower_gauge_lines %>%
    filter(SITE_ID %in% sites_huc$SITE_ID)
  
  # Set map extent from towers and gauges, or watershed if no points
  points_huc <- c(
    st_geometry(sites_huc),
    st_geometry(gauges_huc)
  )
  
  points_huc <- points_huc[!st_is_empty(points_huc)]
  
  if (length(points_huc) > 0) {
    coords <- st_coordinates(st_sfc(points_huc, crs = ca_crs))
    coords <- coords[complete.cases(coords[, 1:2]), , drop = FALSE]
    
    if (nrow(coords) > 0) {
      bbox <- c(
        xmin = min(coords[, 1]),
        ymin = min(coords[, 2]),
        xmax = max(coords[, 1]),
        ymax = max(coords[, 2])
      )
    } else {
      bbox <- st_bbox(huc)
    }
  } else {
    bbox <- st_bbox(huc)
  }
  
  # Add buffer; allow more space below the points
  buffer_x <- 4000
  buffer_bottom <- 6000
  buffer_top <- 2000
  
  map_extent <- st_as_sfc(
    st_bbox(
      c(
        xmin = unname(bbox["xmin"]) - buffer_x,
        ymin = unname(bbox["ymin"]) - buffer_bottom,
        xmax = unname(bbox["xmax"]) + buffer_x,
        ymax = unname(bbox["ymax"]) + buffer_top
      ),
      crs = st_crs(ca_crs)
    )
  )
  
  # Include all watersheds and wetlands intersecting the map extent
  huc_context <- huc8_ca %>%
    st_filter(map_extent)
  
  wetlands_context <- wetlands %>%
    st_filter(map_extent)
  
  ggplot() +
    geom_sf(
      data = huc_context,
      fill = "grey95",
      color = "#3322cc",
      alpha = 0.2,
      linewidth = 1
    ) +
    geom_sf(
      data = wetlands_context,
      aes(fill = WETLAND_TY),
      color = "black",
      linewidth = 0.01
    ) +
    geom_sf(
      data = huc_context,
      fill = NA,
      color = "#3322cc",
      linewidth = 1
    ) +
    geom_sf(
      data = california,
      fill = NA,
      color = "black",
      linewidth = 1
    ) +
    geom_sf(
      data = lines_huc,
      color = "black",
      linewidth = 0.5
    ) +
    geom_sf(
      data = sites_huc,
      shape = 21,
      color = "white",
      fill = "red",
      size = 2.6,
      stroke = 0.4
    ) +
    ggrepel::geom_label_repel(
      data = sites_huc %>%
        mutate(
          x = st_coordinates(geometry)[, 1],
          y = st_coordinates(geometry)[, 2]
        ) %>%
        st_drop_geometry(),
      aes(x = x, y = y, label = SITE_ID),
      size = 3,
      alpha = 0.5,
      min.segment.length = 0,
      seed = 1,
      max.overlaps = Inf
    ) +
    geom_sf(
      data = gauges_huc,
      shape = 24,
      color = "black",
      fill = "white",
      size = 2.8,
      stroke = 0.5
    ) +
    scale_fill_manual(
      name = "Wetland type",
      values = wetland_colors,
      drop = FALSE
    ) +
    coord_sf(
      xlim = c(unname(bbox["xmin"]) - buffer_x,
               unname(bbox["xmax"]) + buffer_x),
      ylim = c(unname(bbox["ymin"]) - buffer_bottom,
               unname(bbox["ymax"]) + buffer_top),
      expand = FALSE
    ) +
    annotation_scale(
      location = "bl",
      width_hint = 0.5
    ) +
    theme_void() +
    theme(
      plot.margin = margin(5, 5, 5, 5),
      panel.border = element_rect(
        fill = NA,
        color = "black",
        linewidth = 0.6
      )
    )
}


#### CREATE FOCAL AREA MAPS ####

p1 <- plot_focal(map_groups[[1]])
p2 <- plot_focal(map_groups[[2]])
p3 <- plot_focal(map_groups[[3]])
p4 <- plot_focal(map_groups[[4]])
p5 <- plot_focal(map_groups[[5]])
p6 <- plot_focal(map_groups[[6]])


#### EXTRACT LEGEND ####

get_legend <- function(p) {
  gtable::gtable_filter(ggplotGrob(p), "guide-box")
}

legend <- get_legend(
  p1 +
    guides(fill = guide_legend(nrow = 2)) +
    theme(
      legend.position = "bottom",
      legend.title.position = "top"
    )
)


#### COMBINE MAPS ####

map_panels <- plot_grid(
  p1 + theme(legend.position = "none"),
  p2 + theme(legend.position = "none"),
  p3 + theme(legend.position = "none"),
  p4 + theme(legend.position = "none"),
  p5 + theme(legend.position = "none"),
  p6 + theme(legend.position = "none"),
  ncol = 3,
  label_y = c(1,1,1,1.1,1.1,1.1),
  labels = c("A", "B", "C", "D", "E", "F")
)

final_map <- ggdraw() +
  draw_plot(
    map_panels,
    x = 0,
    y = .2,
    width = 1,
    height = 0.8
  ) +
  draw_plot(
    legend,
    x = 0.4,
    y = 0.01,
    width = 0.2,
    height = 0.18
  ) +
  theme(
    plot.background = element_rect(
      fill = "white",
      color = "white"
    )
  )


#### SAVE FIGURE ####

ggsave(
  plot = final_map,
  filename = here::here("03_Figures", "USGS_map.png"),
  width = 8,
  height = 5
)
