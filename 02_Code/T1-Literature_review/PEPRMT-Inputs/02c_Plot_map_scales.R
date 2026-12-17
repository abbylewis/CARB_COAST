
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES ####

library(tidyverse)
library(sf)
library(ggspatial)
library(cowplot)
library(rnaturalearth)
library(scales)


#### LOAD DATA ####

# California boundary
states <- rnaturalearth::ne_states(
  country = "United States of America",
  returnclass = "sf"
)

california <- states %>%
  filter(name == "California")

# Counties and CDFW regions
counties <- st_read(here::here("01a_Raw_data", "CA_counties", "CA_Counties.shp")) %>%
  mutate(Region = case_when(
    NAME %in% c("Del Norte", "Humboldt", "Lassen", "Mendocino", "Modoc",
                "Shasta", "Siskiyou", "Tehama", "Trinity") ~ "Northern",
    NAME %in% c("Alameda", "Contra Costa", "Marin", "Napa", "Sacramento",
                "San Mateo", "Santa Clara", "Santa Cruz", "San Francisco",
                "San Joaquin", "Solano", "Sonoma", "Yolo") ~ "Bay delta",
    NAME %in% c("Fresno", "Kern", "Kings", "Madera", "Mariposa", "Merced",
                "Monterey", "San Benito", "San Luis Obispo", "Stanislaus",
                "Tulare", "Tuolumne") ~ "Central",
    NAME %in% c("Los Angeles", "Orange", "San Diego", "Santa Barbara",
                "Ventura") ~ "South coast"
  )) %>%
  filter(!is.na(Region)) %>%
  mutate(Region = factor(Region,
                         levels = c("Northern", "Bay delta", 
                                    "Central", "South coast")))

# HUC-8 watersheds
huc8 <- st_read(
  here::here("01a_Raw_data", "HU_watersheds", "Shape", "WBDHU8.shp"),
  quiet = TRUE
)

# Wetland parcels
wetlands_focal <- st_read(
  here::here("01a_Raw_data", "Wetland_parcels", "HU8_18060015_Watershed", "HU8_18060015_Wetlands.shp")
) %>%
  filter(WETLAND_TY %in% c(
    "Estuarine and Marine Wetland",
    "Freshwater Emergent Wetland",
    "Freshwater Forested/Shrub Wetland",
    "Estuarine and Marine Deepwater"
  ))

# Ameriflux sites
data <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv")) %>%
  st_as_sf(coords = c("LOCATION_LONG", "LOCATION_LAT"), crs = 4326)


#### PROCESS SPATIAL DATA ####

# Restrict watersheds to California
huc8_ca <- huc8 %>%
  st_transform(st_crs(california)) %>%
  st_intersection(california)

# Focal HUC-8
focal_huc8 <- "18060015"

huc8_focal <- huc8_ca %>%
  filter(huc8 == focal_huc8)

# Transform to California Albers
ca_crs <- 3310

california <- st_transform(california, ca_crs)
huc8_ca <- st_transform(huc8_ca, ca_crs)
huc8_focal <- st_transform(huc8_focal, ca_crs)
wetlands_focal <- st_transform(wetlands_focal, ca_crs)
data <- st_transform(data, ca_crs)

# Sites within the focal HUC-8
data_focal <- data %>%
  st_filter(huc8_focal)

bbox <- st_bbox(data_focal)
bbox_all <- st_bbox(data)


#### PLOT CALIFORNIA MAP ####

p_ca <- ggplot() +
  geom_sf(data = california, fill = "grey98", color = "black", linewidth = 0.5) +
  geom_sf(data = counties, aes(fill = Region), color = NA, alpha = 0.7) +
  scale_fill_manual(
    values = c("#304541", "#99BD8A", "#DDDD9C", "#E4BB8E"),
    name = "CDFW Region"
  ) +
  geom_sf(data = california, fill = NA, color = "black", linewidth = 0.5) +
  geom_sf(data = huc8_ca, fill = NA, color = "grey60", linewidth = 0.05) +
  geom_sf(data = huc8_focal, fill = "#3322cc", color = "#3322cc",
          alpha = 0.2, linewidth = 1) +
  geom_sf(data = data, shape = 21, color = "white", fill = "red",
          size = 1.8, stroke = 0.4) +
  coord_sf(
    xlim = c(bbox_all["xmin"] - 100000, bbox_all["xmax"] + 100000),
    ylim = c(bbox_all["ymin"] - 100000, bbox_all["ymax"] + 100000),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.margin = margin(5, 5, 5, 5),
    panel.border = element_rect(fill = NA, color = "black", linewidth = 0.6)
  )


#### PLOT WETLAND INSET ####

p_wetland <- ggplot() +
  geom_sf(data = california, fill = "grey98", color = "black", linewidth = 1) +
  geom_sf(data = huc8_ca, fill = NA, color = "grey40", linewidth = 0.1) +
  geom_sf(
    data = wetlands_focal %>% 
      filter(WETLAND_TY != "Estuarine and Marine Deepwater"),
    aes(fill = WETLAND_TY), color = "black", linewidth = 0.01, alpha = 0.8
  ) +
  geom_sf(data = huc8_focal, fill = NA, color = "#3322cc",
          alpha = 0.2, linewidth = 1) +
  geom_sf(data = california, fill = NA, color = "black", linewidth = 1.5) +
  geom_sf(data = data, shape = 21, color = "white", fill = "red",
          size = 2.2, stroke = 0.4) +
  scale_fill_manual(
    name = "Wetland type",
    breaks = c(
      "Estuarine and Marine Wetland", "Freshwater Emergent Wetland",
      "Freshwater Forested/Shrub Wetland", "Lake", "Freshwater Pond",
      "Riverine", "Estuarine and Marine Deepwater"
    ),
    values = c("#3d7d6a", "#b6ccb6", "#4b5249", "#b4cad1",
               "#cce0e0", "#c1dce3", "#bdd6ff")
  ) +
  coord_sf(
    xlim = c(bbox["xmin"] - 50000, bbox["xmax"] + 40000),
    ylim = c(bbox["ymin"] - 50000, bbox["ymax"] + 60000),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.margin = margin(5, 5, 5, 5),
    panel.border = element_rect(fill = NA, color = "black", linewidth = 0.6),
    panel.background = element_rect(fill = "#bdd6ff")
  )


#### PLOT TOWER INSET ####

p_tower <- ggplot() +
  geom_sf(data = huc8_focal, fill = "grey95", color = "#3322cc",
          alpha = 0.2, linewidth = 1.5) +
  geom_sf(data = wetlands_focal, aes(fill = WETLAND_TY),
          color = "black", linewidth = 0.01) +
  geom_sf(data = huc8_focal, fill = NA, color = "#3322cc",
          alpha = 0.2, linewidth = 1.5) +
  geom_sf(data = california, fill = NA, color = "black", linewidth = 2) +
  geom_sf(data = data_focal, shape = 21, color = "white", fill = "red",
          size = 2.6, stroke = 0.4) +
  scale_fill_manual(
    name = "Wetland type",
    breaks = c(
      "Estuarine and Marine Wetland", "Freshwater Emergent Wetland",
      "Freshwater Forested/Shrub Wetland", "Lake", "Freshwater Pond",
      "Riverine", "Estuarine and Marine Deepwater"
    ),
    values = c("#3d7d6a", "#b6ccb6", "#4b5249", "#b4cad1",
               "#cce0e0", "#c1dce3", "#bdd6ff")
  ) +
  coord_sf(
    xlim = c(bbox["xmin"] - 4000, bbox["xmax"] + 1500),
    ylim = c(bbox["ymin"] - 500, bbox["ymax"] + 500),
    expand = FALSE
  ) +
  theme_void() +
  theme(
    plot.margin = margin(5, 5, 5, 5),
    panel.border = element_rect(fill = NA, color = "black", linewidth = 0.6)
  )


#### EXTRACT LEGEND ####

get_legend <- function(p) {
  gtable::gtable_filter(ggplotGrob(p), "guide-box")
}


#### COMBINE MAPS ####

final_map2 <- ggdraw() +
  draw_plot(
    p_ca + theme(legend.position = "none") + ggtitle("Management regions") +
      annotation_scale(location = "bl", width_hint = 0.5),
    x = 0, y = 0.25, width = 0.4, height = 0.75
  ) +
  draw_plot(
    p_wetland + theme(legend.position = "none") + ggtitle("HUC 8 watershed") +
      annotation_scale(location = "bl", width_hint = 0.5) +
      theme(plot.background = element_rect(fill = "white")),
    x = 0.29, y = 0.25, width = 0.4, height = 0.75
  ) +
  draw_plot(
    p_tower + theme(legend.position = "none") + ggtitle("Wetland parcels") +
      annotation_scale(location = "bl", width_hint = 0.5),
    x = 0.6, y = 0.25, width = 0.4, height = 0.75
  ) +
  draw_plot(
    get_legend(p_tower +
                 guides(fill = guide_legend(nrow = 2)) +
                 theme(legend.position = "bottom", 
                       legend.title.position = "top")),
    x = 0.42, y = 0.02, width = 0.5, height = 0.2
  ) +
  draw_plot(
    get_legend(p_ca +
                 guides(fill = guide_legend(nrow = 2)) +
                 theme(legend.position = "bottom", 
                       legend.title.position = "top")),
    x = 0.03, y = 0.02, width = 0.3, height = 0.2
  ) +
  theme(plot.background = element_rect(fill = "white", color = "white"))

ggsave(plot = final_map2, here::here("03_Figures", "Concept_map.png"),
       width = 7, height = 3.5)
