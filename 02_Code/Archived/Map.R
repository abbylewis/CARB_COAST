library(tidyverse)
library(rnaturalearth)
library(rnaturalearthdata)
# remotes::install_github("ropensci/rnaturalearthhires")
library(rnaturalearthhires)
library(ggspatial) # annotation_scale()
library(lwgeom) # st_transform_proj()
library(sf)
library(cowplot) # ggdraw()

data <- read_csv(here::here("01b_Compiled_data", "Ameriflux_metadata.csv")) %>%
  st_as_sf(coords = c("LOCATION_LONG", "LOCATION_LAT"), crs = 4326)

# USA
usa_states <- st_as_sf(maps::map("state", fill = TRUE, plot = FALSE))
bbox_coords <- st_bbox(c(
  xmin = -125, ymin = 32,
  xmax = -114, ymax = 43
))
bbox_polygon <- st_as_sf(st_as_sfc(st_bbox(bbox_coords)), crs = 4326)

ggplot(usa_states) +
  geom_sf(fill = NA, size = 0.125) +
  geom_sf(
    data = data,
    shape = 21, color = "white", fill = "blue",
    size = 2, alpha = .5, stroke = .4
  ) +
  coord_sf(
    xlim = st_bbox(bbox_polygon)[c(1, 3)],
    ylim = st_bbox(bbox_polygon)[c(2, 4)],
    expand = FALSE,
  ) +
  # geom_sf_label(data = data,
  #           aes(label = SITE_ID))+
  theme(
    plot.margin = ggplot2::margin(0, 0, 0, 0, "cm"),
    plot.background = element_rect(fill = "white"),
    legend.position = "bottom",
    legend.title = element_blank(),
    legend.margin = ggplot2::margin(-0.5, 0, 0, 0, "cm"),
    legend.spacing.x = unit(0, "mm"),
    legend.key.spacing.x = unit(0, "mm"),
    legend.spacing.y = unit(0, "mm"),
    legend.text = element_text(margin = ggplot2::margin(l = 0)),
    axis.title.x = element_blank(),
    axis.title.y = element_blank(),
    axis.ticks.x = element_blank(),
    axis.text.x = element_blank(),
    axis.ticks.y = element_blank(),
    axis.text.y = element_blank(),
    panel.background = element_rect(fill = "white"),
    panel.grid = element_blank()
  ) +
  annotation_scale(location = "br", width_hint = 0.3, height = unit(0.1, "cm")) +
  theme(
    legend.position = "none",
    panel.border = element_rect(colour = "black", fill = NA, linewidth = 0.7)
  )
