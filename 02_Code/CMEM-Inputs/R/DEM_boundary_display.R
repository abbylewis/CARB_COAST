# Read in rasters for elevation
library(terra)
library(sf)
library(tidyverse)
library(sp)

# Create terra 
dem_list <- list.files("/Volumes/LaCie/COMPASS_hydrology/dem", 
                       full.names = T, 
                       pattern ="*.tif$") 
CA_dems <- dem_list[grepl("CA_", dem_list)]

dem_polys <- lapply(1:length(CA_dems), function(i, rast_list = CA_dems) { 
  f = rast_list[[i]]
  p <- as.polygons(ext(rast(f))) %>% 
    st_as_sf() %>% 
    mutate(raster_name = rev(str_split(f[[1]], "/")[[1]])[1],
           i = i)
  
}) 

dem_polys_sf <- bind_rows(dem_polys) %>% 
  # st_as_sf() %>% 
  st_set_crs(st_crs(rast(dem_list[1]))) 

sites_aea <- st_transform(dem_polys_sf, crs = "+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0") %>% 
  mutate(lab = "DEM boundaries")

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
  geom_sf(data = sites_aea, 
             aes(color = lab),
             size=5,
          lwd=2,
          fill = NA
          ) +
  # scale_shape_manual(values=24) +
  scale_color_manual(values = "blue") +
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
ggsave("figs/DEM Boundaries.jpg", height = 7, width = 4.25)



