# Cores Figures
library(tidyverse)
library(sf)

cores <- read_csv("https://raw.githubusercontent.com/Smithsonian/CCN-Data-Library/refs/heads/develop/data/CCN_synthesis/CCN_cores.csv",
                  guess_max = 100000)

depths <- read_csv("https://raw.githubusercontent.com/Smithsonian/CCN-Data-Library/refs/heads/develop/data/CCN_synthesis/CCN_depthseries.csv",
                   guess_max = 100000)

huc8 <- st_read("01a_Raw_data/HU_watersheds/Shape/WBDHU8.shp") %>% 
  st_transform("WGS84")

ca_cores <- cores %>% 
  filter(admin_division == "California") %>% 
  filter(complete.cases(latitude, longitude)) %>% 
  st_as_sf(coords = c("longitude", "latitude"), crs = "WGS84", remove=F) %>% 
  st_join(huc8) %>% 
  st_transform(crs = "+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0") %>% 
  mutate(    x = st_coordinates(.)[, "X"],
             y = st_coordinates(.)[, "Y"]) %>% 
  mutate(dating_present = ifelse(!is.na(dates_qual_code), "dating information present", "carbon data only")) %>% 
  filter(! habitat %in% c("mudflat", "seagrass"))

numeber_w_navd88 <- ca_cores %>% 
  group_by(elevation_method, elevation_datum) %>% 
  summarise(n = n())

dating_info <- ca_cores %>% 
  group_by(dating_present) %>% 
  summarise(n = n())

(numeber_w_navd88)

b <- st_bbox(ca_cores)

map_figure2 <- ggplot(map.na.sf.aea) + 
  geom_sf(color="black", size=0.25, fill="grey") +
  geom_point(data = ca_cores, 
             aes(x=x, y=y,
                 shape = dating_present, color = dating_present),
             size=5) +
  scale_shape_manual(values=c(4, 1)) +
  scale_color_manual(values = c("darkblue", "goldenrod")) +
  ylab(NULL) +
  xlab(NULL) +
  coord_sf(xlim = c(b["xmin"]-50000, b["xmax"]), ylim = c(b["ymin"], b["ymax"]),
           crs="+proj=aea +ellps=WGS84 +lat_1=29.5 +lat_2=45.5 +lon_0=-96 +x_0=0 +y_0=0") +
  theme_minimal() +
  theme(
    # legend.position = c(0.45,0.65),
    legend.spacing.y = unit(0.05, "cm"),
    legend.margin = margin(0,0,0,0, unit="cm"),
    legend.title = element_blank()
  )

(map_figure2)
ggsave("figs/Core map.jpg", height = 7, width = 4.25)

CA_depths <- depths %>% 
  semi_join(ca_cores) %>% 
  left_join(ca_cores)

ggplot(CA_depths, aes(x = depth_max, y = fraction_organic_matter)) +
  geom_point(color = "darkgrey") +
  facet_wrap(.~reorder(name, y, median), scale = "free") +
  geom_smooth() +
  scale_y_continuous(labels = \(x) sprintf("%.2f", x)) +
  xlim(c(0,100)) +
  theme_minimal() +
  xlab("Sample depth maximum (cm)") +
  ylab("Organic matter content (fraction)") 

ggsave("figs/OM Content w Depth.jpg", height = 7, width = 7)

ggplot(CA_depths, aes(x = fraction_organic_matter, y = dry_bulk_density)) +
  geom_point(color = "black", alpha = 0.2, size = 2) +
  scale_y_continuous(labels = \(x) sprintf("%.2f", x)) +
  theme_minimal() +
  ylab("Dry bulk density (g/cm^3)") +
  xlab("Organic matter content (fraction)") 

ggsave("figs/OM and BD.jpg", height = 4.25, width = 4.25)

convertToBqPerKg <- function(value, unit) {
  
  output_value <- case_when(unit %in% c("microcuriesPerGram") ~ 
                              # 1 microcurie = 37000 Bq, 1000 g = 1 kg
                              value * 1000 * 37000,
                            unit %in% c("disintegrationsPerMinutePerGram") ~
                              # * 1 dpm / 0.0166666667 Bq * 1000 g / 1kg
                              value * 0.0166666667 * 1000,
                            unit %in% c("becquerelsPerGram") ~ 
                              value * 1000,
                            unit %in% c("picocuriesPerGram") ~
                              # * 0.037 Bq / 1 pC * 1000g / 1 kg
                              value * 0.037 * 1000,
                            .default = value)
  
}

CA_depths_210pb <- CA_depths %>% 
  group_by(study_id, site_id, core_id) %>% 
  mutate(pb_n_1 = sum(!is.na(excess_pb210_activity)),
         pb_n_2 = sum(!is.na(total_pb210_activity)),
         excess_pb210_activity = ifelse(pb_n_2>0, NA, excess_pb210_activity),
         pb_n = pmax(pb_n_1, pb_n_2)
  ) %>% 
  filter(pb_n >= 8) %>% 
  ungroup() %>% 
  select(study_id, site_id, core_id, depth_min, depth_max, excess_pb210_activity:bi214_unit, y, name) %>%
  mutate( excess_pb210_activity = convertToBqPerKg(excess_pb210_activity, pb210_unit),
          excess_pb210_activity_se = convertToBqPerKg(excess_pb210_activity_se, pb210_unit),
          total_pb210_activity = convertToBqPerKg(total_pb210_activity, pb210_unit),
          total_pb210_activity_se = convertToBqPerKg(total_pb210_activity_se, pb210_unit),
          ra226_activity = convertToBqPerKg(ra226_activity, ra226_unit),
          ra226_activity_se = convertToBqPerKg(ra226_activity_se, ra226_unit),
          pb214_activity = convertToBqPerKg(pb214_activity, pb214_unit),
          pb214_activity_se = convertToBqPerKg(pb214_activity_se, pb214_unit),
          bi214_activity = convertToBqPerKg(bi214_activity, bi214_unit),
          bi214_activity_se = convertToBqPerKg(bi214_activity_se, bi214_unit)) %>% 
  select(-matches("_unit$")) %>% 
  # rename_with(
  #   ~ paste0(.x, "_value"),
  #   .cols = c(excess_pb210_activity, total_pb210_activity, ra226_activity, pb214_activity, bi214_activity)
  # ) %>%
  pivot_longer(
    cols = matches("_(activity|activity_se)$"),
    names_to = c("variable", ".value"),
    names_pattern = "^(.*)_(activity_se|activity)$"
  ) %>% 
  # filter(complete.cases(.)) %>% 
  mutate(depth_med = (depth_min+depth_max)/2) %>% 
  filter(complete.cases(activity)) 

ggplot(CA_depths_210pb, aes(x = depth_med, y = activity, color = variable)) +
  geom_point(alpha=0.66) +
  geom_segment(aes(y = activity-activity_se, yend=activity+activity_se), alpha=0.66) +
  geom_segment(aes(x = depth_min, xend=depth_max), alpha=0.66) +
  geom_line(aes(group=paste(core_id, variable)), alpha=0.66) +
  facet_wrap(.~reorder(name, y, median), scale="free") +
  scale_x_reverse() +
  coord_flip() +
  ylab("Radioactivity (Bq/kg)") +
  xlab("Depth (cm)") +
  theme_minimal() +
  theme(
    strip.text = element_text(size = 8),
    legend.position = "bottom",
    legend.title = element_blank()
  )

ggsave("figs/Pb210 Profiles.jpg", height = 7, width = 7)

