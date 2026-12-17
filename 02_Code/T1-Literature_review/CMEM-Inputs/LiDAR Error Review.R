# DEM error review
library(readxl)
library(tidyverse)

lidar_error <- read_xlsx("01a_Raw_data/RTK_error/RTK_LiDAR_ME_Review_170425.xlsx") %>% 
  filter(complete.cases(Site)) %>% 
  select(Site, RMSE, ME) %>% 
  pivot_longer(-c(Site))

ggplot(lidar_error, aes(x = value)) +
  facet_wrap(.~name) +
  geom_density() +
  geom_rug() +
  xlab("LiDAR-based elevation error metric (m)") +
  theme_minimal()

ggsave("figs/RTK Error Metrics.jpg", width = 6, height = 4)


