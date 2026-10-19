
#### DETAILS ####
# Written by Abby Lewis
# Fall 2026


#### LOAD PACKAGES ####

library(tidyverse)
source(here::here("02_Code", "R", "asl_style.R"))


#### LOAD DATA ####

final <- readRDS(
  here::here("01b_Compiled_Data", "calibration_validation_data_presence_filled.rds"))


#### DEFINE PLOTTING FUNCTION ####

plot_group <- function(data) {
  data %>% ggplot() +
    scale_y_discrete(drop = FALSE) +
    #geom_rect(aes(ymax = ymax, ymin = ymin, xmax = xmax, xmin = xmin), 
    #          data = data.frame(ymax = 0.5, ymin = 1.5, xmax = Inf, xmin = -Inf),
    #          fill = "grey40", color = "grey70", alpha = 0.1) +
    #geom_rect(aes(ymax = ymax, ymin = ymin, xmax = xmax, xmin = xmin), 
    #          data = data.frame(ymax = 4.5, ymin = 6.5, xmax = Inf, xmin = -Inf), 
    #          fill = "grey40", color = "grey70", alpha = 0.1) +
    #geom_rect(aes(ymax = ymax, ymin = ymin, xmax = xmax, xmin = xmin), 
    #          data = data.frame(ymax = 8.5, ymin = 9.5, xmax = Inf, xmin = -Inf), 
    #          fill = "grey40", color = "grey70", alpha = 0.1) +
    geom_point(aes(color = Var_type, x = Date, y = Variable),
               shape = "|",
               data = . %>% filter(present_continuous == "present"),
               show.legend = F
    ) +
    geom_point(aes(x = Date, y = Variable),
               shape = "|", color = "black",
               data = . %>% filter(present_continuous == "not present")
    ) +
    geom_point(aes(fill = Var_type, x = Date, y = Variable),
               shape = 21, show.legend = F, stroke = 0.1, size = 1.5,
               data = . %>% filter(present_discrete == "present")
    ) +
    facet_wrap(
      ~SITE_ID,
      scales = "free_x", space = "free_x"
    ) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    scale_color_manual(
      values = c("#EFC481", "#F2D373", "#A5CCEE", "#F1B6BE", "#BF9989", "#DABEA7"),
      name = "Data presence"
    ) +
    scale_fill_manual(
      values = c("#EFC481", "#F2D373", "#A5CCEE", "#F1B6BE", "#BF9989", "#DABEA7"),
      name = "Data presence"
    ) +
    theme_asl +
    theme(axis.title.y = element_blank(),
          legend.position = "none")
}


#### GENERATE PLOTS ####

p1 <- plot_group(final %>% filter(group == "group1")) +
  theme(axis.title.x = element_blank())
p1
p2 <- plot_group(final %>% filter(group == "group2")) +
  theme(axis.title.x = element_blank())
p3 <- plot_group(final %>% filter(group == "group3"))


#### COMBINE AND SAVE ####

final_comb <- ggpubr::ggarrange(p1, p2, p3,
  ncol = 1, common.legend = T, legend = "bottom")
final_comb

ggsave(
  plot = final_comb,
  file = here::here("03_Figures", "data_presence.png"),
  width = 9, height = 7
)
