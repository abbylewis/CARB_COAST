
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
  data %>% ggplot(
    aes(
      x = Date,
      y = Variable
    )
  ) +
    scale_y_discrete(drop = FALSE) +
    geom_point(aes(color = present_continuous),
      shape = "|",
      data = . %>% filter(present_continuous == "present")
    ) +
    geom_point(aes(color = present_continuous),
      shape = "|",
      data = . %>% filter(present_continuous == "not present")
    ) +
    geom_point(aes(color = "present (discrete)"),
      data = . %>% filter(present_discrete == "present")
    ) +
    facet_wrap(
      ~SITE_ID,
      scales = "free_x", space = "free_x"
    ) +
    scale_x_date(date_breaks = "2 years", date_labels = "%Y") +
    scale_color_manual(
      values = c("black", "lightblue", "red"),
      name = "Data presence"
    ) +
    theme_asl +
    guides(
      color = guide_legend(
        override.aes = list(
          shape = c(15, 15, 19),
          size = 2
        )
      )
    ) +
    theme(axis.title.y = element_blank())
}


#### GENERATE PLOTS ####

p1 <- plot_group(final %>% filter(group == "group1")) +
  theme(axis.title.x = element_blank())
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
