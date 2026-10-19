#### PLOT USGS DRIVERS ####
usgs_metadata <- metadata %>%
  group_by(USGS_CODE) %>%
  summarize(label = paste0(
    "<b>",
    unique(USGS_CODE), "</b><br>",
    paste0(unique(SITE_ID), collapse = "<br>")
  ))

for_USGS_plots <- comb %>%
  left_join(metadata) %>%
  group_by(USGS_CODE, Date) %>%
  summarize(
    across(
      contains("USGS"),
      ~ unique(.x)
    )
  ) %>%
  left_join(usgs_metadata)

gage <- for_USGS_plots %>%
  ggplot() +
  geom_line(aes(x = Date, y = GageHeight_ft_USGS)) +
  ylab(expression(Gage ~ height ~ (ft))) +
  theme_asl +
  scale_x_date(
    breaks = as.Date(c("2013-01-01", "2019-01-01", "2025-01-01")),
    date_labels = "%Y"
  ) +
  facet_wrap(~label, ncol = 2, drop = F) +
  theme(
    axis.title.x = element_blank(),
    strip.text = ggtext::element_markdown()
  )

sal <- for_USGS_plots %>%
  ggplot() +
  geom_line(aes(x = Date, y = Salinity_ppt_USGS)) +
  ylab(expression(Salinity ~ (ppt))) +
  theme_asl +
  scale_x_date(
    breaks = as.Date(c("2013-01-01", "2019-01-01", "2025-01-01")),
    date_labels = "%Y"
  ) +
  facet_wrap(~label, ncol = 2, drop = F) +
  theme(
    axis.title.x = element_blank(),
    strip.text = ggtext::element_markdown()
  )

sp_cond <- for_USGS_plots %>%
  ggplot() +
  geom_line(aes(x = Date, y = SpCond_uS_cm_USGS)) +
  ylab(expression(Specific ~ conductivity ~ (µS ~ cm^-1))) +
  theme_asl +
  scale_x_date(
    breaks = as.Date(c("2013-01-01", "2019-01-01", "2025-01-01")),
    date_labels = "%Y"
  ) +
  facet_wrap(~label, ncol = 2, drop = F) +
  theme(
    axis.title.x = element_blank(),
    strip.text = ggtext::element_markdown()
  )

no3 <- for_USGS_plots %>%
  ggplot() +
  geom_point(aes(x = Date, y = Nitrate_mgL_USGS), size = 0.5) +
  ylab(expression(Nitrate ~ (mg ~ L^-1))) +
  theme_asl +
  scale_x_date(
    breaks = as.Date(c("2013-01-01", "2019-01-01", "2025-01-01")),
    date_labels = "%Y"
  ) +
  facet_wrap(~label, ncol = 2, drop = F) +
  theme(
    axis.title.x = element_blank(),
    strip.text = ggtext::element_markdown()
  )

usgs_driver_fig <- patchwork::wrap_plots(gage, sal, sp_cond, no3, nrow = 1)

ggsave(
  plot = usgs_driver_fig, here::here("03_Figures", "USGS_driver_fig.png"),
  width = 10, height = 6
)