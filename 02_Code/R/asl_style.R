library(ggplot2)

# Theme for all plots
theme_asl <- egg::theme_article() +
  theme(
    panel.grid.major = element_line(color = "grey93", linewidth = 0.5),
    panel.grid.minor = element_line(color = "grey95", linewidth = 0.25),
    legend.position = "bottom",
    legend.title.position = "top",
    plot.background = element_rect(fill = "white"),
    legend.text = element_text(size = 8),
    legend.key.spacing.y = unit(0, "cm"),
    legend.key.spacing.x = unit(0.5, "cm"),
    legend.justification = "left",
    legend.location = "plot"
  )

panel_theme <- theme(
  plot.margin = margin(0.1, 1, 0.1, 1, unit = "mm")
)
top_theme <- theme(
  axis.text.x = element_blank(),
  axis.ticks.x = element_blank()
)
