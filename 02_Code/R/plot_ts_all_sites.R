#### PLOT FUNCTION ####

plot_ts_all_sites <- function(data, dates, variable, ylab,
                          metadata = NULL,
                          usgs_label = FALSE,
                          point = FALSE,
                          zero_line = FALSE,
                          usgs_backup = NULL) {
  
  if(usgs_label){
    metadata <- metadata %>%
      mutate(USGS_CODE = ifelse(SITE_ID %in% usgs_backup,
                                USGS_CODE_BACKUP,
                                USGS_CODE))
  }
  
  p <- ggplot(data) +
    
    # Shade periods outside the calibration/validation period
    geom_rect(
      aes(
        xmin = -Inf,
        xmax = start_date,
        ymin = -Inf,
        ymax = Inf
      ),
      fill = "grey80",
      alpha = 0.8,
      data = dates
    ) +
    
    geom_rect(
      aes(
        xmin = end_date,
        xmax = Inf,
        ymin = -Inf,
        ymax = Inf
      ),
      fill = "grey80",
      alpha = 0.8,
      data = dates
    )
  
  # Optional zero line
  if (zero_line) {
    p <- p +
      geom_hline(
        yintercept = 0,
        color = "grey50",
        linewidth = 0.5
      )
  }
  
  # Line or point data
  if (point) {
    p <- p +
      geom_point(
        aes(
          x = Date,
          y = .data[[variable]]
        ),
        size = 0.5
      )
  } else {
    p <- p +
      geom_line(
        aes(
          x = Date,
          y = .data[[variable]]
        )
      )
  }
  
  # Optional USGS station label
  if (usgs_label) {
    p <- p +
      geom_label(
        aes(
          x = -Inf,
          y = Inf,
          label = USGS_CODE
        ),
        hjust = 0,
        vjust = 1,
        data = metadata,
        size = 2.8,
        alpha = 0.6
      )
  }
  
  p +
    ylab(ylab) +
    theme_asl +
    scale_x_date(
      breaks = as.Date(c(
        "2013-01-01",
        "2019-01-01",
        "2025-01-01"
      )),
      date_labels = "%Y"
    ) +
    facet_wrap(
      ~SITE_ID,
      ncol = 2,
      drop = FALSE
    ) +
    theme(
      axis.title.x = element_blank()
    )
}
