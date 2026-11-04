BIKE_PINK   <- "deeppink"
BIKE_PURPLE <- "purple4"

# classic theme with a centered title
theme_bike <- function() {
  ggplot2::theme_classic() +
    ggplot2::theme(plot.title = ggplot2::element_text(hjust = 0.5))
}

# rentals against one numeric column. smooth = TRUE adds a loess curve so the shape of the relationship is easier to see
plot_rentals_vs <- function(data, x, xlab, title, smooth = TRUE, alpha = 0.3) {
  p <- ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data[[x]], y = rented_bike_count)
  ) +
    ggplot2::geom_point(color = BIKE_PINK, alpha = alpha)

  if (smooth) {
    p <- p + ggplot2::geom_smooth(
      method = "loess", formula = y ~ x, color = BIKE_PURPLE, se = FALSE
    )
  }

  p +
    ggplot2::labs(x = xlab, y = "Bikes rented", title = title) +
    theme_bike()
}

# boxplot of rentals for each level of a categorical column
plot_rentals_by <- function(data, x, xlab, title) {
  ggplot2::ggplot(
    data,
    ggplot2::aes(x = .data[[x]], y = rented_bike_count)
  ) +
    ggplot2::geom_boxplot(fill = "plum", color = "black") +
    ggplot2::labs(x = xlab, y = "Bikes rented", title = title) +
    theme_bike()
}

# count, mean and median of rentals for each level of a grouping column
summarize_rentals_by <- function(data, group) {
  data |>
    dplyr::group_by(dplyr::across(dplyr::all_of(group))) |>
    dplyr::summarise(
      observations = dplyr::n(),
      mean_rentals = mean(rented_bike_count),
      median_rentals = stats::median(rented_bike_count),
      .groups = "drop"
    )
}

# saves a plot to outputs/figures and hands it back, so the same pipeline
save_plot <- function(plot, name, width = 7, height = 4.5) {
  dir.create(PATHS$figures, recursive = TRUE, showWarnings = FALSE)

  ggplot2::ggsave(
    filename = file.path(PATHS$figures, paste0(name, ".png")),
    plot = plot,
    width = width,
    height = height,
    dpi = 150
  )

  plot
}