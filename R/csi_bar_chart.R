
#' Common Safety Indicators Bar Chart
#'
#' A bar chart with no y-axis and selected values using a highlight fill.
#' @inheritParams bar_chart
#' @param highlight_countries Character vector of countries to display in the highlight colour.
#' @param exclude_countries Character vectors of countries to exclude from graph.
#' @param main_bar_colour Colour hexcode for the bars
#' @param highlight_bar_colour Colour hexcode for the highlighted country bars.
csi_bar_chart <- function(
    data,
    filename,
    path = NULL,
    chart_width = 6.7,
    chart_height = 3.567,
    highlight_countries = c("GB"),
    exclude_countries = NULL,
    main_bar_colour = "#253268",
    highlight_bar_colour = "#D8730F"
  ) {
  # Check input parameters
  assert_chart_params(
    data, filename, path, chart_width, chart_height
  )
  assertthat::assert_that(
    assertthat::is.string(main_bar_colour),
    assertthat::is.string(highlight_bar_colour),
    msg = "Main and highlight colours can only be single value hexcodes"
  )
  assertthat::assert_that(
    is.character(highlight_countries) | is.null(highlight_countries),
    is.character(exclude_countries) | is.null(exclude_countries),
    msg = "Highlighted and excluded countries need to be character vectors or NULL"
  )

  data <- data[,c(1,2)]
  names(data)[1] <- "country"
  names(data)[2] <- "value"

  plot_data <- data %>%
    dplyr::filter(! .data$country %in% exclude_countries) %>%
    dplyr::mutate(
      highlight = .data$country %in% highlight_countries
    )

  highlight_colours <- c(
    `TRUE` = highlight_bar_colour,
    `FALSE` = main_bar_colour
  )

  showtext::showtext_auto()

  bplt <- ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x =  stats::reorder(.data$country, .data$value),
      y = .data$value,
      fill = .data$highlight)
  ) +
    ggplot2::geom_col() +
    ggplot2::guides(fill = "none") +
    ggplot2::scale_fill_manual(values = highlight_colours) +
    ggplot2::scale_y_continuous(
      name = NULL,
      expand = c(0,0),
      limits = c(0, NA)
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      plot.margin = ggplot2::margin(l = 5, t = 5, r = 5),
      text = ggplot2::element_text(
        family = .text_font_family,
        size = .text_font_size * ggplot2::.pt
      ),
      axis.text = ggplot2::element_text(
        size = ggplot2::rel(0.8), # Reduce country label font size
        colour = .plot_axis_text_colour
      ),
      axis.ticks.x = ggplot2::element_blank(), # No x-axis ticks
      axis.title.x = ggplot2::element_blank(), # No x-axis title
      axis.line.x = ggplot2::element_line(colour = "black"),
      # Remove legend background
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      # Remove y axis
      axis.title.y = ggplot2::element_blank(),
      axis.text.y = ggplot2::element_blank(),
      axis.ticks.y = ggplot2::element_blank(),
      axis.line.y = ggplot2::element_blank(),
      # Remove grid lines
      panel.grid.major = ggplot2::element_blank(),
      panel.grid.minor = ggplot2::element_blank()
    )

  ggplot2::ggsave(
    filename = filename,
    plot = bplt,
    path = path,
    width = chart_width,
    height = chart_height,
    units = .plot_device_units,
    device = "png",
    dpi = .plot_png_dpi
  )
}
