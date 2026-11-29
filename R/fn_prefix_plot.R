#' Shared Custom Theme for Plots
#' @param x_angle Rotation of X-axis tick labels in degrees.
#' @keywords internal
theme_general <- function(x_angle = 0) {
  ggplot2::theme(
    text = ggplot2::element_text(size = 15),
    axis.text.x = ggplot2::element_text(
      color = "#333333", angle = x_angle, hjust = if (x_angle == 0) 0.5 else 1, vjust = 1
    ),
    axis.text.y = ggplot2::element_text(color = "#333333"),
    strip.background = ggplot2::element_rect(
      colour = "#333333",
      fill = "#e6b950",
      linewidth = 1,
      linetype = "solid"
    ),
    strip.text = ggplot2::element_text(colour = "#333333"),
    axis.line.x.bottom = ggplot2::element_line(colour = "#333333"),
    axis.line.y.left = ggplot2::element_line(colour = "#333333"),
    axis.title.x = ggplot2::element_text(colour = "#333333"),
    axis.title.y = ggplot2::element_text(colour = "#333333"),
    legend.background = ggplot2::element_rect(
      colour = "#333333",
      fill = "white"
    ),
    legend.text = ggplot2::element_text(colour = "#333333"),
    legend.title = ggplot2::element_text(colour = "#333333")
  )
}

# Axis labels abbreviate magnitudes without rescaling observations or tooltips.
plot_axis_number_labels <- function(x) {
  vapply(x, function(value) {
    if (is.na(value)) return(NA_character_)
    magnitude <- abs(value)
    if (magnitude >= 1e9) {
      return(format(value, scientific = TRUE, trim = TRUE, digits = 7))
    }
    if (magnitude >= 1e6) return(sprintf("%.1fM", value / 1e6))
    if (magnitude >= 1e4) return(sprintf("%.1fK", value / 1e3))
    format(value, scientific = FALSE, trim = TRUE)
  }, character(1), USE.NAMES = FALSE)
}

# Keep the original palette assignments when a legend hides earlier groups.
plot_selected_group_scales <- function(plot, data, column, groups) {
  if (is.null(groups) || is.null(column) || !column %in% names(data)) return(plot)
  for (aesthetic in c("colour", "fill")) {
    scale <- plot$scales$get_scales(aesthetic)
    if (!is.null(scale)) {
      scale$limits <- levels(data[[column]])
      scale$breaks <- intersect(scale$limits, groups)
    }
  }
  plot
}

# Count observations, not factor levels retained from the original upload.
plot_group_limit_message <- function(data, groups) {
  source_groups <- attr(data, "general_source_groups")
  counts <- vapply(groups, function(column) {
    values <- source_groups[[column]]
    if (is.null(values)) values <- data[[column]]
    length(unique(stats::na.omit(as.character(values))))
  }, integer(1))
  if (!length(counts) || max(counts) <= 20L) return(NULL)
  paste0(
    "This view has ", max(counts), " groups; graphs show up to 20.\n",
    "Use filters on Home to select fewer groups,\n",
    "or explore the results in table view."
  )
}

# A message plot also keeps image/PDF downloads useful without building a legend.
plot_group_limit_notice <- function(message) {
  plot <- ggplot2::ggplot(data.frame(x = 0, y = 0), ggplot2::aes(x, y)) +
    ggplot2::geom_blank() + ggplot2::labs(title = message) +
    ggplot2::theme_void(base_size = 14) +
    ggplot2::theme(
      plot.title = ggplot2::element_text(hjust = 0.5, lineheight = 1.3, colour = "#333333"),
      plot.background = ggplot2::element_rect(fill = "white", colour = NA)
    )
  attr(plot, "general_plot_message") <- message
  plot
}

# Plotly titles do not wrap like static ggplot titles. Display notices as plain
# annotations, with no axes, hover values or graph toolbar.
plotly_general <- function(plot, ...) {
  message <- attr(plot, "general_plot_message")
  if (is.null(message)) return(plotly::ggplotly(plot, ...))
  plotly::plot_ly(type = "scatter", mode = "markers", visible = FALSE) |>
    plotly::layout(
      xaxis = list(visible = FALSE), yaxis = list(visible = FALSE),
      annotations = list(list(
        x = 0.5, y = 0.5, xref = "paper", yref = "paper", showarrow = FALSE,
        text = gsub("\n", "<br>", message, fixed = TRUE), align = "center",
        font = list(size = 15, color = "#333333")
      ))
    ) |>
    plotly::config(displayModeBar = FALSE)
}

#' Shared palette for General plots
#' @keywords internal
general_palette <- function() {
  c(
    "#333333",
    "#17a2b8",
    "#eb8596",
    "#5c6b3c",
    "#d32f2f",
    "#e6b950",
    "#e0e0e0",
    "#90caf9",
    "#8e24aa",
    "#fcbb69",
    "#fdd835",
    "#1e88e5",
    "#bdbdbd",
    "#5e35b1",
    "#ff7043",
    "#00bfa5",
    "#ff4081",
    "#3949ab",
    "#f44336",
    "#c2185b",
    "#7b1fa2",
    "#512da8",
    "#303f9f",
    "#0288d1",
    "#0097a7",
    "#00796b",
    "#388e3c",
    "#689f38",
    "#afb42b",
    "#f57c00",
    # Preserve existing assignments while allowing modestly larger group sets.
    grDevices::hcl.colors(18, palette = "Dark 3")
  )
}

#' Shared colour scale for General plots
#' @keywords internal
scale_colour_general <- function(...) {
  ggplot2::scale_colour_manual(values = general_palette(), ...)
}

#' Shared fill scale for General plots
#' @keywords internal
scale_fill_general <- function(...) {
  ggplot2::scale_fill_manual(values = general_palette(), ...)
}

#' Shared x-axis breaks for time-based plots
#' @keywords internal
plot_time_breaks <- function(df, time_var, time_in) {
  data_time_tick_labels(df[[time_var]], time_in)
}

#' Shared x scale for time-based plots
#' @keywords internal
scale_x_time_general <- function(df, time_var, time_in) {
  x_breaks <- plot_time_breaks(df, time_var, time_in)

  if (!length(x_breaks)) {
    return(NULL)
  }
  if (inherits(df[[time_var]], "yearqtr")) {
    axis <- data_time_axis(df[[time_var]], time_in)
    return(ggplot2::scale_x_continuous(breaks = axis$breaks, labels = axis$labels))
  }
  if (is.numeric(df[[time_var]])) {
    return(ggplot2::scale_x_continuous(breaks = as.numeric(x_breaks), labels = x_breaks))
  }
  ggplot2::scale_x_discrete(breaks = x_breaks)
}
