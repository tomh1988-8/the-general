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

#' Create the ggplot object for Tab 10
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_line_single_variable <- function(
  df,
  time_var,
  num_var,
  time_in,
  y_min = NA_real_,
  y_max = NA_real_
) {
  TimeSym <- rlang::sym(time_var)
  grouped <- "Category" %in% names(df)

  plt <- if (grouped) {
    ggplot2::ggplot(
      df,
      ggplot2::aes(
        x = !!TimeSym,
        y = Mean,
        group = Category,
        colour = Category
      )
    ) +
      ggplot2::geom_line(linewidth = 0.75) +
      ggplot2::geom_point() +
      scale_colour_general()
  } else {
    ggplot2::ggplot(df, ggplot2::aes(x = !!TimeSym, y = Mean)) +
      ggplot2::geom_line(
        group = 1,
        linewidth = 0.75,
        colour = "#333333"
      ) +
      ggplot2::geom_point(colour = "#333333")
  }

  x_scale <- scale_x_time_general(df, time_var, time_in)
  if (!is.null(x_scale)) {
    plt <- plt + x_scale
  }

  if (!is.na(y_min) || !is.na(y_max)) {
    data_limits <- range(df$Mean, na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt +
    ggplot2::theme_bw() +
    theme_general() +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::ylab(num_var)
}

#' Build the ggplot for Tab 11 (grouped line chart)
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_grouped_lines <- function(
  df,
  time_var,
  group_var,
  num_var,
  time_in,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, group_var)
  if (!is.null(message)) return(plot_group_limit_notice(message))
  TimeSym <- rlang::sym(time_var)
  GroupSym <- rlang::sym(group_var)

  gp <- ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = !!TimeSym,
      y = Mean,
      group = !!GroupSym,
      colour = !!GroupSym
    )
  ) +
    ggplot2::geom_line(linewidth = 0.75) +
    ggplot2::geom_point() +
    ggplot2::theme_classic() +
    theme_general() +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    scale_colour_general() +
    ggplot2::ylab(num_var)

  x_scale <- scale_x_time_general(df, time_var, time_in)
  if (!is.null(x_scale)) {
    gp <- gp + x_scale
  }

  if (!is.na(y_min) || !is.na(y_max)) {
    data_limits <- range(df$Mean, na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      gp <- gp + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  gp
}

#' Build the ggplot bar chart for Tab 12
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_simple_bar <- function(
  df,
  group_var,
  num_var,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, group_var)
  if (!is.null(message)) return(plot_group_limit_notice(message))
  GroupSym <- rlang::sym(group_var)

  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!GroupSym, y = Mean, fill = !!GroupSym)
  ) +
    ggplot2::geom_bar(
      stat = "identity",
      colour = "#333333",
      linewidth = 0.75
    ) +
    scale_fill_general() +
    ggplot2::theme_classic() +
    theme_general(x_angle = 45) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::ylab(num_var)

  if (!is.na(y_min) || !is.na(y_max)) {
    data_limits <- range(df$Mean, na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build the stacked-bar ggplot for Tab 13
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_stacked_bar <- function(
  df,
  group1_var,
  group2_var,
  num_var,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, c(group1_var, group2_var))
  if (!is.null(message)) return(plot_group_limit_notice(message))
  G1Sym <- rlang::sym(group1_var)
  G2Sym <- rlang::sym(group2_var)

  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!G1Sym, y = Mean, fill = !!G2Sym)
  ) +
    ggplot2::geom_bar(
      stat = "identity",
      colour = "#333333",
      linewidth = 0.75
    ) +
    scale_fill_general() +
    ggplot2::theme_classic() +
    theme_general(x_angle = 45) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::ylab(num_var)

  if (!is.na(y_min) || !is.na(y_max)) {
    stacked_totals <- tapply(
      df$Mean,
      df[[group1_var]],
      sum,
      na.rm = TRUE
    )

    data_limits <- range(c(0, stacked_totals), na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build the dodge-bar ggplot for Tab 14
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_grouped_dodge_bar <- function(
  df,
  group1_var,
  group2_var,
  num_var,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, c(group1_var, group2_var))
  if (!is.null(message)) return(plot_group_limit_notice(message))
  G1Sym <- rlang::sym(group1_var)
  G2Sym <- rlang::sym(group2_var)

  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!G1Sym, y = Mean, fill = !!G2Sym)
  ) +
    ggplot2::geom_bar(
      stat = "identity",
      position = "dodge",
      colour = "#333333",
      linewidth = 0.75
    ) +
    scale_fill_general() +
    ggplot2::theme_classic() +
    theme_general(x_angle = 45) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::ylab(num_var)

  if (!is.na(y_min) || !is.na(y_max)) {
    data_limits <- range(df$Mean, na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build the stacked-area ggplot for Tab 15
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_stacked_area <- function(
  df,
  time_var,
  group_var,
  num_var,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, group_var)
  if (!is.null(message)) return(plot_group_limit_notice(message))
  TimeSym <- rlang::sym(time_var)
  GroupSym <- rlang::sym(group_var)

  axis <- data_time_axis(df[[time_var]], time_var)
  df$.period_position <- axis$values

  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!rlang::sym(".period_position"), y = Mean, fill = !!GroupSym, group = !!GroupSym)
  ) +
    ggplot2::geom_area(
      colour = "#333333",
      linewidth = 1,
      show.legend = FALSE
    ) +
    scale_fill_general() +
    ggplot2::scale_x_continuous(breaks = axis$breaks, labels = axis$labels, name = time_var) +
    ggplot2::theme_classic() +
    theme_general(x_angle = 45) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::theme(legend.title = ggplot2::element_blank()) +
    ggplot2::ylab(num_var)

  if (!is.na(y_min) || !is.na(y_max)) {
    stacked_totals <- tapply(
      df$Mean,
      df[[time_var]],
      sum,
      na.rm = TRUE
    )

    data_limits <- range(c(0, stacked_totals), na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build the proportional-area ggplot for Tab 16
#'
#' @import ggplot2
plot_proportional_area <- function(
  df,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, "Condition")
  if (!is.null(message)) return(plot_group_limit_notice(message))
  axis <- data_time_axis(df$Time)
  df$.period_position <- axis$values
  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!rlang::sym(".period_position"), y = Percentage, fill = Condition, group = Condition)
  ) +
    ggplot2::geom_area(
      alpha = 0.6,
      linewidth = 1,
      colour = "#333333"
    ) +
    scale_fill_general() +
    ggplot2::scale_x_continuous(breaks = axis$breaks, labels = axis$labels, name = "Period") +
    ggplot2::theme_classic() +
    theme_general(x_angle = 45) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::theme(
      legend.text = ggplot2::element_text(colour = "#333333", size = 8),
      legend.title = ggplot2::element_blank()
    ) +
    ggplot2::ylab("Percentage") +
    ggplot2::labs(fill = NULL)

  if (!is.na(y_min) || !is.na(y_max)) {
    stacked_totals <- tapply(
      df$Percentage,
      df$Time,
      sum,
      na.rm = TRUE
    )

    data_limits <- range(c(0, stacked_totals), na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build grouped scatterplot with linear trend lines
#'
#' @import ggplot2
#' @importFrom rlang sym as_label
plot_scatter_grouped <- function(
  df,
  group,
  x_var,
  y_var,
  y_min = NA_real_,
  y_max = NA_real_
) {
  message <- plot_group_limit_message(df, group)
  if (!is.null(message)) return(plot_group_limit_notice(message))
  G <- rlang::sym(group)
  X <- rlang::sym(x_var)
  Y <- rlang::sym(y_var)

  plt <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!X, y = !!Y, colour = !!G)
  ) +
    ggplot2::geom_point(size = 3, alpha = 0.6) +
    ggplot2::geom_smooth(method = "lm", se = FALSE, linetype = "dashed") +
    scale_colour_general() +
    ggplot2::theme_bw() +
    theme_general() +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::theme(
      legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank(),
      legend.text = ggplot2::element_text(color = "#333333", size = 8)
    ) +
    ggplot2::xlab(x_var) +
    ggplot2::ylab(y_var) +
    ggplot2::labs(colour = rlang::as_label(G))

  if (!is.na(y_min) || !is.na(y_max)) {
    data_limits <- range(df[[y_var]], na.rm = TRUE, finite = TRUE)

    if (is.na(y_min)) {
      y_min <- data_limits[[1]]
    }

    if (is.na(y_max)) {
      y_max <- data_limits[[2]]
    }

    if (y_min < y_max) {
      plt <- plt + ggplot2::coord_cartesian(ylim = c(y_min, y_max))
    }
  }

  plt
}

#' Build the density ggplot for Tab 17
#'
#' @import ggplot2
#' @importFrom rlang sym
plot_density <- function(df, group_var, num_var) {
  message <- plot_group_limit_message(df, group_var)
  if (!is.null(message)) return(plot_group_limit_notice(message))
  Gsym <- rlang::sym(group_var)
  Nsym <- rlang::sym(num_var)

  ggplot2::ggplot(
    df,
    ggplot2::aes(x = !!Nsym, fill = !!Gsym)
  ) +
    ggplot2::geom_density(alpha = 0.5) +
    scale_fill_general() +
    ggplot2::scale_x_continuous(labels = plot_axis_number_labels) +
    ggplot2::theme_classic() +
    theme_general() +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels) +
    ggplot2::theme(
      legend.text = ggplot2::element_text(colour = "#333333", size = 8),
      legend.title = ggplot2::element_blank()
    ) +
    ggplot2::xlab(num_var) +
    ggplot2::ylab("Density") +
    ggplot2::labs(fill = NULL)
}
