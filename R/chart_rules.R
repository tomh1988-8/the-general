# Chart definitions own both live behavior and the functions emitted in portable output.
chart_definition <- function(type) {
  definitions <- list(
    line_single = list(
      roles = c("time", "value"), legend = "series",
      analyse = chart_single_line_analysis, draw = chart_single_line_plot,
      comparison = TRUE, time_plot = TRUE, summaries = TRUE, theme = "bw",
      analysis_note = "A 20% trimmed mean removes 20% from each tail before averaging.",
      plot_note = "Connecting period summaries describes a trend; it is not a fitted model."
    ),
    line_grouped = list(
      roles = c("time", "group", "value"), legend = "group",
      analyse = chart_grouped_line_analysis, draw = chart_grouped_line_plot,
      comparison = TRUE, time_plot = TRUE, summaries = TRUE,
      analysis_note = "Compare each group's 20% trimmed mean with the full-data All series.",
      plot_note = "The All comparison uses every eligible reference row."
    ),
    bar_simple = list(
      roles = c("time", "group", "value"), legend = "group",
      analyse = chart_group_summary_analysis, draw = chart_bar_plot,
      latest = TRUE, median_na = TRUE, summaries = TRUE, tilt = TRUE,
      analysis_note = "Use the last ordered period; calculate arithmetic means, medians and row counts.",
      plot_note = "Bar heights show group means, not frequencies or totals."
    ),
    bar_stacked = list(
      roles = c("time", "group", "group2", "value"), legend = "subgroup",
      analyse = chart_group_summary_analysis, draw = chart_bar_plot,
      latest = TRUE, summaries = TRUE, tilt = TRUE, stack = "group",
      analysis_note = "Use the last ordered period; calculate subgroup means, medians and row counts.",
      plot_note = "The stacked height is a sum of subgroup means, not a pooled mean or total."
    ),
    bar_grouped = list(
      roles = c("time", "group", "group2", "value"), legend = "subgroup",
      analyse = chart_group_summary_analysis, draw = chart_bar_plot,
      latest = TRUE, summaries = TRUE, tilt = TRUE, bar_position = "dodge",
      analysis_note = "Use the last ordered period; calculate subgroup means, medians and row counts.",
      plot_note = "Side-by-side bars compare subgroup means within each main group."
    ),
    area_stacked = list(
      roles = c("time", "group", "value"), legend = "group",
      analyse = chart_group_summary_analysis, draw = chart_area_plot,
      summaries = TRUE, area = TRUE, tilt = TRUE, stack = "period",
      analysis_note = "Each period and group reports its arithmetic mean, median and row count.",
      plot_note = "Each band is a group mean; the stacked height is a sum of means."
    ),
    area_percent = list(
      roles = c("time", "group"), legend = "group",
      analyse = chart_percentage_analysis, draw = chart_area_plot,
      area = TRUE, percentage = TRUE, tilt = TRUE, stack = "period", legend_size = 8,
      analysis_note = "Percentages describe row counts within each period, not sums of measurements.",
      plot_note = "A band's thickness is its share of rows; hiding a band retains the original denominator."
    ),
    scatter = list(
      roles = c("group", "x", "y"), legend = "group",
      analyse = chart_scatter_analysis, draw = chart_scatter_plot, theme = "bw",
      legend_size = 8, blank_legend = TRUE,
      analysis_note = "Keep complete x/y pairs and at most 1,000 points; exported samples use a fixed seed.",
      plot_note = "Separate least-squares lines show association, not causation; confidence bands are hidden."
    ),
    density = list(
      roles = c("group", "value", "year_column"), legend = "group",
      analyse = chart_density_analysis, draw = chart_density_plot, legend_size = 8, live_requires_rows = TRUE,
      analysis_note = "Keep the selected annual period and the pooled 5th–95th percentile range.",
      plot_note = "Each curve has area one; heights describe density, not sample counts."
    )
  )
  definition <- definitions[[type]]
  if (is.null(definition)) stop("Unsupported pin type: ", type, call. = FALSE)
  definition
}

chart_single_line_analysis <- function(dashboard_data, reference_data, positive_only, summarise_values) {
  if (positive_only) {
    dashboard_data <- dplyr::filter(dashboard_data, value > 0)
    reference_data <- dplyr::filter(reference_data, value > 0)
  }
  analysis_data <- summarise_values(dashboard_data, "period", trim = 0.2, median_na = TRUE)
  if (nrow(dashboard_data) != nrow(reference_data)) {
    analysis_data <- dplyr::bind_rows(
      dplyr::mutate(analysis_data, series = "Filtered"),
      dplyr::mutate(summarise_values(reference_data, "period", trim = 0.2, median_na = TRUE), series = "All")
    ) %>% dplyr::mutate(series = factor(series))
  }
  analysis_data
}

chart_percentage_analysis <- function(dashboard_data) {
  analysis_data <- dashboard_data %>%
    dplyr::filter(!is.na(group), !stringr::str_detect(group, stringr::regex("NA|Other", ignore_case = TRUE))) %>%
    dplyr::mutate(group = droplevels(group)) %>%
    dplyr::count(period, group, name = "group_n") %>%
    dplyr::mutate(dplyr::across(where(is.factor), droplevels)) %>%
    tidyr::complete(period, group, fill = list(group_n = 0L)) %>%
    dplyr::group_by(period) %>%
    dplyr::mutate(n = sum(group_n), percentage = round(100 * group_n / n, 2)) %>%
    dplyr::ungroup() %>%
    dplyr::select(period, group, percentage, n)
}

chart_scatter_analysis <- function(dashboard_data, sample_seed) {
  analysis_data <- tidyr::drop_na(dashboard_data, group, x, y)
  if (!is.null(sample_seed)) set.seed(sample_seed)
  if (nrow(analysis_data) > 1000L) analysis_data <- dplyr::slice_sample(analysis_data, n = 1000L)
  analysis_data <- dplyr::mutate(analysis_data, group = droplevels(group))
}

chart_single_line_plot <- function(analysis_data, palette, time_column, numeric_column, series_labels) {
  if ("series" %in% names(analysis_data)) {
    # Plotly names traces from the data, so retain the labels in the plotting data.
    plot_data <- dplyr::mutate(analysis_data,
      series = factor(series, levels = names(series_labels), labels = unname(series_labels)))
    plot <- ggplot2::ggplot(plot_data, ggplot2::aes(period, mean, colour = series, group = series)) +
      ggplot2::geom_line(linewidth = 0.75) + ggplot2::geom_point() +
      ggplot2::scale_colour_manual(values = palette)
  } else {
    plot <- ggplot2::ggplot(analysis_data, ggplot2::aes(period, mean, group = 1)) +
      ggplot2::geom_line(linewidth = 0.75, colour = "#333333") +
      ggplot2::geom_point(colour = "#333333")
  }
  plot <- plot + ggplot2::labs(x = time_column, y = numeric_column, colour = "Category")
}

chart_area_plot <- function(analysis_data, palette, time_levels, time_positions,
                            axis_breaks, axis_labels, area_percentage, complete_periods,
                            show_area_legend, time_column, numeric_column) {
  plot_data <- analysis_data
  if (complete_periods && !area_percentage) {
    plot_data <- tidyr::complete(plot_data, period, group, fill = list(mean = 0), explicit = FALSE)
  }
  plot_data <- dplyr::mutate(plot_data, period_position = time_positions[match(as.character(period), time_levels)])
  statistic <- if (area_percentage) "percentage" else "mean"
  plot <- ggplot2::ggplot(plot_data, ggplot2::aes(period_position, .data[[statistic]], fill = group, group = group)) +
    ggplot2::geom_area(alpha = if (area_percentage) 0.6 else 1, colour = "#333333",
      linewidth = 1, show.legend = show_area_legend) +
    ggplot2::scale_x_continuous(breaks = axis_breaks, labels = axis_labels) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(x = time_column, y = if (area_percentage) "Percentage of rows" else numeric_column, fill = NULL)
}

chart_scatter_plot <- function(analysis_data, palette, x_column, y_column, group_column) {
  plot <- ggplot2::ggplot(analysis_data, ggplot2::aes(x, y, colour = group)) +
    ggplot2::geom_point(size = 3, alpha = 0.6) +
    ggplot2::geom_smooth(method = "lm", formula = y ~ x, se = FALSE, linetype = "dashed") +
    ggplot2::scale_colour_manual(values = palette) +
    ggplot2::labs(x = x_column, y = y_column, colour = group_column)
}

chart_numeric_summary <- function(data, groups, trim = 0, median_na = FALSE) {
  data %>%
    dplyr::group_by(dplyr::across(dplyr::all_of(groups))) %>%
    dplyr::summarise(
      mean = mean(value, trim = trim, na.rm = TRUE),
      median = stats::median(value, na.rm = median_na),
      n = dplyr::n(), .groups = "drop"
    ) %>%
    dplyr::mutate(dplyr::across(c(mean, median), ~ round(.x, 2)))
}

chart_grouped_line_analysis <- function(dashboard_data, reference_data, positive_only, summarise_values) {
  if (positive_only) {
    dashboard_data <- dplyr::filter(dashboard_data, value > 0)
    reference_data <- dplyr::filter(reference_data, value > 0)
  }
  group_summary <- summarise_values(dashboard_data, c("period", "group"), trim = 0.2) %>%
    dplyr::filter(!is.na(group), !stringr::str_detect(group, stringr::regex("NA|Other", ignore_case = TRUE)))
  overall_summary <- summarise_values(reference_data, "period", trim = 0.2) %>%
    dplyr::mutate(group = "All")
  analysis_data <- dplyr::bind_rows(group_summary, overall_summary) %>%
    dplyr::mutate(group = factor(group))
  attr(analysis_data, "general_source_groups") <- list(group = unique(as.character(group_summary$group)))
  analysis_data
}

chart_group_summary_analysis <- function(dashboard_data, positive_only, latest_period,
                                         median_na, summarise_values) {
  if (positive_only) dashboard_data <- dplyr::filter(dashboard_data, value > 0)
  groups <- intersect(c("period", "group", "subgroup"), names(dashboard_data))
  analysis_data <- summarise_values(dashboard_data, groups, median_na = median_na)
  if (!is.null(latest_period)) {
    analysis_data <- dplyr::filter(analysis_data, as.character(period) == latest_period)
  }
  analysis_data <- analysis_data %>%
    dplyr::filter(dplyr::if_all(dplyr::any_of(c("group", "subgroup")),
      ~ !is.na(.x) & !stringr::str_detect(.x, stringr::regex("NA|Other", ignore_case = TRUE)))) %>%
    dplyr::mutate(dplyr::across(dplyr::any_of(c("group", "subgroup")), droplevels))
}

chart_grouped_line_plot <- function(analysis_data, palette, time_column, numeric_column, group_column) {
  plot <- ggplot2::ggplot(analysis_data, ggplot2::aes(period, mean, colour = group, group = group)) +
    ggplot2::geom_line(linewidth = 0.75) + ggplot2::geom_point() +
    ggplot2::scale_colour_manual(values = palette) +
    ggplot2::labs(x = time_column, y = numeric_column, colour = group_column)
}

chart_bar_plot <- function(analysis_data, palette, bar_position, numeric_column,
                           group_column, second_group_column) {
  fill_column <- if ("subgroup" %in% names(analysis_data)) "subgroup" else "group"
  plot <- ggplot2::ggplot(analysis_data, ggplot2::aes(group, mean, fill = .data[[fill_column]])) +
    ggplot2::geom_col(position = bar_position, colour = "#333333", linewidth = 0.75) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::labs(x = group_column, y = numeric_column,
      fill = if (fill_column == "subgroup") second_group_column else group_column)
}

# These ordinary functions also supply the readable bodies in portable exports.
chart_density_analysis <- function(dashboard_data, selected_year, positive_only) {
  if (positive_only) dashboard_data <- dplyr::filter(dashboard_data, value > 0)
  analysis_data <- dashboard_data %>%
    dplyr::filter(annual_period == selected_year) %>%
    tidyr::drop_na(group, value)
  cutoffs <- stats::quantile(analysis_data$value, probs = c(0.05, 0.95), na.rm = TRUE)
  analysis_data <- analysis_data %>%
    dplyr::filter(dplyr::between(value, cutoffs[[1]], cutoffs[[2]])) %>%
    dplyr::transmute(group = droplevels(group), value)
}

chart_density_plot <- function(analysis_data, palette, label_axis, numeric_column) {
  plot <- ggplot2::ggplot(analysis_data, ggplot2::aes(value, fill = group)) +
    ggplot2::geom_density(alpha = 0.5) +
    ggplot2::scale_fill_manual(values = palette) +
    ggplot2::scale_x_continuous(labels = label_axis) +
    ggplot2::labs(x = numeric_column, y = "Density", fill = NULL)
}
