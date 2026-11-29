# Chart roles are shared by live views, saved pins and portable analyses.
chart_view <- function(type, columns, year = NULL, y_limits = c(NA_real_, NA_real_),
                       visible_groups = NULL) {
  chart_definition(type)
  list(type = type, columns = columns, options = list(
    year = year, y_limits = y_limits, visible_groups = visible_groups
  ))
}

chart_validate <- function(view, data = NULL) {
  definition <- chart_definition(view$type)
  columns <- view$columns[definition$roles]
  if (any(vapply(columns, function(x) length(x) != 1L || is.na(x) || !nzchar(x), logical(1)))) {
    stop("Choose every column required by this chart view.", call. = FALSE)
  }
  if (is.null(data)) return(invisible(TRUE))
  missing <- setdiff(unlist(columns, use.names = FALSE), names(data))
  if (length(missing)) stop(paste0(
    "Pinned view needs unavailable columns: ", paste(missing, collapse = ", "),
    ". Recreate the view for this dataset."
  ), call. = FALSE)
  invisible(TRUE)
}

# Input adapters rename roles without reparsing the already mapped observations.
chart_role_data <- function(view, data) {
  if (is.null(data)) return(NULL)
  columns <- view$columns[chart_definition(view$type)$roles]
  names(columns)[names(columns) == "time"] <- "period"
  names(columns)[names(columns) == "group2"] <- "subgroup"
  names(columns)[names(columns) == "year_column"] <- "annual_period"
  result <- tibble::as_tibble(lapply(columns, function(column) data[[column]]))
  for (column in intersect(c("group", "subgroup"), names(result))) {
    result[[column]] <- as.factor(result[[column]])
  }
  result
}

chart_output_names <- function(view) {
  columns <- view$columns
  mapping <- if (view$type == "area_percent") {
    c(period = "Time", group = "Condition", percentage = "Percentage", n = "n")
  } else if (!isTRUE(chart_definition(view$type)$summaries)) {
    unlist(list(group = columns$group, value = columns$value, x = columns$x, y = columns$y))
  } else {
    unlist(list(period = columns$time, group = columns$group, subgroup = columns$group2,
                mean = "Mean", median = "Median", n = "n()", series = "Category"))
  }
  c(mapping, period_position = ".period_position")
}

# A physical column may fill two roles. Tables retain it once; drawing restores
# both roles so choosing the same measure or grouping twice remains valid.
chart_table_data <- function(view, data, to_roles = FALSE, relabel_series = TRUE) {
  mapping <- chart_output_names(view)
  if (to_roles) {
    selected <- mapping[mapping %in% names(data)]
    result <- tibble::as_tibble(lapply(selected, function(column) data[[column]]))
    renames <- stats::setNames(names(mapping), mapping)
  } else {
    selected <- intersect(names(data), names(mapping))
    result <- data[, selected, drop = FALSE]
    names(result) <- unname(mapping[selected])
    result <- result[, !duplicated(names(result)), drop = FALSE]
    renames <- mapping
  }
  source_groups <- attr(data, "general_source_groups")
  if (!is.null(source_groups)) {
    selected <- intersect(names(source_groups), names(renames))
    names(source_groups)[match(selected, names(source_groups))] <- unname(renames[selected])
    attr(result, "general_source_groups") <- source_groups
  }
  if (view$type == "line_single" && relabel_series) {
    column <- if (to_roles) "series" else "Category"
    if (column %in% names(result)) {
      labels <- c("All", "Filtered")
      old <- if (to_roles) paste0(view$columns$value, ": ", labels) else labels
      new <- if (to_roles) labels else paste0(view$columns$value, ": ", labels)
      result[[column]] <- factor(as.character(result[[column]]), levels = old, labels = new)
      if (!to_roles) result <- dplyr::relocate(result, Category)
    }
  }
  result
}

# Plotly derives hover labels from mapped columns, and treats "group" specially.
# Restore the source names at the app drawing adapter, leaving portable roles clear.
chart_source_plot <- function(view, plot) {
  columns <- chart_output_names(view)
  plot$data <- chart_table_data(view, plot$data, relabel_series = FALSE)
  for (aesthetic in names(plot$mapping)) {
    role <- rlang::as_label(plot$mapping[[aesthetic]])
    if (role %in% names(columns)) {
      plot$mapping[[aesthetic]] <- rlang::new_quosure(rlang::sym(columns[[role]]),
        env = rlang::get_env(plot$mapping[[aesthetic]]))
    }
  }
  plot
}

chart_settings <- function(view) {
  columns <- view$columns
  definition <- chart_definition(view$type)
  list(
    numeric_column = columns$value, group_column = columns$group,
    second_group_column = columns$group2, time_column = columns$time,
    x_column = columns$x, y_column = columns$y,
    selected_year = view$options$year,
    positive_only = !identical(columns$value, if (view$type == "line_single") "Num_Surplus" else "Surplus"),
    palette = general_palette(), label_axis = plot_axis_number_labels,
    summarise_values = chart_numeric_summary,
    median_na = isTRUE(definition$median_na),
    bar_position = definition$bar_position %||% "stack",
    sample_seed = NULL, area_percentage = isTRUE(definition$percentage),
    complete_periods = FALSE, show_area_legend = isTRUE(definition$percentage),
    series_labels = stats::setNames(paste0(columns$value, ": ", c("All", "Filtered")), c("All", "Filtered"))
  )
}

chart_call <- function(fn, values) {
  do.call(fn, values[intersect(names(values), names(formals(fn)))])
}

chart_data <- function(view, data, reference = NULL) {
  chart_validate(view, data)
  definition <- chart_definition(view$type)
  settings <- chart_settings(view)
  settings["latest_period"] <- list(if (isTRUE(definition$latest)) {
    utils::tail(chart_period_levels(view$columns$time, data), 1L)
  })
  result <- chart_call(definition$analyse, c(list(
    dashboard_data = chart_role_data(view, data), reference_data = chart_role_data(view, reference %||% data)
  ), settings))
  # Factor levels determine app spacing, including unused periods in legacy pins.
  if (isTRUE(definition$percentage)) {
    time <- data[[view$columns$time]]
    if (is.factor(time)) {
      result$period <- factor(as.character(result$period), levels = levels(time), ordered = is.ordered(time))
    }
  }
  result <- chart_filter_groups(result, definition$legend, view$options$visible_groups)
  chart_table_data(view, result)
}

chart_plot <- function(view, data) {
  if (!is.null(view$options$visible_groups) && !nrow(data)) {
    return(ggplot2::ggplot() + ggplot2::theme_void())
  }
  analysis_data <- chart_table_data(view, data, to_roles = TRUE)
  definition <- chart_definition(view$type)
  message <- if (!is.null(view$columns$group)) {
    plot_group_limit_message(analysis_data, c("group", if (!is.null(view$columns$group2)) "subgroup"))
  }
  if (!is.null(message)) return(plot_group_limit_notice(message))
  settings <- chart_settings(view)
  if (isTRUE(definition$area)) {
    axis <- data_time_axis(analysis_data$period, if (isTRUE(definition$percentage)) NULL else view$columns$time)
    periods <- unique(as.character(analysis_data$period))
    settings <- c(settings, list(time_levels = periods,
      time_positions = axis$values[match(periods, as.character(analysis_data$period))],
      axis_breaks = axis$breaks, axis_labels = axis$labels))
  }
  plot <- chart_call(definition$draw, c(list(analysis_data = analysis_data), settings))
  base_theme <- if (identical(definition$theme, "bw")) ggplot2::theme_bw() else ggplot2::theme_classic()
  plot <- plot + base_theme + theme_general(if (isTRUE(definition$tilt)) 45 else 0) +
    ggplot2::scale_y_continuous(labels = plot_axis_number_labels)
  if (!is.null(definition$legend_size)) {
    plot <- plot + ggplot2::theme(legend.text = ggplot2::element_text(
      colour = "#333333", size = definition$legend_size))
  }
  if (isTRUE(definition$blank_legend)) {
    plot <- plot + ggplot2::theme(legend.background = ggplot2::element_blank(),
      legend.key = ggplot2::element_blank())
  }
  if (isTRUE(definition$time_plot)) {
    plot <- plot + scale_x_time_general(analysis_data, "period", view$columns$time)
  }
  limits <- view$options$y_limits
  if (view$type != "density" && any(!is.na(limits))) {
    values <- if (view$type == "scatter") analysis_data$y else
      if (isTRUE(definition$percentage)) analysis_data$percentage else analysis_data$mean
    if (!is.null(definition$stack)) {
      values <- c(0, tapply(values, analysis_data[[definition$stack]], sum, na.rm = TRUE))
    }
    automatic <- range(values, na.rm = TRUE, finite = TRUE)
    limits[is.na(limits)] <- automatic[is.na(limits)]
    if (limits[[1]] < limits[[2]]) plot <- plot + ggplot2::coord_cartesian(ylim = limits)
  }
  if (isTRUE(definition$percentage)) {
    plot <- plot + ggplot2::labs(x = "Period", y = "Percentage", fill = NULL)
  }
  groups <- view$options$visible_groups
  if (view$type == "line_single") {
    if (!is.null(groups)) groups <- unname(settings$series_labels[groups])
    analysis_data <- plot$data
  }
  plot <- plot_selected_group_scales(plot, analysis_data, definition$legend, groups)
  chart_source_plot(view, plot)
}

# Preserve the mapped factor order, including unused months in latest-period bars.
chart_period_levels <- function(column, data = NULL) {
  x <- if (!is.null(data)) data[[column]] else NULL
  if (!is.null(x) && column %in% c("Year", "Financial_Year")) {
    return(as.character(sort(unique(stats::na.omit(x)))))
  }
  if (is.factor(x)) return(levels(x))
  if (identical(column, "Month")) return(month.abb[c(4:12, 1:3)])
  if (identical(column, "Financial_Quarter")) {
    return(c("Q1 (Apr-Jun)", "Q2 (Jul-Sep)", "Q3 (Oct-Dec)", "Q4 (Jan-Mar)"))
  }
  if (is.null(x)) return(NULL)
  as.character(sort(unique(stats::na.omit(x))))
}

# Select after calculation so legend clicks do not change denominators or trims.
chart_filter_groups <- function(data, column, groups) {
  if (is.null(groups)) return(data)
  if (!length(groups)) return(data[FALSE, , drop = FALSE])
  if (is.null(column) || !column %in% names(data)) return(data)
  levels <- if (is.factor(data[[column]])) levels(droplevels(data[[column]])) else
    sort(unique(as.character(data[[column]])))
  data[[column]] <- factor(data[[column]], levels = levels)
  data <- data[as.character(data[[column]]) %in% groups, , drop = FALSE]
  source_groups <- attr(data, "general_source_groups")
  if (!is.null(source_groups[[column]])) {
    source_groups[[column]] <- intersect(source_groups[[column]], groups)
    attr(data, "general_source_groups") <- source_groups
  }
  data
}
