# Pins save view choices; the current dataset remains the calculation population.
dashboard_pin_create <- function(view, id, title, legend = NULL) {
  chart_validate(view)
  if (!is.null(legend)) {
    groups <- if (length(legend$hidden)) as.character(unlist(legend$visible, use.names = FALSE))
    view$options["visible_groups"] <- list(dashboard_pin_legend_selection(view, groups))
  }
  c(view, list(id = id, title = title, caption = Sys.Date()))
}

# Existing pins can still be read; new callers use chart roles directly.
dashboard_pin_view <- function(pin) {
  if (!is.null(pin$columns)) return(pin[c("type", "columns", "options")])
  chart_definition(pin$type)
  # Frozen input names belong to the legacy pin adapter, independently of live pages.
  legacy <- list(
    line_single = c(time = "TimeVariable", value = "NumericVariable"),
    line_grouped = c(time = "TimeVariable2", group = "GroupVar", value = "NumVar"),
    bar_simple = c(time = "TimeVariable3", group = "GroupVar", value = "NumVar"),
    bar_stacked = c(time = "TimeVariable4", group = "GroupVar1", group2 = "GroupVar2", value = "NumVar"),
    bar_grouped = c(time = "TimeVariable5", group = "GroupVar1", group2 = "GroupVar2", value = "NumVar"),
    area_stacked = c(time = "TimeVariable6", group = "GroupingVar", value = "NumericVar"),
    area_percent = c(time = "TimeVariable7", group = "GroupingVar"),
    scatter = c(group = "GroupVar", x = "X", y = "Y"),
    density = c(group = "GroupVar", value = "NumVar", year_column = "YearColumn")
  )
  columns <- lapply(legacy[[pin$type]], function(name) pin$params[[name]])
  if (pin$type == "density") columns$year_column <- columns$year_column %||% "Financial_Year"
  view <- chart_view(pin$type, columns, year = pin$params$Year,
    y_limits = c(pin$params$YAxisMin %||% NA_real_, pin$params$YAxisMax %||% NA_real_))
  view$options["visible_groups"] <- list(dashboard_pin_legend_selection(view, pin$params$VisibleGroups))
  view
}

dashboard_pin_spec <- function(pin) {
  view <- dashboard_pin_view(pin)
  c(view$columns, list(year = view$options$year))
}

dashboard_pin_validate <- function(pin, data) {
  chart_validate(dashboard_pin_view(pin), data)
}

dashboard_pin_legend_selection <- function(view, groups) {
  if (view$type != "line_single" || is.null(groups)) return(groups)
  series <- c("All", "Filtered")
  series[match(groups, paste0(view$columns$value, ": ", series))]
}
