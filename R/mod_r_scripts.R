# Standalone, readable scripts for the nine dashboard plot types.
# Templates contain only the selected analysis; no Shiny helpers are exported.

dashboard_r_scripts_safe_name <- function(x) {
  x <- tolower(as.character(x))
  x <- gsub("[^a-z0-9]+", "_", x)
  x <- gsub("^_+|_+$", "", x)
  if (!nzchar(x)) "dashboard_plot" else x
}

dashboard_r_scripts_literal <- function(x) {
  paste(deparse(x, width.cutoff = 72L), collapse = "\n")
}

dashboard_r_scripts_filename <- function(pin, index) {
  paste0(sprintf("%02d", index), "_", dashboard_r_scripts_safe_name(pin$type), ".R")
}

dashboard_r_scripts_setting <- function(name, value) {
  lines <- strsplit(dashboard_r_scripts_literal(value), "\n", fixed = TRUE)[[1]]
  c(paste0(name, " <- ", lines[[1]]), lines[-1])
}

# Portable output uses the ordinary function bodies, preserving their tidyverse
# pipelines. App execution calls those functions directly, with no source eval.
dashboard_export_function_code <- function(fn) {
  expressions <- as.list(body(fn))[-1L]
  last <- expressions[[length(expressions)]]
  if (is.symbol(last) && as.character(last) %in% c("analysis_data", "plot")) {
    expressions <- utils::head(expressions, -1L)
  }
  unlist(lapply(expressions, function(expression) deparse(expression, width.cutoff = 88L)))
}

dashboard_export_analysis <- function(view) {
  definition <- chart_definition(view$type)
  c(paste0("# ", definition$analysis_note),
    if (isTRUE(definition$summaries)) c(
      dashboard_r_scripts_setting("summarise_values", chart_numeric_summary), ""),
    dashboard_export_function_code(definition$analyse))
}

dashboard_export_plot <- function(view) {
  definition <- chart_definition(view$type)
  c(paste0("# ", definition$plot_note), dashboard_export_function_code(definition$draw))
}

# Export the displayed milestones as editable settings, rather than making
# standalone scripts depend on app helpers or duplicate their selection policy.
dashboard_r_scripts_axis <- function(pin, data, data_unfiltered) {
  if (is.null(data)) return(list(breaks = NULL, labels = NULL))
  spec <- dashboard_pin_spec(pin)
  plot_data <- dashboard_pin_data(pin, data, data_unfiltered %||% data)
  values <- if (pin$type == "area_percent") plot_data$Time else plot_data[[spec$time]]
  if (pin$type %in% c("area_stacked", "area_percent")) {
    return(data_time_axis(values, spec$time)[c("breaks", "labels")])
  }
  labels <- data_time_tick_labels(values, spec$time)
  list(breaks = if (identical(spec$time, "Year")) as.numeric(labels) else labels, labels = labels)
}

dashboard_r_scripts_import <- function(spec, type, data = NULL) {
  columns <- character()
  if (!is.null(spec$time)) {
    columns <- if (identical(spec$time, "Year")) {
      "    period = readr::parse_integer(.data[[time_column]])"
    } else if (is.null(chart_period_levels(spec$time, data))) {
      "    period = factor(.data[[time_column]], ordered = TRUE)"
    } else {
      "    period = factor(.data[[time_column]], levels = time_levels, ordered = TRUE)"
    }
  }
  if (!is.null(spec$group)) {
    columns <- c(columns, "    group = factor(.data[[group_column]])")
  }
  if (!is.null(spec$group2)) {
    columns <- c(columns, "    subgroup = factor(.data[[second_group_column]])")
  }
  if (!is.null(spec$value)) {
    columns <- c(columns, "    value = readr::parse_double(.data[[numeric_column]])")
  }
  if (!is.null(spec$x)) {
    columns <- c(columns, "    x = readr::parse_double(.data[[x_column]])",
                 "    y = readr::parse_double(.data[[y_column]])")
  }
  if (identical(type, "density")) {
    columns <- c(columns, "    annual_period = .data[[year_column]]")
  }
  paste(c(
    "  readr::read_csv(",
    "    path,",
    "    col_types = readr::cols(.default = readr::col_character()),",
    "    na = \"\",",
    "    show_col_types = FALSE",
    "  ) |>",
    "  transmute(",
    paste0(columns, c(rep(",", length(columns) - 1L), "")),
    "  )"
  ), collapse = "\n")
}

dashboard_r_scripts_sections <- function(
  pin, index, data_file = "your-downloaded-dashboard-data.csv",
  reference_file = data_file, data = NULL, data_unfiltered = NULL
) {
  view <- dashboard_pin_view(pin)
  spec <- dashboard_pin_spec(pin)
  type <- view$type
  definition <- chart_definition(type)
  visible_groups <- view$options$visible_groups
  legend_column <- definition$legend
  is_line <- isTRUE(definition$comparison)
  is_group_summary <- isTRUE(definition$summaries) && !is_line
  is_time_plot <- isTRUE(definition$time_plot) || isTRUE(definition$area)
  setting <- dashboard_r_scripts_setting
  # Annual filters can remove entire years. The comparison line must retain the
  # full reference's periods, while annual bars still use the filtered periods.
  period_data <- if (is_line && !is.null(data_unfiltered)) data_unfiltered else data
  time_levels <- if (!is.null(spec$time)) chart_period_levels(spec$time, period_data)
  axis <- if (is_time_plot) dashboard_r_scripts_axis(pin, data, data_unfiltered)
  rules <- chart_settings(view)
  settings <- c(
    setting("data_file", data_file),
    if (is_line) c("# Full mapped data before the Home filter, for the All comparison.",
                  setting("reference_file", reference_file)),
    setting("output_prefix", tools::file_path_sans_ext(dashboard_r_scripts_filename(pin, index))),
    setting("plot_title", as.character(pin$title %||% type)),
    if (!is.null(visible_groups)) setting("visible_groups", visible_groups),
    if (!is.null(spec$time)) c(setting("time_column", spec$time), setting("time_levels", time_levels)),
    if (is_time_plot) c(
      "# Milestones reproduce this view; adjust when extending the series.",
      setting("axis_breaks", axis$breaks), setting("axis_labels", axis$labels)
    ),
    if (!is.null(spec$group)) setting("group_column", spec$group),
    if (!is.null(spec$group2)) setting("second_group_column", spec$group2),
    if (!is.null(spec$value)) setting("numeric_column", spec$value),
    if (!is.null(spec$x)) c(setting("x_column", spec$x), setting("y_column", spec$y)),
    if (type == "density") c(setting("year_column", spec$year_column), setting("selected_year", as.character(spec$year))),
    if (!is.null(spec$value)) c(
      "# Retain this chart's existing exclusions, including its named surplus exception.",
      setting("positive_only", rules$positive_only)),
    if (is_group_summary) c(
      setting("median_na", rules$median_na)),
    if (isTRUE(definition$latest)) setting("bar_position", rules$bar_position),
    if (type == "line_single") setting("series_labels", stats::setNames(c("All", "Filtered"), c("All", "Filtered"))),
    if (isTRUE(definition$area)) c(
      setting("area_percentage", rules$area_percentage),
      "# Complete missing combinations for the portable stacked display; calculated rows remain unchanged.",
      setting("complete_periods", TRUE), setting("show_area_legend", TRUE)),
    if (type == "scatter") "sample_seed <- 42L",
    if (type != "density") c("# NA leaves that end of the y-axis automatic; limits zoom without dropping rows.",
      setting("y_limits", view$options$y_limits))
  )
  importer <- dashboard_r_scripts_import(spec, type, data)
  import <- if (is_line) c(
    "read_analysis_data <- function(path) {", importer, "}", "",
    "dashboard_data <- read_analysis_data(data_file)",
    "reference_data <- read_analysis_data(reference_file)"
  ) else paste0("dashboard_data <-\n", sub("    path,", "    data_file,", importer, fixed = TRUE))

  list(
    packages = c(
      "library(dplyr)", "library(tidyr)", "library(ggplot2)", "library(stringr)",
      "# readr is called explicitly below. No Shiny or thegeneral installation is needed."
    ),
    settings = settings,
    preparing = c(
      "# Read text first so categorical codes such as 0012 keep their leading zeros.",
      "# Parse only the mapped numeric measures. Rename columns to readable roles.",
      import,
      if (!is.null(spec$time) && is.null(time_levels))
        "time_levels <- if (is.factor(dashboard_data$period)) levels(dashboard_data$period) else as.character(sort(unique(na.omit(dashboard_data$period))))",
      if (is_group_summary) {
        if (isTRUE(definition$latest)) c(
          "# Use the last mapped period in its original order (March for financial-year months).",
          "latest_period <- tail(time_levels, 1)") else "latest_period <- NULL"
      },
      if (isTRUE(definition$area)) c(
        "# Period positions preserve actual year/quarter spacing without inventing observation dates.",
        setting("period_positions", data_time_positions),
        "time_positions <- period_positions(time_levels)",
        "if (is.null(axis_breaks)) {",
        "  axis_breaks <- time_positions",
        "  axis_labels <- time_levels",
        "}"
      )
    ),
    analysing = c(
      dashboard_export_analysis(view),
      if (!is.null(visible_groups)) c(
        "", "# Apply the pinned legend selection after summaries, percentages and trimming.",
        setting("retain_legend_groups", chart_filter_groups),
        paste0("analysis_data <- retain_legend_groups(analysis_data, ",
               dashboard_r_scripts_literal(legend_column), ", visible_groups)")
      )
    ),
    plotting = c(
      "# The General's palette, in the same order as the dashboard.",
      paste0("palette <- ", dashboard_r_scripts_literal(general_palette())), "",
      "# Abbreviate axis labels only; the measurements keep their original units.",
      setting("label_axis", plot_axis_number_labels), "",
      dashboard_export_plot(view), "",
      if (is_line) c(
        "if (!is.null(axis_breaks)) {",
        paste0("  plot <- plot + ", if (identical(spec$time, "Year")) "scale_x_continuous" else "scale_x_discrete",
               "(breaks = axis_breaks, labels = axis_labels)"),
        "}", ""
      ),
      "plot <- plot +",
      "  scale_y_continuous(labels = label_axis) +",
      if (identical(definition$theme, "bw")) "  theme_bw(base_size = 15) +" else
        "  theme_classic(base_size = 15) +",
      "  theme(",
      "    text = element_text(colour = \"#333333\"),",
      "    axis.text = element_text(colour = \"#333333\"),",
      if (isTRUE(definition$tilt))
        "    axis.text.x = element_text(angle = 45, hjust = 1, vjust = 1),",
      "    legend.text = element_text(size = 10)",
      "  ) +",
      "  labs(title = plot_title)", "",
      if (type != "density") c(
        "if (!all(is.na(y_limits))) {",
        "  plot <- plot + coord_cartesian(ylim = y_limits)", "}", ""
      ),
      if (!is.null(spec$group)) c(
        "# Keep every calculated row; replace only an overcrowded graph.",
        setting("group_limit_message", plot_group_limit_message), "",
        setting("group_limit_plot", plot_group_limit_notice), "",
        paste0("group_message <- group_limit_message(",
               "analysis_data", ", ",
               dashboard_r_scripts_literal(c("group", if (!is.null(spec$group2)) "subgroup")),
               ")"),
        "if (!is.null(group_message)) plot <- group_limit_plot(group_message)", ""
      ),
      if (!is.null(visible_groups)) c(
        "# Retain the original colours while showing only the selected legend entries.",
        setting("retain_group_colours", plot_selected_group_scales),
        paste0("plot <- retain_group_colours(plot, analysis_data, ",
               dashboard_r_scripts_literal(legend_column), ", visible_groups)"),
        "if (!nrow(analysis_data)) plot <- ggplot() + theme_void() + labs(title = plot_title)", ""
      )
    ),
    exporting = c(
      "# Save the calculated values as well as the image so the result is inspectable.",
      "readr::write_csv(analysis_data, paste0(output_prefix, \"_data.csv\"), na = \"\")",
      "ggsave(", "  filename = paste0(output_prefix, \".png\"),", "  plot = plot,",
      "  width = 9, height = 5.5, units = \"in\", dpi = 300", ")", "",
      "if (interactive()) print(plot)"
    )
  )
}

dashboard_r_scripts_script_text <- function(
  pin, index, data_file = "your-downloaded-dashboard-data.csv",
  reference_file = data_file, data = NULL, data_unfiltered = NULL
) {
  sections <- dashboard_r_scripts_sections(
    pin, index, data_file, reference_file, data, data_unfiltered
  )
  headings <- c(
    "# 1. Packages -------------------------------------------------------------",
    "# 2. Settings -------------------------------------------------------------",
    "# 3. Read and prepare data ------------------------------------------------",
    "# 4. Analyse --------------------------------------------------------------",
    "# 5. Plot -----------------------------------------------------------------",
    "# 6. Save and display -----------------------------------------------------"
  )
  text <- c(
    "# The General | standalone dashboard analysis",
    "# Run from the folder containing this script and its CSV files (R >= 4.1).",
    "# The settings reproduce the current dashboard view at download time.",
    "# Use mapped CSV data from the export, not the original uncleaned upload.",
    "# PNG and analysis CSV outputs are written into this working directory.", "",
    unlist(lapply(seq_along(sections), function(i) {
      lines <- sections[[i]]
      separator <- if (identical(tail(lines, 1L), "")) character() else ""
      c(headings[[i]], lines, separator)
    }))
  )
  text <- head(text, -1L)
  strsplit(paste(text, collapse = "\n"), "\n", fixed = TRUE)[[1]]
}

dashboard_r_scripts_readme <- function(pin_list, bundled = FALSE, comparison = FALSE) {
  c(
    "The General: standalone R analyses", "",
    if (bundled) c(
      "dashboard_data.csv contains the mapped rows currently selected in the app.",
      if (comparison) "dashboard_all_data.csv contains the full mapped data for line comparisons."
    ) else "Download mapped data with 'Download your data', then update data_file in each script.",
    "Extract this export into its own folder and use that folder as R's working directory.",
    "Run any .R script in RStudio or with Rscript. Requires R >= 4.1 and the packages",
    "dplyr, tidyr, readr, ggplot2 and stringr (already used by the app).", "",
    "Scripts have six sections: packages, settings, data, analysis, plot and save.",
    "Each writes a PNG and a CSV of the analysed values. Edit settings at the top.",
    "Data reflects the current Home filter at export time, not a historical pin-time snapshot.",
    "The saved legend selection is applied after calculations; bundled input CSVs retain the calculation population.",
    "Line comparisons use the full mapped data. Scatter samples use a fixed seed.",
    "Comments state each view's existing exclusions, trimming and calculation rules.",
    "Annual analyses retain the actual calendar-year or financial-year labels.",
    "These scripts do not require Shiny or thegeneral.", "", "Included scripts:",
    vapply(seq_along(pin_list), function(i) dashboard_r_scripts_filename(pin_list[[i]], i), character(1))
  )
}

dashboard_r_scripts_write_zip <- function(pin_list, file, data = NULL, data_unfiltered = NULL) {
  dashboard_export_write_zip(pin_list, file, data, data_unfiltered, format = "r")
}

dashboard_export_write_zip <- function(pin_list, file, data = NULL, data_unfiltered = NULL,
                                       format = c("r", "quarto")) {
  format <- match.arg(format)
  if (length(pin_list) == 0L) stop("No dashboard pins to export.", call. = FALSE)
  # Validate pin types before creating a partial download.
  lapply(pin_list, dashboard_pin_spec)
  if (!is.null(data)) lapply(pin_list, dashboard_pin_validate, data = data)
  out_dir <- tempfile("dashboard_export_")
  dir.create(out_dir)
  on.exit(unlink(out_dir, recursive = TRUE), add = TRUE)
  bundled <- !is.null(data)
  comparison <- bundled && any(vapply(
    pin_list, function(pin) pin$type %in% c("line_single", "line_grouped"), logical(1)
  ))
  if (comparison && is.null(data_unfiltered)) {
    stop("Full mapped data is required for line-chart comparisons.", call. = FALSE)
  }
  write_data <- function(x, name) {
    # CSV must retain quarter labels (2024 Q2), not their internal numeric codes.
    x |>
      dplyr::mutate(dplyr::across(dplyr::where(~ inherits(.x, "yearqtr")), as.character)) |>
      readr::write_csv(file.path(out_dir, name), na = "")
  }
  if (bundled) write_data(data, "dashboard_data.csv")
  if (comparison) write_data(data_unfiltered, "dashboard_all_data.csv")
  if (format == "quarto") {
    dashboard_quarto_copy_template(out_dir)
    writeLines(dashboard_quarto_readme(pin_list, bundled, comparison),
               file.path(out_dir, "RUN_QUARTO.txt"), useBytes = TRUE)
  } else {
    writeLines(dashboard_r_scripts_readme(pin_list, bundled, comparison),
               file.path(out_dir, "RUN_SCRIPTS.txt"), useBytes = TRUE)
  }
  text_function <- if (format == "quarto") dashboard_quarto_text else dashboard_r_scripts_script_text
  filename_function <- if (format == "quarto") dashboard_quarto_filename else dashboard_r_scripts_filename
  for (i in seq_along(pin_list)) {
    text <- text_function(
      pin_list[[i]], i,
      data_file = if (bundled) "dashboard_data.csv" else "your-downloaded-dashboard-data.csv",
      reference_file = if (comparison) "dashboard_all_data.csv" else "your-downloaded-dashboard-data.csv",
      data = data,
      data_unfiltered = data_unfiltered
    )
    writeLines(enc2utf8(text), file.path(out_dir, filename_function(pin_list[[i]], i)),
               useBytes = TRUE)
  }
  file <- file.path(normalizePath(dirname(file), winslash = "/", mustWork = TRUE), basename(file))
  if (file.exists(file)) unlink(file)
  files <- list.files(out_dir)
  if (requireNamespace("zip", quietly = TRUE)) {
    zip::zipr(zipfile = file, files = files, root = out_dir)
  } else {
    old_wd <- setwd(out_dir)
    on.exit(setwd(old_wd), add = TRUE, after = FALSE)
    utils::zip(zipfile = file, files = files, flags = "-r9X")
  }
  invisible(file)
}
