# Editable reports reuse the same analysis sections as standalone R scripts.
# Rendering is deliberately left to the recipient, so the app needs no Quarto.

dashboard_quarto_filename <- function(pin, index) {
  sub("[.]R$", ".qmd", dashboard_r_scripts_filename(pin, index))
}

dashboard_quarto_copy_template <- function(directory) {
  template <- system.file("quarto", "dashboard", package = "thegeneral", mustWork = TRUE)
  files <- list.files(template, full.names = TRUE, all.files = TRUE, no.. = TRUE)
  if (!all(file.copy(files, directory, recursive = TRUE))) {
    stop("Could not copy the Quarto report template.", call. = FALSE)
  }
}

dashboard_quarto_text <- function(
  pin, index, data_file = "your-downloaded-dashboard-data.csv",
  reference_file = data_file, data = NULL, data_unfiltered = NULL
) {
  sections <- dashboard_r_scripts_sections(
    pin, index, data_file, reference_file, data, data_unfiltered
  )
  headings <- c("Packages", "Settings", "Preparing", "Analysing", "Plotting", "Exporting")
  chunks <- unlist(lapply(seq_along(sections), function(i) {
    c(paste0("## ", headings[[i]]), "", "```{r}",
      paste0("#| label: ", names(sections)[[i]]),
      if (names(sections)[[i]] == "packages") "#| message: false",
      if (names(sections)[[i]] == "plotting") "#| fig-alt: !expr plot_title", "",
      sections[[i]], if (names(sections)[[i]] == "plotting") c("", "plot"),
      "```", "")
  }))
  c(
    "---",
    "title: \"Dashboard analysis\"",
    paste0("subtitle: ", jsonlite::toJSON(gsub("_", " ", pin$type), auto_unbox = TRUE)),
    "lang: en-GB",
    "---", "",
    "Data reflects the Home filter at download time. Line comparisons use the full mapped data.",
    "Edit the settings and code below to develop this analysis.", "",
    chunks
  )
}

dashboard_quarto_readme <- function(pin_list, bundled = FALSE, comparison = FALSE) {
  c(
    "The General: editable Quarto reports", "",
    "Extract the entire ZIP into its own folder. Keep the configuration, style,",
    "includes and CSV files beside the .qmd reports. Edit them in VS Code,",
    "RStudio or any text editor.", "",
    "Requires R >= 4.1, the Quarto CLI, knitr, rmarkdown, dplyr, tidyr, readr,",
    "ggplot2 and stringr. No Shiny or thegeneral installation is needed.",
    "In a terminal in the extracted folder, render all reports with:",
    "  quarto render", "",
    "Or render one report, for example:",
    paste0("  quarto render ", dashboard_quarto_filename(pin_list[[1]], 1)), "",
    "From an R terminal in that folder:",
    "  system2(\"quarto\", \"render\")", "",
    "Rendered, self-contained HTML appears in _output/ and works offline.",
    "Each report also writes a PNG and an analysis CSV beside its source.",
    "The download contains editable sources and data, not rendered reports.", "",
    if (bundled) "dashboard_data.csv contains the mapped rows selected at download time." else
      "Download mapped data and update data_file in each report before rendering.",
    if (comparison) "dashboard_all_data.csv contains the full mapped data for line comparisons.",
    "Check both CSVs before sharing a pack that contains line comparisons.",
    "Pins are recipes: data reflects the current Home filter, not the pin-time rows.",
    "The saved legend selection is applied after calculations; bundled input CSVs retain the calculation population.",
    "Scatter samples use seed 42; a live app sample may differ.",
    "The commented calculations retain each dashboard view's existing rules.", "",
    "Included reports:",
    vapply(seq_along(pin_list), function(i) dashboard_quarto_filename(pin_list[[i]], i), character(1))
  )
}

dashboard_quarto_write_zip <- function(pin_list, file, data = NULL, data_unfiltered = NULL) {
  dashboard_export_write_zip(pin_list, file, data, data_unfiltered, format = "quarto")
}
