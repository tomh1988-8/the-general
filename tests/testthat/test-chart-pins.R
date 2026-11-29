test_that("a selected chart view can be pinned and previewed without screen parameter names", {
  data <- tibble::tibble(FY = "2024-25", Region = rep(c("Wales", "London"), each = 50), Entries = 1:100)
  view <- chart_view("density", list(group = "Region", value = "Entries", year_column = "FY"), year = "2024-25")
  pin <- dashboard_pin_create(view, "density", "Entries by region",
                              legend = list(visible = "London", hidden = "Wales"))
  expect_equal(dashboard_pin_data(pin, data)$Entries, 51:95)
  expect_equal(pin$title, "Entries by region")
  expect_error(dashboard_pin_validate(pin, dplyr::select(data, -Entries)), "Entries")
  expect_no_error(ggplot2::ggplot_build(dashboard_pin_plot(pin, data)))
})

test_that("portable exports reproduce a pin described only by chart roles", {
  data <- tibble::tibble(FY = "2024-25", Region = rep(c("Wales", "London"), each = 50), Entries = 1:100)
  pin <- dashboard_pin_create(
    chart_view("density", list(group = "Region", value = "Entries", year_column = "FY"),
               year = "2024-25", visible_groups = "London"), "density", "Entries by region"
  )
  for (format in c("r", "quarto")) {
    directory <- withr::local_tempdir()
    archive <- file.path(directory, paste0(format, ".zip"))
    dashboard_export_write_zip(list(pin), archive, data, format = format)
    utils::unzip(archive, exdir = directory)
    actual <- if (format == "r") r_script_execute(file.path(directory, "01_density.R"), directory) else
      quarto_export_execute(file.path(directory, "01_density.qmd"), directory)$data
    expect_identical(unique(as.character(actual$group)), "London")
    expect_equal(actual$value, 51:95)
  }
})

test_that("pin controls use the owning chart's explicit namespace", {
  html <- as.character(mod_export_actions_ui("another-page-actions", pin = TRUE,
                                              pin_id = "project-review-chart"))
  expect_match(html, 'id="project-review-chart-pin"', fixed = TRUE)
  expect_match(html, 'data-general-pin-plot="project-review-chart-out"', fixed = TRUE)
  expect_match(html, 'data-general-pin-legend="project-review-chart-legend"', fixed = TRUE)
})
