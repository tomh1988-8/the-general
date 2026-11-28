testthat::test_that("complete named-month and space-separated dates remain supported", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Date = c("15-Apr-2024", "2024-Apr-15", "2024 04 15", "15Apr2024", "Apr152024"),
                   Value = as.character(1:5), Region = rep("North", 5)),
    "complete-dates", date_column = "Date", numeric_columns = "Value", categorical_columns = "Region"
  )
  testthat::expect_equal(data$status, "ready")
  testthat::expect_equal(data$standardized_data$Date_date, rep(as.Date("2024-04-15"), 5))
})

testthat::test_that("calendar-year line exports preserve gaps between actual years", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Year = rep(c("2020", "2021", "2025"), each = 4),
                   Region = rep(c("North", "South"), 6), Value = as.character(1:12)),
    "year-gaps", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  pins <- list(
    list(type = "line_single", params = list(TimeVariable = "Year", NumericVariable = "Num_value")),
    list(type = "line_grouped", params = list(TimeVariable2 = "Year", GroupVar = "Cat_region", NumVar = "Num_value"))
  )
  directory <- withr::local_tempdir()
  for (pin in pins) {
    live <- ggplot2::ggplot_build(dashboard_pin_plot(pin, data, data))$data[[1]]$x
    testthat::expect_equal(sort(unique(as.numeric(live))), c(2020, 2021, 2025))
    archive <- file.path(directory, "line.zip")
    dashboard_r_scripts_write_zip(list(pin), archive, data, data)
    utils::unzip(archive, exdir = directory)
    script <- file.path(directory, dashboard_r_scripts_filename(pin, 1))
    # Inspect the exported plot in the independent R process, not a second
    # implementation of its year-coordinate calculation in the test.
    cat("\nwrite.csv(data.frame(x = ggplot2::ggplot_build(plot)$data[[1]]$x), 'plot_points.csv', row.names = FALSE)\n",
        file = script, append = TRUE)
    r_script_execute(script, directory)
    points <- readr::read_csv(file.path(directory, "plot_points.csv"), show_col_types = FALSE)
    testthat::expect_equal(sort(unique(points$x)), c(2020, 2021, 2025))
  }
})
