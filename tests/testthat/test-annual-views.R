testthat::test_that("financial-year area pins retain their actual periods and draw bands", {
  raw <- tibble::tibble(
    Period = rep(c("2023-24", "2022-23"), each = 4),
    Region = c("North", "South", "South", "South", "North", "North", "North", "South"),
    Value = as.character(1:8)
  )
  data <- data_ingest_uploaded_sheet(
    raw, "annual-view", time_column = "Period", time_kind = "financial_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  pin <- list(type = "area_percent", params = list(
    TimeVariable7 = "Financial_Year", GroupingVar = "Cat_region"
  ))
  result <- dashboard_pin_data(pin, data)
  testthat::expect_equal(unique(as.character(result$Time)), c("2022-23", "2023-24"))
  testthat::expect_equal(
    result$Percentage[as.character(result$Condition) == "North"], c(75, 25)
  )
  testthat::expect_no_warning(built <- ggplot2::ggplot_build(dashboard_pin_plot(pin, data)))
  testthat::expect_gt(nrow(built$data[[1]]), 0L)
})

testthat::test_that("all bar variants select the latest actual calendar year", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(
      Year = rep(c("2022", "2023"), each = 4),
      Region = rep(c("North", "North", "South", "South"), 2),
      Track = rep(c("A", "B"), 4), Value = as.character(c(1:4, 10, 20, 30, 40))
    ), "calendar-bars", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = c("Region", "Track")
  )$standardized_data
  pins <- list(
    list(type = "bar_simple", params = list(TimeVariable3 = "Year", GroupVar = "Cat_region", NumVar = "Num_value")),
    list(type = "bar_stacked", params = list(TimeVariable4 = "Year", GroupVar1 = "Cat_region", GroupVar2 = "Cat_track", NumVar = "Num_value")),
    list(type = "bar_grouped", params = list(TimeVariable5 = "Year", GroupVar1 = "Cat_region", GroupVar2 = "Cat_track", NumVar = "Num_value"))
  )
  for (pin in pins) {
    result <- dashboard_pin_data(pin, data)
    testthat::expect_gt(nrow(result), 0L)
    testthat::expect_true(all(result$Year == 2023))
  }
  testthat::expect_equal(dashboard_pin_data(pins[[1]], data)$Mean, c(15, 35))
})

testthat::test_that("annual bar selection follows years retained by the filter", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Period = c("2022-23", "2023-24"), Region = c("North", "North"), Value = c("10", "20")),
    "filtered-annual", time_column = "Period", time_kind = "financial_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data |>
    dplyr::filter(Financial_Year == "2022-23")
  pin <- list(type = "bar_simple", params = list(
    TimeVariable3 = "Financial_Year", GroupVar = "Cat_region", NumVar = "Num_value"
  ))
  testthat::expect_equal(dashboard_pin_data(pin, data)$Mean, 10)
})

testthat::test_that("calendar-year area exports retain real years in a standalone process", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Year = rep(c("2023", "2024"), each = 4),
                   Region = rep(c("North", "South"), 4), Value = as.character(1:8)),
    "calendar-area", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  pin <- list(type = "area_percent", params = list(TimeVariable7 = "Year", GroupingVar = "Cat_region"))
  testthat::expect_equal(unique(dashboard_pin_data(pin, data)$Time), c(2023, 2024))
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "annual.zip")
  dashboard_r_scripts_write_zip(list(pin), archive, data)
  utils::unzip(archive, exdir = directory)
  actual <- r_script_execute(file.path(directory, "01_area_percent.R"), directory)
  testthat::expect_setequal(as.character(actual$period), c("2023", "2024"))
  testthat::expect_equal(r_script_canonical(actual), r_script_canonical(r_script_expected(pin, data, data)))
})

testthat::test_that("calendar-year density pins and standalone exports filter the supplied year", {
  raw <- tidyr::expand_grid(Year = c("2023", "2024"), Region = c("North", "South"), observation = 1:10) |>
    dplyr::mutate(Value = as.character(dplyr::row_number()))
  data <- data_ingest_uploaded_sheet(
    raw, "calendar-density", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  pin <- list(type = "density", params = list(
    GroupVar = "Cat_region", NumVar = "Num_value", Year = "2023", YearColumn = "Year"
  ))
  result <- dashboard_pin_data(pin, data)
  testthat::expect_equal(sort(result$Num_value), as.double(2:19))
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "density.zip")
  dashboard_r_scripts_write_zip(list(pin), archive, data)
  utils::unzip(archive, exdir = directory)
  actual <- r_script_execute(file.path(directory, "01_density.R"), directory)
  testthat::expect_equal(sort(actual$value), as.double(2:19))
  testthat::expect_equal(r_script_canonical(actual), r_script_canonical(r_script_expected(pin, data, data)))
})

testthat::test_that("stale date pins fail clearly before an unusable export is written", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Period = c("2022-23", "2023-24"), Region = c("North", "North"), Value = c("10", "20")),
    "replacement", time_column = "Period", time_kind = "financial_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  pin <- list(type = "line_single", params = list(TimeVariable = "Month", NumericVariable = "Num_value"))
  archive <- file.path(withr::local_tempdir(), "stale.zip")
  testthat::expect_error(dashboard_pin_data(pin, data, data), "unavailable.*Month")
  testthat::expect_error(dashboard_r_scripts_write_zip(list(pin), archive, data, data), "unavailable.*Month")
  testthat::expect_false(file.exists(archive))
})

testthat::test_that("filtered annual line exports keep reference years outside the filter", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Period = rep(c("2022-23", "2023-24"), each = 4),
                   Region = rep("North", 8), Value = as.character(1:8)),
    "reference-years", time_column = "Period", time_kind = "financial_year",
    numeric_columns = "Value", categorical_columns = "Region"
  )$standardized_data
  filtered <- dplyr::filter(data, Financial_Year == "2022-23")
  pin <- list(type = "line_single", params = list(TimeVariable = "Financial_Year", NumericVariable = "Num_value"))
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "line.zip")
  dashboard_r_scripts_write_zip(list(pin), archive, filtered, data)
  utils::unzip(archive, exdir = directory)
  actual <- r_script_execute(file.path(directory, "01_line_single.R"), directory)
  testthat::expect_setequal(as.character(actual$period), c("2022-23", "2023-24"))
  testthat::expect_equal(r_script_canonical(actual), r_script_canonical(r_script_expected(pin, filtered, data)))
})
