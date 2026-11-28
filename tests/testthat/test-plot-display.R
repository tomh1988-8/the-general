display_fixture <- function(dates) {
  data_ingest_uploaded_sheet(
    tibble::tibble(Date = rep(dates, each = 2), Group = rep(c("North", "South"), length(dates)),
                   Value = seq_len(length(dates) * 2)),
    "display-example", date_column = "Date", numeric_columns = "Value", categorical_columns = "Group"
  )$standardized_data
}

display_labels <- function(plot) {
  as.character(plotly::ggplotly(plot)$x$layout$xaxis$ticktext)
}

testthat::test_that("monthly line axes label quarter starts without dropping months", {
  data <- display_fixture(seq(as.Date("2023-04-01"), by = "month", length.out = 12))
  pin <- list(type = "line_single", params = list(TimeVariable = "Month", NumericVariable = "Num_value"))
  plot <- dashboard_pin_plot(pin, data, data)
  testthat::expect_equal(display_labels(plot), c("Apr", "Jul", "Oct", "Jan"))
  testthat::expect_equal(length(unique(plot$data$Month)), 12L)
})

testthat::test_that("monthly milestones use observed months when quarter starts are absent", {
  data <- display_fixture(as.Date(paste0("2023-", c("02", "03", "05", "06", "08", "09", "11", "12"), "-01")))
  pin <- list(type = "line_single", params = list(TimeVariable = "Month", NumericVariable = "Num_value"))
  plot <- dashboard_pin_plot(pin, data, data)
  testthat::expect_equal(display_labels(plot), c("May", "Aug", "Nov", "Feb"))
  testthat::expect_equal(length(unique(plot$data$Month)), 8L)
})

testthat::test_that("long calendar and financial year axes use aligned four-year milestones", {
  data <- display_fixture(as.Date(paste0(1997:2023, "-07-01")))
  for (time in c("Year", "Financial_Year")) {
    pin <- list(type = "line_single", params = list(TimeVariable = time, NumericVariable = "Num_value"))
    plot <- dashboard_pin_plot(pin, data, data)
    expected <- if (time == "Year") {
      c("2000", "2004", "2008", "2012", "2016", "2020")
    } else c("2000-01", "2004-05", "2008-09", "2012-13", "2016-17", "2020-21")
    testthat::expect_equal(display_labels(plot), expected)
    testthat::expect_equal(length(unique(plot$data[[time]])), 27L)
  }
})

testthat::test_that("quarterly area axes use yearly milestones and retain every quarter", {
  data <- display_fixture(seq(as.Date("2019-04-01"), by = "3 months", length.out = 20))
  pins <- list(
    list(type = "area_stacked", params = list(TimeVariable6 = "Year_Quarter", GroupingVar = "Cat_group", NumericVar = "Num_value")),
    list(type = "area_percent", params = list(TimeVariable7 = "Year_Quarter", GroupingVar = "Cat_group"))
  )
  for (pin in pins) {
    plot <- dashboard_pin_plot(pin, data, data)
    testthat::expect_equal(display_labels(plot), c("2020 Q1", "2021 Q1", "2022 Q1", "2023 Q1", "2024 Q1"))
    testthat::expect_equal(length(unique(plot$data$.period_position)), 20L)
  }
})

testthat::test_that("decades of quarters use aligned milestones without dropping points", {
  data <- display_fixture(seq(as.Date("1980-01-01"), by = "3 months", length.out = 180))
  pin <- list(type = "area_percent", params = list(TimeVariable7 = "Year_Quarter", GroupingVar = "Cat_group"))
  plot <- dashboard_pin_plot(pin, data, data)
  testthat::expect_equal(display_labels(plot), paste(c(1980, 1990, 2000, 2010, 2020), "Q1"))
  testthat::expect_equal(length(unique(plot$data$.period_position)), 180L)
})

testthat::test_that("sparse periods and filtered comparisons keep their actual labels", {
  data <- display_fixture(as.Date(paste0(c(2020, 2021, 2025), "-07-01")))
  pin <- list(type = "line_single", params = list(TimeVariable = "Year", NumericVariable = "Num_value"))
  plot <- dashboard_pin_plot(pin, dplyr::filter(data, Year == 2020), data)
  testthat::expect_equal(display_labels(plot), c("2020", "2021", "2025"))
  testthat::expect_equal(sort(unique(ggplot2::ggplot_build(plot)$data[[1]]$x)), c(2020, 2021, 2025))

  # A survey held in Q2 each year has no Q1 observations to use as milestones.
  data <- display_fixture(as.Date(paste0(2010:2023, "-04-01")))
  pin <- list(type = "area_percent", params = list(TimeVariable7 = "Year_Quarter", GroupingVar = "Cat_group"))
  plot <- dashboard_pin_plot(pin, data, data)
  testthat::expect_equal(display_labels(plot), paste(seq(2012, 2020, by = 4), "Q2"))
  testthat::expect_equal(length(unique(plot$data$.period_position)), 14L)
})

testthat::test_that("colour and fill plots support 20 groups and the All comparison", {
  raw <- tidyr::expand_grid(Year = c("2023", "2024"), Group = sprintf("Group %02d", 1:20)) |>
    dplyr::mutate(Value = as.character(dplyr::row_number()))
  data <- data_ingest_uploaded_sheet(
    raw, "many-groups", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Group"
  )$standardized_data
  pins <- list(
    list(type = "line_grouped", params = list(TimeVariable2 = "Year", GroupVar = "Cat_group", NumVar = "Num_value")),
    list(type = "bar_simple", params = list(TimeVariable3 = "Year", GroupVar = "Cat_group", NumVar = "Num_value"))
  )
  for (i in seq_along(pins)) {
    plot <- dashboard_pin_plot(pins[[i]], data, data)
    testthat::expect_no_warning(built <- ggplot2::ggplot_build(plot))
    aesthetic <- if (i == 1L) "colour" else "fill"
    testthat::expect_equal(length(unique(built$data[[1]][[aesthetic]])), if (i == 1L) 21L else 20L)
  }
})
