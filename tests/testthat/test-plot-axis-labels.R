testthat::test_that("Y-axis labels use plain numbers, K, M and then scientific notation", {
  data <- data_ingest_uploaded_sheet(
    tibble::tibble(Year = c("2023", "2024"), Group = c("North", "North"), Value = c("10123", "988876")),
    "axis-labels", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Group"
  )$standardized_data
  pin <- list(type = "line_single", params = list(TimeVariable = "Year", NumericVariable = "Num_value"))
  plot <- dashboard_pin_plot(pin, data, data)
  scale <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y$scale
  testthat::expect_equal(
    scale$get_labels(c(-10400000, -10100, -9999, 0, 0.000001, 9999, 10000, 10100,
                       988900, 10400000, 999000000, 1000000000, 2500000000, NA_real_)),
    c("-10.4M", "-10.1K", "-9999", "0", "0.000001", "9999", "10.0K", "10.1K",
      "988.9K", "10.4M", "999.0M", "1e+09", "2.5e+09", NA_character_)
  )
  testthat::expect_equal(scale$get_labels(c(1000000000, 1001000000, 1002000000)),
                         c("1e+09", "1.001e+09", "1.002e+09"))
})

testthat::test_that("density X labels use the shared compact labels without changing hover values", {
  fixture <- r_script_fixture()
  pin <- r_script_pins()[[9]]
  plot <- dashboard_pin_plot(pin, fixture$filtered, fixture$all)
  scale <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$scale
  testthat::expect_equal(
    scale$get_labels(c(-10400000, 0, 9999, 10100, 10400000, 1000000000, 2500000000)),
    c("-10.4M", "0", "9999", "10.1K", "10.4M", "1e+09", "2.5e+09")
  )
  original <- suppressMessages(plot + ggplot2::scale_x_continuous())
  traces <- function(plot) lapply(plotly::ggplotly(plot)$x$data, function(trace) trace[c("x", "y", "text")])
  testthat::expect_equal(traces(plot), traces(original))
})

testthat::test_that("bar and area X-axis labels tilt while other graph axes stay horizontal", {
  fixture <- r_script_fixture()
  for (pin in r_script_pins()) {
    plot <- dashboard_pin_plot(pin, fixture$filtered, fixture$all)
    widget <- plotly::ggplotly(plot)
    tilted <- pin$type %in% c("bar_simple", "bar_stacked", "bar_grouped", "area_stacked", "area_percent")
    angle <- widget$x$layout$xaxis$tickangle %||% 0
    testthat::expect_equal(angle, if (tilted) -45 else 0, info = pin$type)
  }
})

testthat::test_that("every graph keeps compact Y-axis labels and its original hover values", {
  fixture <- r_script_fixture()
  fixture$filtered$Num_value <- fixture$filtered$Num_value * 10000
  fixture$all$Num_value <- fixture$all$Num_value * 10000
  for (pin in r_script_pins()) {
    plot <- dashboard_pin_plot(pin, fixture$filtered, fixture$all)
    # A default numeric scale reproduces the previous hover formatting. Compare
    # the actual Plotly traces to ensure label changes never rescale the data.
    original <- suppressMessages(plot + ggplot2::scale_y_continuous())
    before <- plotly::ggplotly(original, tooltip = c("x", "y", "fill", "colour"))
    after <- plotly::ggplotly(plot, tooltip = c("x", "y", "fill", "colour"))
    observations <- function(widget) lapply(widget$x$data, function(trace) trace[c("x", "y", "text")])
    testthat::expect_equal(observations(after), observations(before), info = pin$type)
    scale <- ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y$scale
    testthat::expect_equal(scale$get_labels(c(9999, 10100, 10400000, 1000000000)),
                           c("9999", "10.1K", "10.4M", "1e+09"), info = pin$type)
  }
})
