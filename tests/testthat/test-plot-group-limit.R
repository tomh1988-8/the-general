testthat::test_that("a 100-group chart shows guidance and a filtered 12-group chart renders", {
  raw <- tidyr::expand_grid(Year = c("2023", "2024"), Group = sprintf("Group %03d", 1:100)) |>
    dplyr::mutate(Value = as.character(dplyr::row_number()))
  data <- data_ingest_uploaded_sheet(
    raw, "group-limit", time_column = "Year", time_kind = "calendar_year",
    numeric_columns = "Value", categorical_columns = "Group"
  )$standardized_data
  pin <- list(type = "bar_simple", params = list(TimeVariable3 = "Year", GroupVar = "Cat_group", NumVar = "Num_value"))

  plot <- dashboard_pin_plot(pin, data, data)
  widget <- plotly::plotly_build(plotly_general(plot))
  message <- widget$x$layout$annotations[[1]]$text
  testthat::expect_match(message, "100 groups", fixed = TRUE)
  testthat::expect_match(message, "Home", fixed = TRUE)
  testthat::expect_match(message, "table view", fixed = TRUE)
  testthat::expect_false(any(vapply(widget$x$data, function(trace) isTRUE(trace$visible), logical(1))))
  testthat::expect_equal(nrow(dashboard_pin_data(pin, data, data)), 100L)

  filtered <- dplyr::filter(data, Cat_group %in% sprintf("Group %03d", 1:12))
  # Home filtering deliberately retains the original factor levels.
  testthat::expect_equal(nlevels(filtered$Cat_group), 100L)
  plot <- dashboard_pin_plot(pin, filtered, data)
  testthat::expect_no_warning(built <- ggplot2::ggplot_build(plot))
  testthat::expect_equal(nrow(built$data[[1]]), 12L)
  testthat::expect_equal(nrow(dashboard_pin_data(pin, filtered, data)), 12L)
})

testthat::test_that("20 groups are allowed and 21 are hidden for every grouped graph", {
  fixture <- group_limit_fixture()
  for (pin in r_script_pins()[-1]) {
    for (count in c(20L, 21L)) {
      data <- dplyr::filter(fixture$all, Cat_group %in% sprintf("Group %03d", seq_len(count)))
      plot <- dashboard_pin_plot(pin, data, fixture$all)
      widget <- plotly::plotly_build(plotly_general(plot))
      if (count == 20L) {
        testthat::expect_true(any(vapply(widget$x$data, function(trace) !isFALSE(trace$visible), logical(1))), info = pin$type)
      } else {
        testthat::expect_match(widget$x$layout$annotations[[1]]$text, "21 groups", fixed = TRUE)
      }
    }
  }
  # The ungrouped summary does not acquire a limit from unrelated categories.
  testthat::expect_no_error(ggplot2::ggplot_build(dashboard_pin_plot(r_script_pins()[[1]], fixture$all, fixture$all)))
})

testthat::test_that("the second bar grouping field is checked and unused levels are ignored", {
  fixture <- group_limit_fixture()
  swapped <- fixture$all |>
    dplyr::mutate(Cat_group = fixture$all$Cat_subgroup, Cat_subgroup = fixture$all$Cat_group)
  for (pin in r_script_pins()[4:5]) {
    widget <- plotly::plotly_build(plotly_general(dashboard_pin_plot(pin, swapped, swapped)))
    testthat::expect_match(widget$x$layout$annotations[[1]]$text, "100 groups", fixed = TRUE)
  }
  data <- tibble::tibble(
    Group = factor(sprintf("Group %03d", 1:12), levels = sprintf("Group %03d", 1:100)), Mean = 1:12
  )
  plot <- chart_plot(chart_view("bar_simple", list(group = "Group", value = "Value")), data)
  testthat::expect_equal(nrow(ggplot2::ggplot_build(plot)$data[[1]]), 12L)
})

testthat::test_that("every grouped graph recovers when 100 categories are filtered to 12", {
  fixture <- group_limit_fixture()
  for (pin in r_script_pins()[-1]) {
    hidden <- plotly::plotly_build(plotly_general(dashboard_pin_plot(pin, fixture$all, fixture$all)))
    testthat::expect_match(hidden$x$layout$annotations[[1]]$text, "100 groups", fixed = TRUE, info = pin$type)
    testthat::expect_false(hidden$x$layout$xaxis$visible, info = pin$type)
    testthat::expect_gt(nrow(dashboard_pin_data(pin, fixture$all, fixture$all)), 20L)
    visible <- plotly::plotly_build(plotly_general(dashboard_pin_plot(pin, fixture$filtered, fixture$all)))
    testthat::expect_true(any(vapply(visible$x$data, function(trace) !isFALSE(trace$visible), logical(1))), info = pin$type)
    testthat::expect_false(grepl("100 groups", visible$x$layout$title$text %||% "", fixed = TRUE))
  }
})
