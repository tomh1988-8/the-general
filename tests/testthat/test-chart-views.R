test_that("a density view retains its pooled trim and selected groups", {
  data <- tibble::tibble(
    FY = "2024-25", Region = rep(c("Wales", "London"), each = 50), Entries = 1:100
  )
  view <- chart_view("density", list(group = "Region", value = "Entries", year_column = "FY"),
                     year = "2024-25", visible_groups = "London")
  actual <- chart_data(view, data)
  expect_identical(as.character(unique(actual$Region)), "London")
  expect_equal(actual$Entries, 51:95)
  scale <- ggplot2::ggplot_build(chart_plot(view, actual))$layout$panel_params[[1]]$x$scale
  expect_equal(scale$get_labels(c(10000, 1000000, 1000000000)), c("10.0K", "1.0M", "1e+09"))
})

test_that("line and bar views keep their distinct summaries at the shared chart seam", {
  data <- tibble::tibble(Year = 2024L, Region = "North", Entries = c(10, 20, 30, 40, 1000))
  columns <- list(time = "Year", group = "Region", value = "Entries")
  line <- chart_data(chart_view("line_grouped", columns), data, data)
  bar <- chart_data(chart_view("bar_simple", columns), data)
  expect_equal(line$Mean[as.character(line$Region) == "North"], 30)
  expect_equal(line$Mean[as.character(line$Region) == "All"], 30)
  expect_equal(bar$Mean, 220)
  expect_equal(bar$Median, 30)
  expect_equal(bar[["n()"]], 5)
})

test_that("selected percentage bands keep the original population denominator", {
  data <- tibble::tibble(Year = rep(2023:2024, each = 6), Region = rep(c("Wales", "Wales", "London", rep("Scotland", 3)), 2))
  view <- chart_view("area_percent", list(time = "Year", group = "Region"),
                     visible_groups = c("Wales", "London"))
  actual <- chart_data(view, data)
  expect_equal(actual$Percentage[as.character(actual$Condition) == "Wales"], c(33.33, 33.33))
  expect_equal(actual$Percentage[as.character(actual$Condition) == "London"], c(16.67, 16.67))
  expect_equal(actual$n, rep(6, 4))
  expect_no_warning(ggplot2::ggplot_build(chart_plot(view, actual)))
})

test_that("single-line comparison labels survive conversion to Plotly traces", {
  data <- tibble::tibble(Year = c(2023L, 2023L, 2024L, 2024L), Entries = c(1, 2, 3, 4))
  view <- chart_view("line_single", list(time = "Year", value = "Entries"))
  plot <- chart_plot(view, chart_data(view, data[c(1, 3), ], data))
  widget <- plotly::ggplotly(plot)
  expect_setequal(vapply(widget$x$data, function(trace) trace$name, character(1)),
                  c("Entries: All", "Entries: Filtered"))
})

test_that("one source column can fill both scatter axes and both bar grouping roles", {
  data <- tibble::tibble(Year = 2024L, Region = c("North", "North", "South", "South"), Entries = 1:4)
  scatter <- chart_view("scatter", list(group = "Region", x = "Entries", y = "Entries"))
  points <- chart_data(scatter, data)
  expect_equal(names(points), c("Region", "Entries"))
  built <- ggplot2::ggplot_build(chart_plot(scatter, points))$data[[1]]
  expect_equal(built$x, 1:4)
  expect_equal(built$y, 1:4)

  bar <- chart_view("bar_stacked", list(time = "Year", group = "Region", group2 = "Region", value = "Entries"))
  summary <- chart_data(bar, data)
  expect_equal(names(summary), c("Year", "Region", "Mean", "Median", "n()"))
  expect_equal(summary$Mean, c(1.5, 3.5))
  expect_no_error(ggplot2::ggplot_build(chart_plot(bar, summary)))
})

test_that("density, proportional area and scatter views retain their compact legends", {
  fixture <- r_script_fixture()
  pins <- r_script_pins()
  for (i in c(7L, 8L, 9L)) {
    plot <- dashboard_pin_plot(pins[[i]], fixture$filtered, fixture$all)
    expect_equal(plot$theme$legend.text$size, 8, info = pins[[i]]$type)
    if (i == 8L) {
      expect_s3_class(plot$theme$legend.background, "element_blank")
      expect_s3_class(plot$theme$legend.key, "element_blank")
    }
  }
})

test_that("interactive chart hover text retains source column names and group values", {
  fixture <- r_script_fixture()
  measures <- c(rep("Mean", 6), "Percentage", "Num_x", "Num_value")
  groups <- c(NA, "Cat_group", "Cat_group", "Cat_subgroup", "Cat_subgroup",
              "Cat_group", "Condition", "Cat_group", "Cat_group")
  for (i in seq_along(r_script_pins())) {
    pin <- r_script_pins()[[i]]
    tooltip <- if (i == 1L) c("x", "y") else
      if (i %in% c(2L, 8L)) c("x", "y", "colour") else c("x", "y", "fill")
    plot <- dashboard_pin_plot(pin, fixture$filtered, fixture$all)
    widget <- plotly::ggplotly(plot, tooltip = tooltip)
    text <- paste(unlist(lapply(widget$x$data, function(trace) trace$text)), collapse = "\n")
    expect_match(text, paste0(measures[[i]], ":"), fixed = TRUE, info = pin$type)
    if (!is.na(groups[[i]])) {
      expect_match(text, paste0(groups[[i]], ":"), fixed = TRUE, info = pin$type)
    }
  }
})

test_that("legacy percentage views retain unused factor periods and their spacing", {
  periods <- list(Month = month.abb[c(4:12, 1:3)], DOTW = c("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"))
  for (time in names(periods)) {
    labels <- periods[[time]]
    data <- tibble::tibble(Region = rep(c("North", "South"), 2))
    data[[time]] <- ordered(rep(labels[c(1, length(labels))], each = 2), levels = labels)
    view <- chart_view("area_percent", list(time = time, group = "Region"))
    actual <- chart_data(view, data)
    expect_identical(levels(actual$Time), labels)
    plot <- chart_plot(view, actual)
    expect_equal(sort(unique(plot$data$.period_position)), c(1, length(labels)))
    expect_equal(as.character(plotly::ggplotly(plot)$x$layout$xaxis$ticktext), labels)
  }
})
