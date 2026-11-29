test_that("pinned densities retain the groups selected in the Plotly legend", {
  fixture <- r_script_fixture()
  pin <- r_script_pins()[[9]]
  pin$params$VisibleGroups <- "East"

  data <- dashboard_pin_data(pin, fixture$filtered, fixture$all)
  expect_identical(unique(as.character(data$Cat_group)), "East")
})

test_that("legend selections work across every dashboard graph and preserve group colours", {
  fixture <- r_script_fixture()
  selected <- c("Num_value: Filtered", "East", "East", "Beta", "Beta", "East", "East", "East", "East")
  columns <- c("Category", "Cat_group", "Cat_group", "Cat_subgroup", "Cat_subgroup",
               "Cat_group", "Condition", "Cat_group", "Cat_group")
  for (i in seq_along(r_script_pins())) {
    pin <- r_script_pins()[[i]]
    # Both subgroups must be present when testing stacked and grouped bars.
    data <- if (i %in% c(4L, 5L)) fixture$all else fixture$filtered
    before <- dashboard_pin_plot(pin, data, fixture$all)
    pin$params$VisibleGroups <- selected[[i]]
    actual <- dashboard_pin_data(pin, data, fixture$all)
    expect_identical(unique(as.character(actual[[columns[[i]]]])), selected[[i]], info = pin$type)

    after <- dashboard_pin_plot(pin, data, fixture$all)
    aesthetic <- if (i %in% c(1L, 2L, 8L)) "colour" else "fill"
    old_scale <- ggplot2::ggplot_build(before)$plot$scales$get_scales(aesthetic)
    new_scale <- ggplot2::ggplot_build(after)$plot$scales$get_scales(aesthetic)
    expect_equal(as.character(new_scale$get_breaks()), selected[[i]], info = pin$type)
    expect_equal(new_scale$map(selected[[i]]), old_scale$map(selected[[i]]), info = pin$type)
  }
})

test_that("R and Quarto exports retain legend selections across every graph type", {
  fixture <- r_script_fixture()
  selected <- c("Num_value: Filtered", "East", "East", "Beta", "Beta", "East", "East", "East", "East")
  for (i in seq_along(r_script_pins())) {
    pin <- r_script_pins()[[i]]
    pin$params$VisibleGroups <- selected[[i]]
    expected <- if (i == 1L) "Filtered" else selected[[i]]
    column <- if (i == 1L) "series" else if (i %in% c(4L, 5L)) "subgroup" else "group"
    data <- if (i == 1L) fixture$filtered else fixture$all
    for (format in c("r", "quarto")) {
      directory <- withr::local_tempdir()
      archive <- file.path(directory, paste0(format, ".zip"))
      dashboard_export_write_zip(list(pin), archive, data, fixture$all, format)
      utils::unzip(archive, exdir = directory)
      actual <- if (format == "r") {
        r_script_execute(file.path(directory, dashboard_r_scripts_filename(pin, 1)), directory)
      } else {
        quarto_export_execute(file.path(directory, dashboard_quarto_filename(pin, 1)), directory)$data
      }
      expect_equal(unique(as.character(actual[[column]])), expected, info = paste(pin$type, format))
    }
  }
})

test_that("legend selection preserves density trimming and percentage denominators", {
  density_data <- tibble::tibble(
    Financial_Year = "2024-25", Cat_region = rep(c("Wales", "London"), each = 50),
    Num_value = 1:100
  )
  pin <- list(type = "density", params = list(
    GroupVar = "Cat_region", NumVar = "Num_value", Year = "2024-25", VisibleGroups = "London"
  ))
  actual <- dashboard_pin_data(pin, density_data)
  expect_equal(actual$Num_value, 51:95)

  percentage_data <- tibble::tibble(Year = 2024, Cat_region = c("Wales", "Wales", "London", rep("Scotland", 3)))
  pin <- list(type = "area_percent", params = list(
    TimeVariable7 = "Year", GroupingVar = "Cat_region", VisibleGroups = c("Wales", "London")
  ))
  actual <- dashboard_pin_data(pin, percentage_data)
  expect_equal(actual$Percentage[as.character(actual$Condition) == "Wales"], 33.33)
  expect_equal(actual$Percentage[as.character(actual$Condition) == "London"], 16.67)
})

test_that("hiding every legend group creates empty pins rather than restoring all groups", {
  fixture <- r_script_fixture()
  for (pin in r_script_pins()) {
    pin$params$VisibleGroups <- character()
    actual <- dashboard_pin_data(pin, fixture$filtered, fixture$all)
    expect_equal(nrow(actual), 0L, info = pin$type)
    expect_no_error(ggplot2::ggplot_build(dashboard_pin_plot(pin, fixture$filtered, fixture$all)))
  }
})
