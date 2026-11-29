testthat::test_that("standalone plots retain compact Y labels and the selected X-label tilt", {
  fixture <- r_script_fixture()
  directory <- withr::local_tempdir()
  pins <- r_script_pins()
  archive <- file.path(directory, "labels.zip")
  dashboard_r_scripts_write_zip(pins, archive, fixture$filtered, fixture$all)
  utils::unzip(archive, exdir = directory)
  for (i in seq_along(pins)) {
    pin <- pins[[i]]
    script <- file.path(directory, dashboard_r_scripts_filename(pin, i))
    # Observe the generated plot in its own R process, without the app loaded.
    cat("\nsaveRDS(list(labels = ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$y$scale$get_labels(c(9999, 10100, 10400000, 1000000000)), angle = plot$theme$axis.text.x$angle), 'axis-display.rds')\n",
        file = script, append = TRUE)
    actual <- r_script_execute(script, directory)
    display <- readRDS(file.path(directory, "axis-display.rds"))
    testthat::expect_equal(display$labels, c("9999", "10.1K", "10.4M", "1e+09"), info = pin$type)
    tilted <- pin$type %in% c("bar_simple", "bar_stacked", "bar_grouped", "area_stacked", "area_percent")
    testthat::expect_equal(display$angle %||% 0, if (tilted) 45 else 0, info = pin$type)
    testthat::expect_equal(r_script_canonical(actual),
                           r_script_canonical(r_script_expected(pin, fixture$filtered, fixture$all)))
  }
})

testthat::test_that("density R and Quarto downloads retain compact X labels", {
  fixture <- r_script_fixture()
  pin <- r_script_pins()[[9]]
  directory <- withr::local_tempdir()
  probe <- paste0(
    "saveRDS(ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$scale$get_labels(",
    "c(9999, 10100, 10400000, 1000000000)), 'density-x-labels.rds')"
  )
  for (format in c("r", "quarto")) {
    archive <- file.path(directory, paste0(format, ".zip"))
    dashboard_export_write_zip(list(pin), archive, fixture$filtered, fixture$all, format)
    utils::unzip(archive, exdir = directory)
    if (format == "r") {
      script <- file.path(directory, "01_density.R")
      cat("\n", probe, "\n", file = script, append = TRUE)
      r_script_execute(script, directory)
    } else {
      document <- file.path(directory, "01_density.qmd")
      cat("\n```{r}\n", probe, "\n```\n", file = document, append = TRUE)
      quarto_export_execute(document, directory)
    }
    expect_equal(readRDS(file.path(directory, "density-x-labels.rds")),
                 c("9999", "10.1K", "10.4M", "1e+09"), info = format)
  }
})
