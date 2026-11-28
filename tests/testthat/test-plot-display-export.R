testthat::test_that("standalone plots preserve the dashboard milestones and all analysis rows", {
  cases <- list(
    list(time = "Month", dates = seq(as.Date("2023-04-01"), by = "month", length.out = 12),
         labels = c("Apr", "Jul", "Oct", "Jan"), type = "line_single"),
    list(time = "Month", dates = as.Date(paste0("2023-", c("02", "03", "05", "06", "08", "09", "11", "12"), "-01")),
         labels = c("May", "Aug", "Nov", "Feb"), type = "line_single"),
    list(time = "Year", dates = as.Date(paste0(1997:2023, "-07-01")),
         labels = as.character(seq(2000, 2020, by = 4)), type = "line_grouped"),
    list(time = "Financial_Year", dates = as.Date(paste0(1997:2023, "-07-01")),
         labels = c("2000-01", "2004-05", "2008-09", "2012-13", "2016-17", "2020-21"), type = "line_single"),
    list(time = "Year_Quarter", dates = seq(as.Date("2019-04-01"), by = "3 months", length.out = 20),
         labels = paste(2020:2024, "Q1"), type = "area_stacked"),
    list(time = "Year_Quarter", dates = seq(as.Date("1980-01-01"), by = "3 months", length.out = 180),
         labels = paste(seq(1980, 2020, by = 10), "Q1"), type = "area_percent")
  )
  directory <- withr::local_tempdir()
  for (case in cases) {
    data <- data_ingest_uploaded_sheet(
      tibble::tibble(Date = rep(case$dates, each = 2), Group = rep(c("North", "South"), length(case$dates)),
                     Value = seq_len(length(case$dates) * 2)),
      "export-milestones", date_column = "Date", numeric_columns = "Value", categorical_columns = "Group"
    )$standardized_data
    pin <- list(type = case$type, params = switch(case$type,
      line_single = list(TimeVariable = case$time, NumericVariable = "Num_value"),
      line_grouped = list(TimeVariable2 = case$time, GroupVar = "Cat_group", NumVar = "Num_value"),
      area_stacked = list(TimeVariable6 = case$time, GroupingVar = "Cat_group", NumericVar = "Num_value"),
      area_percent = list(TimeVariable7 = case$time, GroupingVar = "Cat_group")
    ))
    # Include a filtered line whose All reference extends beyond the filter.
    filtered <- if (case$type == "line_grouped") dplyr::filter(data, Year <= 2005) else data
    archive <- file.path(directory, "milestones.zip")
    dashboard_r_scripts_write_zip(list(pin), archive, filtered, data)
    utils::unzip(archive, exdir = directory)
    script <- file.path(directory, dashboard_r_scripts_filename(pin, 1))
    # The probe observes the real exported plot in its independent R process.
    cat("\nwrite.csv(data.frame(label = ggplot2::ggplot_build(plot)$layout$panel_params[[1]]$x$get_labels()), 'axis.csv', row.names = FALSE)\n",
        file = script, append = TRUE)
    actual <- r_script_execute(script, directory)
    labels <- readr::read_csv(file.path(directory, "axis.csv"), col_types = "c")$label
    testthat::expect_equal(labels, case$labels, info = paste(case$type, case$time))
    testthat::expect_equal(r_script_canonical(actual),
                           r_script_canonical(r_script_expected(pin, filtered, data)))
  }
})
