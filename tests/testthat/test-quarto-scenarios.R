test_that("Quarto reports retain annual-only periods, filtered reference years and latest bars", {
  for (kind in c("calendar_year", "financial_year")) {
    annual <- tidyr::expand_grid(Period = c("2022", "2023"),
                                 Group = c("North", "South"),
                                 Subgroup = c("Alpha", "Beta"), observation = 1:8) |>
      dplyr::mutate(
        Value = as.character(observation * 10 + ifelse(Period == "2023", 100, 0)),
        X = as.character(observation), Y = as.character(observation * 2),
        Period = if (kind == "financial_year") paste0(Period, "-", as.integer(Period) - 1999L) else Period
      )
    data <- data_ingest_uploaded_sheet(
      annual, "quarto-annual", time_column = "Period", time_kind = kind,
      numeric_columns = c("Value", "X", "Y"), categorical_columns = c("Group", "Subgroup")
    )$standardized_data
    column <- if (kind == "calendar_year") "Year" else "Financial_Year"
    first <- if (kind == "calendar_year") "2022" else "2022-23"
    filtered <- data[as.character(data[[column]]) == first, ]
    pins <- r_script_pins()
    for (i in seq_along(pins)) {
      time_parameter <- names(pins[[i]]$params)[startsWith(names(pins[[i]]$params), "TimeVariable")]
      if (length(time_parameter)) pins[[i]]$params[[time_parameter]] <- column
    }
    pins[[9]]$params$YearColumn <- column
    pins[[9]]$params$Year <- first
    directory <- withr::local_tempdir()
    archive <- file.path(directory, "annual.zip")
    dashboard_quarto_write_zip(pins, archive, filtered, data)
    utils::unzip(archive, exdir = directory)
    for (i in seq_along(pins)) {
      actual <- quarto_export_execute(file.path(directory, dashboard_quarto_filename(pins[[i]], i)), directory)
      expect_equal(r_script_canonical(actual$data),
                   r_script_canonical(r_script_expected(pins[[i]], filtered, data)),
                   tolerance = 1e-8, info = paste(kind, pins[[i]]$type))
      if (i %in% c(1L, 2L)) {
        expect_setequal(as.character(actual$data$period),
                         if (kind == "calendar_year") c("2022", "2023") else c("2022-23", "2023-24"))
      }
      if (i %in% 3:5) expect_true(all(as.character(actual$data$period) == first))
      if (i == 3L) expect_equal(actual$data$mean, c(45, 45))
    }
  }
})

test_that("Quarto grouped plots show guidance for 100 groups and render after filtering to 12", {
  fixture <- group_limit_fixture()
  pins <- r_script_pins()[-1]
  for (filtered in c(FALSE, TRUE)) {
    data <- if (filtered) fixture$filtered else fixture$all
    directory <- withr::local_tempdir()
    archive <- file.path(directory, "groups.zip")
    dashboard_quarto_write_zip(pins, archive, data, fixture$all)
    utils::unzip(archive, exdir = directory)
    for (i in seq_along(pins)) {
      actual <- quarto_export_execute(file.path(directory, dashboard_quarto_filename(pins[[i]], i)), directory)
      if (filtered) {
        expect_false(grepl("groups; graphs show", actual$display$title, fixed = TRUE))
      } else {
        expect_match(actual$display$title, "100 groups", fixed = TRUE)
        expect_match(actual$display$title, "Home", fixed = TRUE)
        expect_match(actual$display$title, "table view", fixed = TRUE)
      }
      expect_equal(r_script_canonical(actual$data),
                   r_script_canonical(r_script_expected(pins[[i]], data, fixture$all)),
                   tolerance = 1e-8, info = paste(pins[[i]]$type, filtered))
    }
  }
})

test_that("Quarto preserves quoted settings, large deterministic samples and surplus values", {
  fixture <- r_script_fixture()
  data <- dplyr::bind_rows(fixture$all, fixture$all, fixture$all, fixture$all)
  names(data)[names(data) == "Cat_group"] <- "Group 'quoted' / \\ été"
  data$Num_Surplus <- data$Num_value
  pins <- r_script_pins()[c(1, 3, 8)]
  pins[[1]]$params$NumericVariable <- "Num_Surplus"
  for (i in 2:3) pins[[i]]$params$GroupVar <- "Group 'quoted' / \\ été"
  for (i in seq_along(pins)) pins[[i]]$title <- "Analyst's \"quoted\" title\nÉté / \\ report"
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "quoted.zip")
  dashboard_quarto_write_zip(pins, archive, data, data)
  utils::unzip(archive, exdir = directory)
  for (i in seq_along(pins)) {
    document <- file.path(directory, dashboard_quarto_filename(pins[[i]], i))
    actual <- quarto_export_execute(document, directory)
    expect_equal(r_script_canonical(actual$data),
                 r_script_canonical(r_script_expected(pins[[i]], data, data)), tolerance = 1e-8)
    expect_identical(actual$display$title, pins[[i]]$title)
    expect_equal(actual$display$y_labels, c("9999", "10.1K", "10.4M", "1e+09"))
    if (i == 1L) expect_false("series" %in% names(actual$data))
    if (i == 2L) expect_equal(actual$display$angle, 45)
    if (i == 3L) {
      expect_equal(nrow(actual$data), 1000L)
      repeated <- quarto_export_execute(document, directory)
      expect_equal(actual$data, repeated$data)
    }
  }
})

test_that("Quarto refuses unsupported and stale pins before writing an archive", {
  fixture <- r_script_fixture()
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "invalid.zip")
  expect_error(dashboard_quarto_write_zip(list(list(type = "unknown", params = list())), archive,
                                          fixture$all), "Unsupported pin type", fixed = TRUE)
  expect_false(file.exists(archive))
  pin <- r_script_pins()[[1]]
  pin$params$TimeVariable <- "Missing_period"
  expect_error(dashboard_quarto_write_zip(list(pin), archive, fixture$all, fixture$all),
               "unavailable.*Missing_period")
  expect_false(file.exists(archive))
})
