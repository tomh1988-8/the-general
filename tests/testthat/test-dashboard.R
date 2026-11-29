test_that("dashboard pin parameter labels are readable", {
  params <- list(
    TimeVariable = "Month",
    NumericVariable = "Num_Score",
    GroupVar = c("Cat_Group", "Cat_Status")
  )

  label <- dashboard_pin_params_label(params)

  expect_equal(
    label,
    "TimeVariable: Month, NumericVariable: Num_Score, GroupVar: Cat_Group, Cat_Status"
  )
})

test_that("dashboard pins table handles empty and populated pin lists", {
  empty <- dashboard_pin_table_data(list())

  expect_equal(names(empty), "Message")
  expect_equal(empty$Message, "No views pinned yet.")

  pins <- list(
    list(
      type = "bar_simple",
      title = "Simple bar",
      params = list(
        TimeVariable3 = "Month",
        GroupVar = "Cat_Group",
        NumVar = "Num_Value"
      ),
      caption = as.Date("2026-06-06")
    )
  )

  populated <- dashboard_pin_table_data(pins, ns = identity)

  expect_equal(
    names(populated),
    c("Type", "Date", "Remove")
  )
  expect_equal(populated$Type, "bar_simple")
  expect_equal(populated$Date, "2026-06-06")
  expect_match(populated$Remove, "remove_pin")
  expect_match(populated$Remove, "trash")
})

test_that("dashboard area percentage pins use modern reactive data", {
  pin <- list(
    type = "area_percent",
    params = list(
      TimeVariable7 = "Year",
      GroupingVar = "Cat_Group"
    )
  )

  rv_data <- tibble::tibble(Year = c(2024L, 2024L), Cat_Group = c("North", "South"))

  out <- dashboard_pin_data(
    pin = pin,
    rv_data = rv_data,
    rv_unfiltered = NULL
  )

  expect_equal(out$Time, c(2024, 2024))
  expect_equal(out$Condition, factor(c("North", "South")))
  expect_equal(out$Percentage, c(50, 50))
})

test_that("dashboard remove input removes the selected pin", {
  rv <- shiny::reactiveValues(
    data = tibble::tibble(x = 1),
    unfiltered = tibble::tibble(x = 1)
  )

  pins <- shiny::reactiveVal(list(
    list(
      type = "bar_simple",
      title = "First",
      params = list()
    ),
    list(
      type = "bar_simple",
      title = "Second",
      params = list()
    )
  ))

  shiny::testServer(
    mod_my_dashboard_server,
    args = list(
      rv = rv,
      pins = pins
    ),
    {
      session$setInputs(remove_pin = 1)

      expect_equal(length(pins()), 1L)
      expect_equal(pins()[[1]]$title, "Second")
    }
  )
})

test_that("pin module captures dashboard pin metadata", {
  pins <- shiny::reactiveVal(list())

  shiny::testServer(
    pinModuleServer,
    args = list(
      render_fn = function(output, session, out_id) {
        output[[out_id]] <- shiny::renderText("ok")
      },
      type = "unit_pin",
      params_r = shiny::reactive(list(a = 1)),
      title_r = shiny::reactive("Unit pin"),
      pins = pins
    ),
    {
      session$setInputs(pin = 1)

      expect_equal(length(pins()), 1L)
      expect_equal(pins()[[1]]$type, "unit_pin")
      expect_equal(pins()[[1]]$params, list(a = 1))
      expect_equal(pins()[[1]]$title, "Unit pin")
    }
  )
})

test_that("pinning retains the current legend selection without leaking it into later pins", {
  pins <- shiny::reactiveVal(list())
  shiny::testServer(pinModuleServer, args = list(
    render_fn = function(output, session, out_id) {
      output[[out_id]] <- shiny::renderText("chart")
    },
    view_r = shiny::reactive(chart_view("density",
      list(group = "Cat_region", value = "Num_entries", year_column = "Financial_Year"),
      year = "2024-25")),
    pins = pins
  ), {
    session$setInputs(legend = list(
      visible = c("Wales", "London", "Yorkshire"), hidden = "Scotland"
    ), pin = 1)
    expect_equal(pins()[[1]]$options$visible_groups, c("Wales", "London", "Yorkshire"))

    session$setInputs(legend = list(visible = list(), hidden = c("Wales", "Scotland")), pin = 2)
    expect_identical(pins()[[2]]$options$visible_groups, character())

    session$setInputs(legend = list(visible = c("Wales", "Scotland"), hidden = list()), pin = 3)
    expect_null(pins()[[3]]$options$visible_groups)
    expect_equal(pins()[[1]]$options$visible_groups, c("Wales", "London", "Yorkshire"))
  })
})

test_that("an all-hidden line stays empty when Home no longer needs a comparison series", {
  fixture <- r_script_fixture()
  pin <- r_script_pins()[[1]]
  pin$params$VisibleGroups <- character()
  expect_equal(nrow(dashboard_pin_data(pin, fixture$all, fixture$all)), 0L)
})

test_that("standalone line exports keep an empty legend selection without a comparison", {
  fixture <- r_script_fixture()
  pin <- r_script_pins()[[1]]
  pin$params$VisibleGroups <- character()
  for (format in c("r", "quarto")) {
    directory <- withr::local_tempdir()
    archive <- file.path(directory, paste0(format, ".zip"))
    dashboard_export_write_zip(list(pin), archive, fixture$all, fixture$all, format)
    utils::unzip(archive, exdir = directory)
    actual <- if (format == "r") {
      r_script_execute(file.path(directory, "01_line_single.R"), directory)
    } else {
      quarto_export_execute(file.path(directory, "01_line_single.qmd"), directory)$data
    }
    expect_equal(nrow(actual), 0L, info = format)
  }
})

testthat::test_that("dashboard R script export filenames are stable", {
  pin <- list(
    type = "bar_simple",
    title = "Simple bar",
    params = list(
      TimeVariable3 = "Month",
      GroupVar = "Cat_Group",
      NumVar = "Num_Value"
    )
  )

  testthat::expect_equal(
    dashboard_r_scripts_filename(pin, 1),
    "01_bar_simple.R"
  )
})

testthat::test_that("dashboard R scripts are standalone and avoid shiny globals", {
  pin <- list(
    type = "area_percent",
    title = "Area percent",
    params = list(
      TimeVariable7 = "Year",
      GroupingVar = "Cat_Group"
    )
  )

  script <- paste(
    dashboard_r_scripts_script_text(pin, 1),
    collapse = "\n"
  )

  testthat::expect_match(script, "readr::read_csv")
  testthat::expect_false(grepl("library\\(thegeneral\\)", script))
  testthat::expect_false(grepl("shiny_df", script, fixed = TRUE))
  testthat::expect_false(grepl("shiny::", script, fixed = TRUE))
})

testthat::test_that("dashboard R script zip writer creates one script per pin", {
  pin_list <- list(
    list(
      type = "bar_simple",
      title = "Simple bar",
      params = list(
        TimeVariable3 = "Month",
        GroupVar = "Cat_Group",
        NumVar = "Num_Value"
      )
    ),
    list(
      type = "scatter",
      title = "Scatter",
      params = list(
        GroupVar = "Cat_Group",
        X = "Num_X",
        Y = "Num_Y"
      )
    )
  )

  out_file <- tempfile(fileext = ".zip")

  dashboard_r_scripts_write_zip(
    pin_list = pin_list,
    file = out_file
  )

  testthat::expect_true(file.exists(out_file))
  testthat::expect_gt(file.info(out_file)$size, 0)
})

test_that("the dashboard Quarto download includes current filtered rows and full line reference data", {
  fixture <- r_script_fixture()
  rv <- shiny::reactiveValues(data = fixture$filtered, unfiltered = fixture$all)
  pins <- shiny::reactiveVal(r_script_pins()[1:2])
  directory <- withr::local_tempdir()
  shiny::testServer(mod_my_dashboard_server, args = list(rv = rv, pins = pins), {
    archive <- output$export_dashboard_quarto
    expect_match(basename(archive), "^dashboard-quarto-[0-9-]+[.]zip$")
    utils::unzip(archive, exdir = directory)
    filtered <- readr::read_csv(file.path(directory, "dashboard_data.csv"), show_col_types = FALSE)
    reference <- readr::read_csv(file.path(directory, "dashboard_all_data.csv"), show_col_types = FALSE)
    expect_equal(nrow(filtered), 192L)
    expect_equal(unique(filtered$Cat_subgroup), "Alpha")
    expect_equal(nrow(reference), 384L)
    expect_setequal(unique(reference$Cat_subgroup), c("Alpha", "Beta"))

    # Pins are recipes; a later download must use the newly selected population.
    rv$data <- fixture$all
    utils::unzip(output$export_dashboard_quarto, exdir = directory)
    current <- readr::read_csv(file.path(directory, "dashboard_data.csv"), show_col_types = FALSE)
    expect_equal(nrow(current), 384L)
    expect_equal(sum(endsWith(utils::unzip(archive, list = TRUE)$Name, ".qmd")), 2L)
  })
})
