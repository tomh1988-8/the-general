test_that("zooming a scatter chart retains the current sampled observations", {
  withr::local_seed(42)
  data <- tibble::tibble(Cat_region = rep(c("North", "South"), 1000),
                         Num_x = 1:2000, Num_y = (1:2000) * 2)
  rv <- shiny::reactiveValues(data = data, unfiltered = data)
  pins <- shiny::reactiveVal(list())
  shiny::testServer(mod_scatterplots_server, args = list(rv = rv, pins = pins), {
    session$setInputs(Tab19Variable1 = "Cat_region", Tab19Variable2 = "Num_x", Tab19Variable3 = "Num_y")
    before <- readr::read_csv(output$`export_scatter-download_csv`, show_col_types = FALSE)
    expect_equal(nrow(before), 1000L)
    session$setInputs(`y_axis_limits-axis_max` = 2500)
    after <- readr::read_csv(output$`export_scatter-download_csv`, show_col_types = FALSE)
    expect_identical(after$Num_x, before$Num_x)
  })
})

test_that("an empty trimmed density stays silent and recovers when observations return", {
  data <- tibble::tibble(Financial_Year = "2024-25", Cat_region = "North", Num_value = c(1, 2))
  rv <- shiny::reactiveValues(data = data, unfiltered = data)
  pins <- shiny::reactiveVal(list())
  shiny::testServer(mod_density_server, args = list(rv = rv, pins = pins), {
    session$setInputs(Tab17Variable1 = "Cat_region", Tab17Variable2 = "Num_value", Tab17Variable3 = "2024-25")
    expect_error(output$`plot17_pin-out`, class = "shiny.silent.error")
    rv$data <- tibble::tibble(Financial_Year = "2024-25", Cat_region = "North", Num_value = 1:100)
    session$flushReact()
    expect_no_error(output$`plot17_pin-out`)
  })
})
