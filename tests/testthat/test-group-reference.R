group_reference_fixture <- function() {
  data <- group_limit_fixture()$all |>
    dplyr::filter(Cat_group %in% sprintf("Group %03d", 1:21)) |>
    dplyr::mutate(Cat_group = factor(ifelse(Cat_group == "Group 001", "All", as.character(Cat_group))))
  list(all = data, filtered = dplyr::filter(data, Cat_group != "Group 021"), pin = r_script_pins()[[2]])
}

testthat::test_that("an uploaded All category counts towards the grouped-line limit", {
  fixture <- group_reference_fixture()
  hidden <- plotly::plotly_build(plotly_general(dashboard_pin_plot(fixture$pin, fixture$all, fixture$all)))
  testthat::expect_match(hidden$x$layout$annotations[[1]]$text, "21 groups", fixed = TRUE)
  visible <- plotly::plotly_build(plotly_general(dashboard_pin_plot(fixture$pin, fixture$filtered, fixture$all)))
  testthat::expect_true(any(vapply(visible$x$data, function(trace) !isFALSE(trace$visible), logical(1))))
})

testthat::test_that("standalone lines count an uploaded All category while preserving the comparison", {
  fixture <- group_reference_fixture()
  for (filtered in c(FALSE, TRUE)) {
    data <- if (filtered) fixture$filtered else fixture$all
    directory <- withr::local_tempdir()
    archive <- file.path(directory, "reference.zip")
    dashboard_r_scripts_write_zip(list(fixture$pin), archive, data, fixture$all)
    utils::unzip(archive, exdir = directory)
    script <- file.path(directory, "01_line_grouped.R")
    cat("\nsaveRDS(plot$labels$title, 'title.rds')\n", file = script, append = TRUE)
    actual <- r_script_execute(script, directory)
    title <- readRDS(file.path(directory, "title.rds"))
    if (filtered) testthat::expect_false(grepl("groups; graphs show", title, fixed = TRUE)) else
      testthat::expect_match(title, "21 groups", fixed = TRUE)
    testthat::expect_equal(r_script_canonical(actual),
                           r_script_canonical(r_script_expected(fixture$pin, data, fixture$all)))
  }
})
