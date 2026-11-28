testthat::test_that("standalone exports hide 100-group plots and render filtered 12-group plots", {
  fixture <- group_limit_fixture()
  pins <- r_script_pins()[-1]
  for (filtered in c(FALSE, TRUE)) {
    data <- if (filtered) fixture$filtered else fixture$all
    directory <- withr::local_tempdir()
    archive <- file.path(directory, "groups.zip")
    dashboard_r_scripts_write_zip(pins, archive, data, fixture$all)
    utils::unzip(archive, exdir = directory)
    for (i in seq_along(pins)) {
      script <- file.path(directory, dashboard_r_scripts_filename(pins[[i]], i))
      cat("\nsaveRDS(plot$labels$title, 'plot-title.rds')\n", file = script, append = TRUE)
      actual <- r_script_execute(script, directory)
      title <- readRDS(file.path(directory, "plot-title.rds"))
      if (filtered) {
        testthat::expect_false(grepl("groups; graphs show", title, fixed = TRUE))
      } else {
        testthat::expect_match(title, "100 groups", fixed = TRUE)
        testthat::expect_match(title, "Home", fixed = TRUE)
        testthat::expect_match(title, "table view", fixed = TRUE)
      }
      testthat::expect_equal(r_script_canonical(actual),
                             r_script_canonical(r_script_expected(pins[[i]], data, fixture$all)))
    }
  }
})
