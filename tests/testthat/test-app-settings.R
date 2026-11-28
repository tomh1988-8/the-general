testthat::test_that("CSV upload defaults to no cap and permits an explicit hosting limit", {
  withr::local_options(list(
    the_general.max_upload_mib = NULL,
    shiny.maxRequestSize = 25 * 1024^2,
    the_general.log_file = tempfile()
  ))
  the_general_app()
  testthat::expect_true(is.infinite(getOption("shiny.maxRequestSize")))
  testthat::expect_false(grepl(
    "file-size cap|Maximum CSV size", as.character(mod_global_filter_ui("upload"))
  ))

  options(the_general.max_upload_mib = 128)
  the_general_app()
  testthat::expect_equal(getOption("shiny.maxRequestSize"), 128 * 1024^2)
  testthat::expect_match(
    as.character(mod_global_filter_ui("upload")), "128 MiB", fixed = TRUE
  )
})
