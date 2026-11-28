test_that("Quarto downloads contain editable reports, data and a portable template", {
  fixture <- r_script_fixture()
  pins <- r_script_pins()
  directory <- withr::local_tempdir()
  archive <- file.path(directory, "quarto.zip")
  dashboard_quarto_write_zip(pins, archive, fixture$filtered, fixture$all)
  entries <- utils::unzip(archive, list = TRUE)$Name
  expect_equal(sum(endsWith(entries, ".qmd")), 9L)
  expect_true(all(c("dashboard_data.csv", "dashboard_all_data.csv", "RUN_QUARTO.txt",
                    "_quarto.yml", "report.scss", "report-navigation.js",
                    "includes/masthead.html", "includes/footer.html") %in% entries))
  expect_false(any(grepl("[.](html|png|R)$", entries) & !startsWith(entries, "includes/")))
  expect_false(any(grepl("^/|[.][.]/|README[.]md", entries)))

  # A second download must not inherit reports or reference data from the first.
  dashboard_quarto_write_zip(list(pins[[3]]), archive, fixture$filtered)
  entries <- utils::unzip(archive, list = TRUE)$Name
  expect_equal(entries[endsWith(entries, ".qmd")], "01_bar_simple.qmd")
  expect_false("dashboard_all_data.csv" %in% entries)
  expect_error(dashboard_quarto_write_zip(list(pins[[1]]), archive, fixture$filtered),
               "Full mapped data", fixed = TRUE)
  expect_error(dashboard_quarto_write_zip(list(), archive, fixture$filtered),
               "No dashboard pins", fixed = TRUE)
})

test_that("all nine Quarto reports render independently and reproduce dashboard results", {
  fixture <- r_script_fixture()
  pins <- r_script_pins()
  directory <- file.path(withr::local_tempdir(), "Extracted reports with spaces")
  dir.create(directory)
  archive <- file.path(directory, "reports.zip")
  dashboard_quarto_write_zip(pins, archive, fixture$filtered, fixture$all)
  utils::unzip(archive, exdir = directory)
  quarto_export_render(directory)
  for (i in seq_along(pins)) {
    actual <- quarto_export_data(pins[[i]], i, directory)
    expect_equal(r_script_canonical(actual),
                 r_script_canonical(r_script_expected(pins[[i]], fixture$filtered, fixture$all)),
                 tolerance = 1e-8, info = pins[[i]]$type)
    stem <- tools::file_path_sans_ext(dashboard_quarto_filename(pins[[i]], i))
    expect_true(file.exists(file.path(directory, paste0(stem, ".png"))))
    html <- readLines(file.path(directory, "_output", paste0(stem, ".html")), warn = FALSE)
    expect_true(any(grepl("data:image/png;base64,", html, fixed = TRUE)))
    expect_true(any(grepl("quarto-view-source", html, fixed = TRUE)))
    expect_false(any(grepl("Attaching package:|objects are masked from", html)))
  }
  # The same independently worked example used for the R download must still hold.
  bar <- quarto_export_data(pins[[3]], 3, directory)
  expect_equal(bar$mean[bar$group == "0012"], 226)
  line <- quarto_export_data(pins[[2]], 2, directory)
  expect_equal(line$mean[line$group == "0012" & line$period == "Mar"], 36)
})
