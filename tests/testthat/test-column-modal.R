testthat::test_that("suggestions use cleaning without changing the raw data", {
  raw <- tibble::tibble(
    event_date = c("2024-01-01", "02/01/2024", "Jan 03, 2024", "missing"),
    amount = c(" £1,234 ", "1.234,56", "85%", "-999"),
    region = c("North", "South", "North", "NA"),
    edition = c("1st", "2nd", "revised", "3rd"),
    tier = c("top-10", "top-100", "long-tail", "missing"),
    age_group = c("6-12", "13-17", "18+", "0-5"),
    padded_id = c("0012", "0013", "0014", "NA"),
    flag = c("TRUE", "FALSE", "TRUE", "unknown"),
    blank = c("", "unknown", "missing", "NA")
  )
  before <- raw
  suggestions <- data_user_mapping_suggestions(raw)

  testthat::expect_identical(raw, before)
  testthat::expect_equal(
    suggestions$suggested_role,
    c("time", "numeric", rep("categorical", 6), "review")
  )
  testthat::expect_equal(suggestions$numeric_values[2], 3)
  testthat::expect_equal(suggestions$date_values[1], 3)
})

testthat::test_that("a few dirty entries do not hide a numeric column", {
  suggestions <- data_user_mapping_suggestions(tibble::tibble(
    mostly_numbers = c(as.character(1:9), "oops"),
    mixed_text = c(as.character(1:8), "alpha", "beta")
  ))
  testthat::expect_equal(suggestions$suggested_role, c("numeric", "categorical"))
  testthat::expect_equal(suggestions$numeric_values, c(9, 8))
})

testthat::test_that("the messy books fixture matches all 26 labelled roles", {
  books <- readr::read_csv(
    testthat::test_path("..", "..", "data", "books.csv"),
    col_types = readr::cols(.default = readr::col_character()),
    show_col_types = FALSE
  )
  expected_numeric <- c(
    "pages", "Chapters", "WORD COUNT", "rating \u2b50?", "PRINT RUN",
    "rrp\u00a3", "discount %", "stock_units", "reprints/", "FILM RIGHTS \u00a3"
  )
  expected_categorical <- c(
    "Genre", "format?", "language", "binding", "audience", "Publisher?",
    "series", "EDITION", "illustrated", "AWARD WINNING", "BESTSELLER TIER",
    "age_group", "Region Setting", "authorNationality", "Signed?"
  )
  suggestions <- data_user_mapping_suggestions(books)
  testthat::expect_equal(nrow(books), 1000L)
  testthat::expect_setequal(
    trimws(suggestions$column[suggestions$suggested_role == "numeric"]), expected_numeric
  )
  testthat::expect_setequal(
    trimws(suggestions$column[suggestions$suggested_role == "categorical"]), expected_categorical
  )
  testthat::expect_equal(suggestions$column[suggestions$suggested_role == "time"], "Date")
  review <- column_review()
  review$dispatch("upload", list(data = books, source_name = "books-regression"))
  review$dispatch("open")
  contract <- review$dispatch("confirm")$review$contract
  testthat::expect_equal(contract$status, "ready")
  testthat::expect_equal(nrow(contract$standardized_data), 1000L)
  testthat::expect_equal(contract$standardized_data$Num_pages[1:2], c(1404, 880))
  testthat::expect_equal(contract$standardized_data$Num_word_count[1], 5668)
  testthat::expect_equal(as.character(contract$standardized_data$Cat_edition[1]), "2nd")
  testthat::expect_equal(as.character(contract$standardized_data$Cat_age_group[1]), "6-12")
})

testthat::test_that("the board shows selected columns, arrows and one confirmation action", {
  raw <- tibble::tibble(event_date = "2024-01-01", cases = "12", region = "North")
  suggestions <- data_user_mapping_suggestions(raw)
  review <- column_review()
  review$dispatch("upload", list(data = raw, source_name = "columns.csv"))
  board <- review$dispatch("open")$review$board
  html <- as.character(helper_mapping_board(shiny::NS("columns"), board, suggestions, 1L))
  modal <- as.character(helper_choose_types_modal(shiny::NS("columns")))

  for (role in c("time", "numeric", "categorical")) {
    testthat::expect_match(html, paste0('data-role="', role, '"'), fixed = TRUE)
  }
  for (column in names(raw)) {
    testthat::expect_match(html, paste0("<span>", column, "</span>"), fixed = TRUE)
  }
  testthat::expect_match(html, 'id="columns-map_include_1"', fixed = TRUE)
  testthat::expect_match(html, 'checked="checked"', fixed = TRUE)
  testthat::expect_match(html, 'aria-label="Move cases to Time"', fixed = TRUE)
  testthat::expect_match(html, 'aria-label="Move cases to Categorical"', fixed = TRUE)
  testthat::expect_match(modal, "Confirm columns", fixed = TRUE)
  testthat::expect_match(modal, "Suggestions can be wrong.", fixed = TRUE)
  testthat::expect_false(grepl("Select suggested", modal, fixed = TRUE))

  names(raw)[3] <- '<img src=x onerror="alert(1)">'
  suggestions <- data_user_mapping_suggestions(raw)
  review$dispatch("upload", list(data = raw, source_name = "columns.csv"))
  board <- review$dispatch("open")$review$board
  html <- as.character(helper_mapping_board(shiny::NS("columns"), board, suggestions, 1L))
  testthat::expect_false(grepl("<img", html, fixed = TRUE))
  testthat::expect_match(html, "&lt;img", fixed = TRUE)
})

# Browser events carry the epoch rendered in the review board, not a server local.
review_board_epoch <- function(output) {
  html <- output$mappingBoard$html
  as.integer(sub('.*data-review-epoch="([0-9]+)".*', "\\1", html))
}

testthat::test_that("review supports edits, confirmation, cancel and fresh uploads", {
  modal <- notification <- NULL
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) { modal <<- ui },
    removeModal = function(...) { modal <<- NULL },
    showNotification = function(ui, ...) { notification <<- ui }, .package = "shiny"
  )
  upload <- tempfile(fileext = ".csv")
  withr::defer(unlink(upload))
  readr::write_csv(tibble::tibble(
    event_date = c("2024-01-01", "2024-01-02"), cases = c("10", "20"),
    rating = c("1", "5"), region = c("North", "South"),
    learner_id = c("0012", "0013"), empty = c("", "unknown")
  ), upload)

  shiny::testServer(mod_global_filter_server, {
    session$setInputs(files = data.frame(name = "example.csv", datapath = upload))
    testthat::expect_equal(rv$raw_upload$learner_id, c("0012", "0013"))
    session$setInputs(map_open = 1)
    testthat::expect_match(as.character(modal), "Confirm columns", fixed = TRUE)
    edit <- function(index, action, value = NULL, epoch = review_board_epoch(output)) {
      session$setInputs(map_edit = list(index = index, action = action, value = value, epoch = epoch))
    }
    edit(2L, "include", FALSE)
    session$setInputs(map_cancel = 1)
    testthat::expect_null(rv$data)
    session$setInputs(map_open = 2)
    edit(1L, "include", FALSE)
    session$setInputs(map_apply = 1)
    testthat::expect_null(rv$data)
    testthat::expect_match(notification, "exactly one time", fixed = TRUE)
    edit(1L, "include", TRUE)
    edit(3L, "as_categorical", TRUE)
    session$setInputs(map_apply = 2)
    testthat::expect_null(modal)
    testthat::expect_true(all(c("Num_cases", "Cat_rating") %in% names(rv$data)))
    testthat::expect_false("Num_rating" %in% names(rv$data))
    testthat::expect_equal(as.character(rv$data$Cat_learner_id), c("0012", "0013"))
    loaded <- rv$data

    session$setInputs(map_open = 3)
    edit(3L, "left")
    edit(3L, "left")
    session$setInputs(map_apply = 3)
    testthat::expect_identical(rv$data, loaded)
    testthat::expect_false(is.null(modal))
    session$setInputs(map_cancel = 2)
    session$setInputs(map_open = 4)
    earlier_epoch <- review_board_epoch(output)
    session$setInputs(map_apply = 4)
    testthat::expect_true("Cat_rating" %in% names(rv$data))

    session$setInputs(files = data.frame(name = "new.csv", datapath = upload))
    testthat::expect_null(rv$data)
    session$setInputs(map_open = 5)
    edit(3L, "right", epoch = earlier_epoch)
    session$setInputs(map_apply = 5)
    testthat::expect_true("Num_rating" %in% names(rv$data))
    testthat::expect_false("Cat_rating" %in% names(rv$data))
  })
})

testthat::test_that("annual review rejects an invalid change without replacing filtered data", {
  modal <- notification <- NULL
  testthat::local_mocked_bindings(
    showModal = function(ui, ...) { modal <<- ui },
    removeModal = function(...) { modal <<- NULL },
    showNotification = function(ui, ...) { notification <<- as.character(ui) }, .package = "shiny"
  )
  upload <- tempfile(fileext = ".csv")
  withr::defer(unlink(upload))
  readr::write_csv(tibble::tibble(
    Financial_year = c("2021-22", "2022-23", "2023-24"),
    Cases = c("10", "20", "30"), Region = c("North", "South", "North")
  ), upload)
  shiny::testServer(mod_global_filter_server, {
    session$setInputs(files = data.frame(name = "annual.csv", datapath = upload), map_open = 1)
    session$setInputs(map_apply = 1)
    testthat::expect_equal(rv$capabilities$available_vars$time_vars, "Financial_Year")
    session$setInputs(filter_var = "Cat_region", filter_values = "North", apply_filters = 1)
    filtered <- rv$data
    testthat::expect_equal(nrow(filtered), 2L)
    session$setInputs(map_open = 2)
    session$setInputs(map_edit = list(index = 1L, epoch = review_board_epoch(output),
                                     action = "time_kind", value = "calendar_year"))
    session$setInputs(map_apply = 2)
    testthat::expect_identical(rv$data, filtered)
    testthat::expect_false(is.null(modal))
    testthat::expect_match(notification, "no valid", ignore.case = TRUE)
    session$setInputs(map_cancel = 1)
    testthat::expect_identical(rv$data, filtered)
    testthat::expect_true(rv$step3_done)
    session$setInputs(map_open = 3)
    session$setInputs(map_apply = 3)
    testthat::expect_null(modal)
    testthat::expect_equal(nrow(rv$data), 3L)
  })
})

testthat::test_that("using numbers for grouping replaces their numeric versions", {
  testthat::local_mocked_bindings(
    showModal = function(...) {}, removeModal = function(...) {},
    showNotification = function(...) {}, .package = "shiny"
  )
  upload <- tempfile(fileext = ".csv")
  withr::defer(unlink(upload))
  readr::write_csv(tibble::tibble(
    Year = c("2023", "2023", "2024", "2024"),
    Sort = as.character(1:4), Location_code = c("101", "102", "103", "104"),
    Value = c("10", "20", "30", "40"), Region = rep(c("North", "South"), 2)
  ), upload)
  shiny::testServer(mod_global_filter_server, {
    session$setInputs(files = data.frame(name = "identifiers.csv", datapath = upload))
    session$setInputs(map_open = 1)
    for (index in c(2L, 3L)) {
      session$setInputs(map_edit = list(
        index = index, epoch = review_board_epoch(output), action = "as_categorical", value = TRUE
      ))
    }
    session$setInputs(map_apply = 1)
    testthat::expect_true(all(c("Cat_sort", "Cat_location_code", "Num_value") %in% names(rv$data)))
    testthat::expect_false(any(c("Num_sort", "Num_location_code") %in% names(rv$data)))
    testthat::expect_equal(as.character(rv$data$Cat_location_code), c("101", "102", "103", "104"))

    session$setInputs(map_open = 2)
    session$setInputs(map_edit = list(
      index = 2L, epoch = review_board_epoch(output), action = "as_categorical", value = FALSE
    ))
    session$setInputs(map_cancel = 1)
    session$setInputs(map_open = 3)
    session$setInputs(map_apply = 2)
    testthat::expect_false("Num_sort" %in% names(rv$data))

    session$setInputs(map_open = 4)
    session$setInputs(map_edit = list(
      index = 2L, epoch = review_board_epoch(output), action = "as_categorical", value = FALSE
    ))
    session$setInputs(map_apply = 3)
    testthat::expect_true("Num_sort" %in% names(rv$data))
    testthat::expect_false("Cat_sort" %in% names(rv$data))
    testthat::expect_true("Cat_location_code" %in% names(rv$data))
  })
})
