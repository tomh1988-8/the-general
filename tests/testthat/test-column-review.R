test_that("column review confirms mapped data through its action interface", {
  review <- column_review()
  review$dispatch("upload", list(source_name = "annual.csv", data = tibble::tibble(
    Year = c("2023", "2024"), Entries = c("10", "20"), Region = c("Wales", "London")
  )))
  review$dispatch("open")
  outcome <- review$dispatch("confirm")
  expect_true(outcome$dataset_changed)
  expect_false(outcome$review$is_open)
  expect_equal(outcome$review$contract$standardized_data$Num_entries, c(10, 20))
  expect_equal(outcome$review$contract$capabilities$available_vars$time_vars, "Year")
})

test_that("failed review keeps accepted data and cancel restores confirmed choices", {
  review <- column_review()
  review$dispatch("upload", list(source_name = "annual.csv", data = tibble::tibble(
    FY = c("2023-24", "2024-25"), Entries = c("10", "20"), Region = c("Wales", "London")
  )))
  review$dispatch("open")
  accepted <- review$dispatch("confirm")$review$contract$standardized_data
  reopened <- review$dispatch("open")$review
  review$dispatch("edit", list(index = 1L, epoch = reopened$epoch,
                               action = "time_kind", value = "calendar_year"))
  failed <- review$dispatch("confirm")
  expect_false(failed$dataset_changed)
  expect_true(failed$review$is_open)
  expect_identical(failed$review$contract$standardized_data, accepted)
  expect_match(failed$notices[[1]]$message, "no valid")
  review$dispatch("cancel")
  review$dispatch("open")
  confirmed <- review$dispatch("confirm")
  expect_false(confirmed$review$is_open)
  expect_identical(confirmed$review$contract$standardized_data, accepted)
})

test_that("a fresh upload rejects edits from an earlier review", {
  review <- column_review()
  input <- list(source_name = "annual.csv", data = tibble::tibble(
    Year = c("2023", "2024"), Entries = c("10", "20"), Region = c("Wales", "London")
  ))
  review$dispatch("upload", input)
  earlier <- review$dispatch("open")$review$epoch
  review$dispatch("confirm")
  input$data$Entries <- c("30", "40")
  uploaded <- review$dispatch("upload", input)
  expect_null(uploaded$review$contract)
  review$dispatch("open")
  review$dispatch("edit", list(index = 2L, epoch = earlier, action = "include", value = FALSE))
  actual <- review$dispatch("confirm")
  expect_false(actual$review$is_open)
  expect_equal(actual$review$contract$standardized_data$Num_entries, c(30, 40))
})
