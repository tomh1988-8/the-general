group_limit_fixture <- function() {
  raw <- tidyr::expand_grid(
    Date = as.Date(c("2024-04-15", "2025-03-15")),
    Group = sprintf("Group %03d", 1:100), observation = 1:4
  ) |>
    dplyr::mutate(
      Subgroup = ifelse(observation %% 2, "Alpha", "Beta"),
      Value = as.character(observation * 10 + ifelse(Date > as.Date("2025-01-01"), 2, 0)),
      X = as.character(observation + ifelse(Date > as.Date("2025-01-01"), 4, 0)),
      Y = as.character(observation * 2 + ifelse(Date > as.Date("2025-01-01"), 1.5, 0))
    ) |>
    dplyr::select(-observation)
  data <- data_ingest_uploaded_sheet(
    raw, "group-limit-fixture", date_column = "Date", numeric_columns = c("Value", "X", "Y"),
    categorical_columns = c("Group", "Subgroup")
  )$standardized_data
  list(raw = raw, all = data, filtered = dplyr::filter(data, Cat_group %in% sprintf("Group %03d", 1:12)))
}
