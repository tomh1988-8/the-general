# Annual periods carry less information than observation dates. Keep their
# parsing and the inventory used by all analysis pages in one place.
data_time_period_names <- function() {
  c("DOTW", "Month", "Financial_Quarter", "Year", "Financial_Year", "Year_Quarter")
}

data_time_kind_labels <- function() {
  c(date = "Full date", calendar_year = "Calendar year", financial_year = "Financial year")
}

# Labels are display metadata: selecting milestones never subsets observations.
data_time_tick_labels <- function(labels, time_var = NULL, max_labels = 6L) {
  labels <- unique(as.character(stats::na.omit(labels)))
  if (!length(labels)) return(character())
  if (is.null(time_var)) {
    time_var <- if (all(grepl("^[0-9]{4}-[0-9]{2}$", labels))) "Financial_Year" else
      if (all(grepl("^[0-9]{4} Q[1-4]$", labels))) "Year_Quarter" else
        if (all(grepl("^[0-9]{4}$", labels))) "Year" else ""
  }
  if (identical(time_var, "Month")) {
    financial_months <- month.abb[c(4:12, 1:3)]
    labels <- intersect(financial_months, labels)
    if (length(labels) <= max_labels) return(labels)
    # Missing quarter starts should not remove that quarter's label altogether.
    quarter <- (match(labels, financial_months) - 1L) %/% 3L
    return(labels[!duplicated(quarter)])
  }
  if (identical(time_var, "Year_Quarter")) {
    labels <- sort(labels)
    years <- substr(labels, 1, 4)
    if (length(labels) <= max_labels && diff(range(as.integer(years))) <= 1L) return(labels)
    annual <- which(endsWith(labels, " Q1"))
    if (length(annual) < 2L) annual <- which(!duplicated(years))
    selected <- data_time_tick_labels(years[annual], "Year", max_labels)
    return(labels[annual[match(selected, years[annual])]])
  }
  if (time_var %in% c("Year", "Financial_Year")) {
    labels <- sort(labels)
    years <- as.integer(substr(labels, 1, 4))
    if (length(years) == 1L) return(labels)
    # Prefer calendar-aligned intervals over arbitrary every-nth-row sampling.
    # Sparse series may need an interval anchored to their first observed year.
    for (step in c(1, 2, 4, 5, 10, 20, 25, 50, 100, 200, 500, 1000, 2000)) {
      if (step < diff(range(years)) / (max_labels + 1L)) next
      indices <- which(years %% step == 0L)
      if (length(indices) < 2L) indices <- which((years - years[1]) %% step == 0L)
      if (length(indices) >= 2L && length(indices) <= max_labels) return(labels[indices])
    }
    indices <- unique(round(seq(1, length(labels), length.out = min(max_labels, length(labels)))))
    return(labels[indices])
  }
  labels
}

data_time_choices <- function(data, available = NULL, preferred = data_time_period_names(),
                              allowed = data_time_period_names()) {
  choices <- intersect(allowed, names(data))
  if (!is.null(available)) choices <- intersect(choices, available)
  c(intersect(preferred, choices), setdiff(choices, preferred))
}

data_time_year_column <- function(data, available = NULL) {
  utils::head(data_time_choices(
    data, available, preferred = c("Financial_Year", "Year"),
    allowed = c("Financial_Year", "Year")
  ), 1L)
}

# Area geometry needs numeric coordinates, while the labels must retain their
# actual period meaning. Financial-year positions are years, not invented days.
data_time_axis <- function(x, time_var = NULL) {
  labels <- if (is.factor(x)) levels(x) else as.character(sort(unique(stats::na.omit(x))))
  if (is.factor(x) && all(grepl("^[0-9]{4}(-[0-9]{2})?$", labels))) {
    labels <- sort(unique(as.character(stats::na.omit(x))))
  }
  positions <- if (inherits(x, "yearqtr")) {
    data_time_positions(labels)
  } else if (is.numeric(x)) {
    as.numeric(labels)
  } else if (all(grepl("^[0-9]{4}-[0-9]{2}$", labels))) {
    data_time_positions(labels)
  } else if (all(grepl("^[0-9]{4}$", labels))) {
    as.integer(labels)
  } else {
    seq_along(labels)
  }
  ticks <- match(data_time_tick_labels(labels, time_var), labels)
  list(
    values = positions[match(as.character(x), labels)],
    breaks = positions[ticks], labels = labels[ticks]
  )
}

# The same period geometry is embedded in standalone area-chart exports.
data_time_positions <- function(labels) {
  if (all(grepl("^[0-9]{4} Q[1-4]$", labels))) {
    return(as.integer(substr(labels, 1, 4)) + (as.integer(substr(labels, 7, 7)) - 1) / 4)
  }
  if (all(grepl("^[0-9]{4}(-[0-9]{2})?$", labels))) {
    return(as.integer(substr(labels, 1, 4)))
  }
  seq_along(labels)
}

data_time_latest_period <- function(x, time_var) {
  # Preserve the existing month/quarter factor order. Annual integers have no
  # factor levels, so compare their actual values instead of their row positions.
  periods <- if (is.factor(x) && !time_var %in% c("Year", "Financial_Year")) {
    levels(x)
  } else sort(unique(stats::na.omit(x)))
  utils::tail(periods, 1L)
}

data_time_parse_year <- function(x) {
  values <- data_user_mapping_normalize_missing(x)
  valid <- !is.na(values) & stringr::str_detect(values, "^[1-9][0-9]{3}$")
  as.integer(ifelse(valid, values, NA_character_))
}

data_time_parse <- function(x, kind) {
  switch(kind,
    date = data_user_mapping_parse_date(x),
    calendar_year = data_time_parse_year(x),
    financial_year = data_time_parse_financial_year(x)
  )
}

data_time_parse_financial_year <- function(x) {
  values <- data_user_mapping_normalize_missing(x)
  parts <- stringr::str_match(values, "^([0-9]{4})[-/]([0-9]{2}|[0-9]{4})$")
  start <- as.integer(parts[, 2])
  end <- parts[, 3]
  expected_end <- start + 1L
  valid <- !is.na(start) & start >= 1000L & start < 9999L &
    (end == as.character(expected_end) |
      end == substr(as.character(expected_end), 3, 4))
  labels <- ifelse(
    valid, paste0(start, "-", substr(as.character(expected_end), 3, 4)), NA_character_
  )
  factor(labels, levels = sort(unique(stats::na.omit(labels))), ordered = TRUE)
}
