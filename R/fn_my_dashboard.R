#' Dashboard pin parameter label
#' @keywords internal
dashboard_pin_params_label <- function(params) {
  if (is.null(params) || length(params) == 0L) {
    return("")
  }

  values <- vapply(
    params,
    \(value) paste(as.character(value), collapse = ", "),
    character(1)
  )

  paste(names(values), values, sep = ": ", collapse = ", ")
}

#' Dashboard remove button HTML
#' @keywords internal
dashboard_remove_pin_button <- function(index, ns) {
  input_id <- ns("remove_pin")

  as.character(shiny::tags$button(
    type = "button",
    class = "btn btn-danger btn-xs general-dashboard-remove-pin",
    title = "Remove",
    onclick = sprintf(
      "Shiny.setInputValue('%s', %d, {priority: 'event'});",
      input_id,
      index
    ),
    shiny::icon("trash")
  ))
}


#' Dashboard pins table data
#' @keywords internal
dashboard_pin_table_data <- function(pin_list, ns = identity) {
  if (length(pin_list) == 0L) {
    return(tibble::tibble(Message = "No views pinned yet."))
  }

  tibble::tibble(
    Type = purrr::map_chr(
      pin_list,
      \(pin) as.character(pin$type)
    ),
    Date = purrr::map_chr(
      pin_list,
      \(pin) {
        if (!is.null(pin$caption)) {
          as.character(pin$caption)
        } else {
          ""
        }
      }
    ),
    Remove = purrr::map_chr(
      seq_along(pin_list),
      \(i) dashboard_remove_pin_button(i, ns)
    )
  )
}

#' Build dashboard pin data
#' @keywords internal
dashboard_pin_data <- function(pin, rv_data, rv_unfiltered = NULL) {
  chart_data(dashboard_pin_view(pin), rv_data, rv_unfiltered)
}

#' Build dashboard pin plot
#' @keywords internal
dashboard_pin_plot <- function(pin, rv_data, rv_unfiltered = NULL) {
  view <- dashboard_pin_view(pin)
  chart_plot(view, chart_data(view, rv_data, rv_unfiltered))
}

#' Dashboard pin preview output
#' @keywords internal
dashboard_pin_preview_output <- function(ns, pin, index) {
  supported_types <- c(
    "line_single",
    "line_grouped",
    "bar_simple",
    "bar_stacked",
    "bar_grouped",
    "area_stacked",
    "area_percent",
    "scatter",
    "density"
  )

  if (!pin$type %in% supported_types) {
    return(shiny::tags$p(
      class = "general-dashboard-unsupported-pin",
      paste0("Unsupported pin type: ", pin$type)
    ))
  }

  shiny::plotOutput(ns(paste0("preview_plot_", index)))
}
