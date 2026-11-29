# Display edits must not recalculate the population or draw a new scatter sample.
chart_view_server <- function(view_r, data_r, reference_r = NULL, limits_r = NULL) {
  display_view <- shiny::reactive({
    view <- view_r()
    if (!is.null(limits_r)) {
      limits <- limits_r()
      view$options$y_limits <- c(limits$min, limits$max)
    }
    view
  })
  data <- shiny::reactive({
    shiny::req(data_r())
    reference <- if (!is.null(reference_r)) {
      shiny::req(reference_r())
      reference_r()
    }
    chart_data(view_r(), data_r(), reference)
  })
  plot <- shiny::reactive({
    view <- display_view()
    calculated <- data()
    if (isTRUE(chart_definition(view$type)$live_requires_rows)) {
      shiny::req(nrow(calculated) > 0L)
    }
    chart_plot(view, calculated)
  })
  list(view = display_view, data = data, plot = plot)
}
