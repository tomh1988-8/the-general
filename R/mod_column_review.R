# The adapter owns Shiny effects; column_review owns the draft and accepted data.
column_review_server <- function(input, output, session) {
  ns <- session$ns
  review <- column_review()
  review_state <- shiny::reactiveVal(review$state())
  rv <- shiny::reactiveValues()

  publish_dataset <- function(state) {
    contract <- state$contract
    ready <- !is.null(contract)
    values <- list(
      dataset_name = state$source_name, raw_upload = state$raw_upload,
      ingestion_contract = contract, schema_review = contract$schema_review,
      validation = contract$validation, capabilities = contract$capabilities,
      unfiltered = contract$standardized_data, data = contract$standardized_data,
      group_vars = contract$validation$variable_sets$grouping_vars %||% character(),
      step1_done = !is.null(state$raw_upload), step2_done = ready,
      step3_done = FALSE, ready_for_filters = ready
    )
    for (name in names(values)) rv[[name]] <- values[[name]]
  }
  publish_dataset(review$state())

  apply_action <- function(action, value = NULL) {
    before <- shiny::isolate(review_state())
    outcome <- review$dispatch(action, value)
    state <- outcome$review
    review_state(state)
    # Editing or cancelling a review must not replace the current Home filter.
    if (outcome$dataset_changed) publish_dataset(state)
    if (!before$is_open && state$is_open) shiny::showModal(helper_choose_types_modal(ns))
    if (before$is_open && !state$is_open) shiny::removeModal()
    for (notice in outcome$notices) {
      shiny::showNotification(notice$message, type = notice$type,
        duration = if (isTRUE(notice$persistent)) NULL else 5)
    }
  }

  output$mappingControls <- shiny::renderUI({
    button <- shiny::actionButton(ns("map_open"), "Review columns", class = "btn btn-light")
    if (is.null(review_state()$raw_upload)) shinyjs::disabled(button) else button
  })
  output$mappingBoard <- shiny::renderUI({
    state <- review_state()
    shiny::req(state$is_open, state$board)
    helper_mapping_board(ns, state$board, state$suggestions, state$epoch, state$focus)
  })

  shiny::observeEvent(input$files, {
    shiny::req(input$files)
    data <- readr::read_csv(input$files$datapath,
      col_types = readr::cols(.default = readr::col_character()), show_col_types = FALSE)
    apply_action("upload", list(data = data, source_name = input$files$name))
    logger::log_info(glue::glue(
      "[Session {session$userData$sessionCode %||% 'unknown'}] Upload loaded | name={input$files$name} | rows={nrow(data)} | cols={ncol(data)}"
    ))
  })
  shiny::observeEvent(input$map_open, apply_action("open"))
  shiny::observeEvent(input$map_cancel, apply_action("cancel"))
  shiny::observeEvent(input$map_edit, apply_action("edit", input$map_edit))
  shiny::observeEvent(input$map_apply, apply_action("confirm"))
  rv
}
