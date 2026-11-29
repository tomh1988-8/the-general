#' Global Filter UI
#' @export
mod_global_filter_ui <- function(id) {
  ns <- shiny::NS(id)

  shiny::div(
    id = ns("home_scope"),
    class = "general-home-page",
    shiny::fluidRow(
      shiny::column(
        width = 12,
        shiny::div(
          class = "general-home-actions",
          shiny::downloadButton(
            outputId = ns("download_example_input"),
            label = "Download example sheet",
            class = "btn btn-light"
          ),
          shiny::div(
            id = ns("download_posttreatment_dataset_lock"),
            class = "general-download-lock is-locked",
            title = "Apply filters or continue with all rows to unlock this download.",
            shinyjs::disabled(shiny::downloadButton(
              outputId = ns("download_posttreatment_dataset"),
              label = "Download your data",
              class = "btn btn-light"
            ))
          ),
          shiny::tags$a(
            id = ns("documentation"),
            href = "www/docs/index.html",
            target = "_blank",
            rel = "noopener",
            class = "btn btn-light",
            title = "Open documentation in a new tab",
            shiny::icon("book"),
            "Documentation",
            shiny::span(" (opens in a new tab)", class = "sr-only")
          )
        )
      )
    ),

    shiny::fluidRow(
      shiny::column(
        width = 4,
        bs4Dash::bs4Card(
          title = "1 · Upload",
          status = "info",
          width = 12,
          collapsible = FALSE,
          shiny::fileInput(
            ns("files"),
            label = NULL,
            buttonLabel = "Browse.",
            placeholder = "Upload one CSV",
            accept = ".csv",
            multiple = FALSE
          ),
          {
            limit <- getOption("shiny.maxRequestSize", Inf) / 1024^2
            if (is.finite(limit)) shiny::helpText(paste0("Maximum CSV size: ", limit, " MiB."))
          }
        )
      ),

      shiny::column(
        width = 4,
        bs4Dash::bs4Card(
          title = "2 · Review columns",
          status = "info",
          width = 12,
          collapsible = FALSE,
          shiny::uiOutput(ns("mappingControls"))
        )
      ),

      shiny::column(
        width = 4,
        shiny::div(
          class = "general-filter-card-shell",
          bs4Dash::bs4Card(
            title = "3 · Filters",
            status = "info",
            width = 12,
            collapsible = FALSE,
            shiny::uiOutput(ns("filterControls"))
          ),
          shiny::div(
            class = "general-filter-actions",
            shinyjs::disabled(shiny::actionButton(
              ns("apply_filters"),
              "Apply",
              class = "btn btn-light"
            )),
            shiny::actionButton(
              ns("reset_filters"),
              "Reset",
              class = "btn btn-light"
            )
          )
        )
      )
    )
  )
}

#' Global Filter Server
#' @export
mod_global_filter_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    session_code <- session$userData$sessionCode %||% "unknown"
    dropdown_container <- paste0("#", ns("home_scope"))

    is_blank <- function(x) {
      is.null(x) || length(x) == 0L || !nzchar(x[[1]])
    }

    log_home_info <- function(text) {
      text <- as.character(text)
      logger::log_info(text)

      if (isTRUE(getOption("the_general.debug", FALSE))) {
        base::message("INFO ", text)
      }
    }

    log_home_debug <- function(text) {
      text <- as.character(text)
      logger::log_debug(text)

      if (isTRUE(getOption("the_general.debug", FALSE))) {
        base::message("DEBUG ", text)
      }
    }

    log_home_info(glue::glue(
      "[Session {session_code}] Home/global filter server starting | explicit user mapping flow"
    ))

    rv <- column_review_server(input, output, session)

    shiny::observe({
      download_ready <- isTRUE(rv$step3_done) && !is.null(rv$data)

      if (download_ready) {
        shinyjs::enable("download_posttreatment_dataset")
        shinyjs::removeClass("download_posttreatment_dataset_lock", "is-locked")
        shinyjs::addClass("download_posttreatment_dataset_lock", "is-ready")
      } else {
        shinyjs::disable("download_posttreatment_dataset")
        shinyjs::removeClass("download_posttreatment_dataset_lock", "is-ready")
        shinyjs::addClass("download_posttreatment_dataset_lock", "is-locked")
      }

      if (isTRUE(rv$ready_for_filters)) {
        shinyjs::enable("apply_filters")
      } else {
        shinyjs::disable("apply_filters")
      }
    })

    output$download_example_input <- shiny::downloadHandler(
      filename = function() {
        "example_input.csv"
      },
      content = function(file) {
        log_home_info(glue::glue(
          "[Session {session_code}] Downloading example input sheet"
        ))

        file.copy(
          from = file.path("data", "example_input.csv"),
          to = file,
          overwrite = TRUE
        )
      }
    )

    output$download_posttreatment_dataset <- shiny::downloadHandler(
      filename = function() {
        shiny::req(isTRUE(rv$step3_done), rv$data)

        base_name <- rv$dataset_name %||% "dashboard-data"
        base_name <- tools::file_path_sans_ext(basename(base_name))
        paste0(base_name, "-dashboard-data.csv")
      },
      content = function(file) {
        shiny::req(isTRUE(rv$step3_done), rv$data)

        log_home_info(glue::glue(
          "[Session {session_code}] Downloading mapped dashboard data | dataset={rv$dataset_name} | rows={nrow(rv$data)} | cols={ncol(rv$data)}"
        ))

        readr::write_csv(rv$data, file)
      }
    )

    output$filterControls <- shiny::renderUI({
      if (!rv$ready_for_filters) {
        return(
          shiny::tagList(
            shinyjs::disabled(shinyWidgets::pickerInput(
              inputId = ns("filter_var"),
              label = "Filter:",
              choices = c("Select a filter column" = ""),
              selected = "",
              multiple = FALSE,
              options = list(
                `live-search` = TRUE,
                `style` = "btn-light",
                `none-selected-text` = "Select a filter column"
              )
            )),
            shinyjs::disabled(shinyWidgets::pickerInput(
              inputId = ns("filter_values"),
              label = "Values:",
              choices = character(0),
              selected = character(0),
              multiple = TRUE,
              options = list(
                `actions-box` = TRUE,
                `live-search` = TRUE,
                `style` = "btn-light",
                `none-selected-text` = "Select a filter column first"
              )
            ))
          )
        )
      }

      shiny::req(rv$unfiltered)

      grouping_vars <- rv$validation$variable_sets$grouping_vars %||%
        character()

      filter_choices <- c(
        "Select a filter column" = "",
        stats::setNames(grouping_vars, grouping_vars)
      )

      log_home_debug(glue::glue(
        "[Session {session_code}] Rendering filter controls | available={paste(grouping_vars, collapse = ', ')} | selected=none"
      ))

      shiny::tagList(
        shinyWidgets::pickerInput(
          inputId = ns("filter_var"),
          label = "Filter:",
          choices = filter_choices,
          selected = "",
          multiple = FALSE,
          options = list(
            `live-search` = TRUE,
            `style` = "btn-light",
            `none-selected-text` = "Select a filter column",
            `dropupAuto` = FALSE,
            `container` = dropdown_container,
            `size` = 8
          )
        ),
        shiny::uiOutput(ns("filterValueControls"))
      )
    })

    output$filterValueControls <- shiny::renderUI({
      shiny::req(rv$unfiltered)

      if (is_blank(input$filter_var)) {
        return(
          shinyjs::disabled(shinyWidgets::pickerInput(
            inputId = ns("filter_values"),
            label = "Values:",
            choices = character(0),
            selected = character(0),
            multiple = TRUE,
            options = list(
              `actions-box` = TRUE,
              `live-search` = TRUE,
              `style` = "btn-light",
              `none-selected-text` = "Select a filter column first",
              `dropupAuto` = FALSE,
              `container` = dropdown_container,
              `size` = 8
            )
          ))
        )
      }

      vals <- rv$unfiltered |>
        dplyr::pull(input$filter_var) |>
        unique() |>
        stats::na.omit() |>
        sort()

      log_home_debug(glue::glue(
        "[Session {session_code}] Rendering filter values | var={input$filter_var} | values={paste(vals, collapse = ', ')} | selected=none"
      ))

      shinyWidgets::pickerInput(
        inputId = ns("filter_values"),
        label = "Values:",
        choices = vals,
        selected = character(0),
        multiple = TRUE,
        options = list(
          `actions-box` = TRUE,
          `live-search` = TRUE,
          `style` = "btn-light",
          `none-selected-text` = "Select filter values",
          `dropupAuto` = FALSE,
          `container` = dropdown_container,
          `size` = 8
        )
      )
    })

    shiny::observeEvent(input$apply_filters, {
      shiny::req(rv$unfiltered)

      if (is_blank(input$filter_var)) {
        rv$data <- rv$unfiltered
        rv$step3_done <- TRUE

        log_home_info(glue::glue(
          "[Session {session_code}] Optional filters skipped | no filter column selected | rows={nrow(rv$data)}"
        ))

        shiny::showNotification(
          "No filter selected. All rows are available for download.",
          type = "message"
        )

        return(invisible(NULL))
      }

      if (is.null(input$filter_values) || length(input$filter_values) == 0L) {
        rv$data <- rv$unfiltered
        rv$step3_done <- TRUE

        log_home_info(glue::glue(
          "[Session {session_code}] Optional filters skipped | var={input$filter_var} | no values selected | rows={nrow(rv$data)}"
        ))

        shiny::showNotification(
          "No filter values selected. All rows are available for download.",
          type = "message"
        )

        return(invisible(NULL))
      }

      log_home_info(glue::glue(
        "[Session {session_code}] Applying global filter | var={input$filter_var} | selected_count={length(input$filter_values)}"
      ))

      log_home_debug(glue::glue(
        "[Session {session_code}] Selected filter values | {paste(input$filter_values, collapse = ', ')}"
      ))

      rv$data <- data_apply_filter(
        rv$unfiltered,
        input$filter_var,
        input$filter_values
      )

      rv$step3_done <- TRUE

      log_home_info(glue::glue(
        "[Session {session_code}] Global filter applied | rows_before={nrow(rv$unfiltered)} | rows_after={nrow(rv$data)}"
      ))

      shiny::showNotification(
        glue::glue(
          "Filters applied. {nrow(rv$data)} rows are available for download."
        ),
        type = "message"
      )
    })

    shiny::observeEvent(input$reset_filters, {
      log_home_info(glue::glue(
        "[Session {session_code}] Full Home page reset requested"
      ))

      session$reload()
    })

    log_home_info(glue::glue(
      "[Session {session_code}] Home/global filter server ready"
    ))

    rv
  })
}
