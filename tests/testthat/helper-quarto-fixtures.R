# Exercise the delivered project through Quarto, outside the app and checkout.
quarto_export_render <- function(directory, document = NULL) {
  quarto <- Sys.which("quarto")
  testthat::skip_if(!nzchar(quarto), "Install the Quarto CLI to run document-render regressions.")
  testthat::skip_if_not_installed("knitr")
  testthat::skip_if_not_installed("rmarkdown")
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  log_file <- file.path(directory, "render.log")
  withr::local_dir(directory)
  withr::local_envvar(c(
    R_PROFILE_USER = "", R_ENVIRON_USER = "", R_TESTS = "", RENV_PROJECT = "",
    QUARTO_R = R.home("bin"),
    R_LIBS_USER = paste(.libPaths(), collapse = .Platform$path.sep),
    XDG_CACHE_HOME = file.path(directory, ".cache")
  ))
  arguments <- c("render", if (!is.null(document)) shQuote(document), "--quiet")
  status <- system2(quarto, arguments, stdout = log_file, stderr = log_file)
  if (status != 0L) stop(paste(readLines(log_file, warn = FALSE), collapse = "\n"), call. = FALSE)
  invisible(directory)
}

quarto_export_data <- function(pin, index, directory) {
  file <- paste0(tools::file_path_sans_ext(dashboard_quarto_filename(pin, index)), "_data.csv")
  # The CSV is an output of the real render, not a second execution of extracted code.
  readr::read_csv(file.path(directory, file),
                  col_types = readr::cols(.default = readr::col_character()),
                  show_col_types = FALSE) |>
    dplyr::mutate(dplyr::across(-dplyr::any_of(c("period", "group", "subgroup", "series")), as.double))
}

# Execute the actual downloaded document in a fresh R process. Full Quarto
# rendering is covered separately; this keeps the wider scenario matrix quick.
quarto_export_execute <- function(document, directory) {
  directory <- normalizePath(directory, winslash = "/", mustWork = TRUE)
  document <- normalizePath(document, winslash = "/", mustWork = TRUE)
  wrapper <- file.path(directory, "run-document.R")
  result <- file.path(directory, "document-result.rds")
  log_file <- file.path(directory, "execution.log")
  writeLines(c(
    paste0(".libPaths(", dashboard_r_scripts_literal(.libPaths()), ")"),
    paste0("setwd(", dashboard_r_scripts_literal(directory), ")"),
    "knitr::opts_chunk$set(message = FALSE, fig.path = 'figures/')",
    "report <- new.env(parent = globalenv())",
    paste0("knitr::knit(", dashboard_r_scripts_literal(document),
           ", output = 'executed.md', envir = report, quiet = TRUE)"),
    "display <- list(title = report$plot$labels$title,",
    "  angle = report$plot$theme$axis.text.x$angle,",
    "  y_labels = ggplot2::ggplot_build(report$plot)$layout$panel_params[[1]]$y$scale$get_labels(c(9999, 10100, 10400000, 1000000000)))",
    paste0("saveRDS(list(data = report$analysis_data, display = display), ",
           dashboard_r_scripts_literal(result), ")")
  ), wrapper, useBytes = TRUE)
  rscript <- file.path(R.home("bin"), if (.Platform$OS.type == "windows") "Rscript.exe" else "Rscript")
  withr::local_envvar(R_TESTS = "")
  status <- system2(rscript, c("--vanilla", shQuote(wrapper)), stdout = log_file, stderr = log_file)
  if (status != 0L) stop(paste(readLines(log_file, warn = FALSE), collapse = "\n"), call. = FALSE)
  readRDS(result)
}
