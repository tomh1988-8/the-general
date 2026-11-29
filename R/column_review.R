# Keep draft edits separate from confirmed choices and accepted mapped data.
column_review <- function() {
  state <- list(raw_upload = NULL, source_name = NULL, suggestions = NULL,
    board = NULL, saved = NULL, is_open = FALSE, epoch = 0L, focus = NULL, contract = NULL)

  read <- function() state[setdiff(names(state), "saved")]
  finish <- function(next_state, changed = FALSE, notices = list()) {
    state <<- next_state
    list(review = read(), dataset_changed = changed, notices = notices)
  }

  dispatch <- function(action, value = NULL) {
    next_state <- state
    if (action == "upload") {
      next_state <- list(raw_upload = value$data, source_name = value$source_name,
        suggestions = data_user_mapping_suggestions(value$data), board = NULL, saved = NULL,
        is_open = FALSE, epoch = state$epoch + 1L, focus = NULL, contract = NULL)
      return(finish(next_state, changed = TRUE))
    }
    if (action == "open") {
      if (is.null(state$raw_upload)) return(finish(state))
      next_state$board <- state$saved %||% column_review_board(state$suggestions)
      next_state$is_open <- TRUE
      next_state$epoch <- state$epoch + 1L
      next_state$focus <- NULL
      return(finish(next_state))
    }
    if (action == "cancel") {
      next_state$is_open <- FALSE
      next_state$board <- NULL
      return(finish(next_state))
    }
    if (action == "edit") {
      if (!state$is_open || !isTRUE(value$epoch == state$epoch)) return(finish(state))
      i <- value$index
      board <- state$board
      if (length(i) != 1L || !i %in% seq_len(nrow(board))) return(finish(state))
      roles <- c("time", "numeric", "categorical")
      if (value$action %in% c("left", "right")) {
        position <- match(column_review_roles(board)[i], roles)
        destination <- position + if (value$action == "left") -1L else 1L
        if (!destination %in% seq_along(roles)) return(finish(state))
        board$role[i] <- roles[destination]
        board$as_categorical[i] <- FALSE
      } else if (value$action == "include") {
        board$included[i] <- isTRUE(value$value)
      } else if (value$action == "as_categorical" && board$role[i] == "numeric") {
        board$as_categorical[i] <- isTRUE(value$value)
      } else if (value$action == "time_kind" && board$role[i] == "time" &&
                 value$value %in% names(data_time_kind_labels())) {
        board$time_kind[i] <- value$value
      } else {
        return(finish(state))
      }
      next_state$board <- board
      next_state$focus <- list(index = i, action = value$action)
      return(finish(next_state))
    }
    if (action == "confirm") {
      if (!state$is_open) return(finish(state))
      selection <- column_review_selection(state$board)
      if (length(selection$time) != 1L || !length(selection$numeric) || !length(selection$categorical)) {
        return(finish(state, notices = list(list(type = "warning", message =
          "Keep exactly one time column, at least one numeric and one categorical column ticked."))))
      }
      contract <- data_ingest_uploaded_sheet(state$raw_upload, state$source_name,
        time_column = selection$time, time_kind = selection$time_kind,
        numeric_columns = selection$numeric, categorical_columns = selection$categorical)
      if (contract$status == "fatal") {
        return(finish(state, notices = list(list(type = "error", message = contract$error %||%
          "Those selected columns could not produce a usable dashboard dataset."))))
      }
      next_state$contract <- contract
      next_state$saved <- state$board
      next_state$board <- NULL
      next_state$is_open <- FALSE
      notices <- list(list(type = "message", message =
        "Selected columns loaded. Apply filters or continue with all rows to unlock the download."))
      failures <- contract$transformation_report$parse_failures
      if (nrow(failures)) {
        notices <- append(notices, list(list(type = "warning", persistent = TRUE,
          message = paste0("Unrecognised values became NA: ", paste(
            paste0(failures$original_name, " (", failures$failed_count, ")"), collapse = ", "
          ), ". Check the downloaded data before analysis."))))
      }
      return(finish(next_state, changed = TRUE, notices = notices))
    }
    stop("Unsupported column-review action: ", action, call. = FALSE)
  }
  list(dispatch = dispatch, state = read)
}

column_review_board <- function(suggestions) {
  tibble::tibble(
    column = suggestions$column,
    role = ifelse(suggestions$suggested_role == "review", "categorical", suggestions$suggested_role),
    time_kind = suggestions$time_kind,
    included = suggestions$suggested_role != "review",
    as_categorical = FALSE
  )
}

# Keep the checkbox reversible while giving the selected column one active role.
column_review_roles <- function(board) {
  ifelse(board$role == "numeric" & board$as_categorical, "categorical", board$role)
}

column_review_selection <- function(board) {
  roles <- column_review_roles(board)
  list(
    time = board$column[board$included & roles == "time"],
    time_kind = board$time_kind[board$included & roles == "time"],
    numeric = board$column[board$included & roles == "numeric"],
    categorical = board$column[board$included & roles == "categorical"]
  )
}
