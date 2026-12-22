#' Convert ReactiveValues to Plain R List
#'
#' Recursively extracts reactive values into an unreactive named R list.
#' Nested \code{reactivevalues} objects are recursively traversed and converted.
#'
#' @param rv A Shiny \code{reactivevalues} object.
#'
#' @return A nested R list containing all current values.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   values <- reactiveValues(a = 1, b = "hello")
#'   plain_list <- rvsToList(values)
#' }
rvsToList <- function(rv) {
  if (!inherits(rv, "reactivevalues")) {
    return(rv)
  }
  lst <- shiny::reactiveValuesToList(rv)
  for (name in names(lst)) {
    if (inherits(lst[[name]], "reactivevalues")) {
      lst[[name]] <- rvsToList(lst[[name]])
    }
  }
  lst
}

#' Bind All Registered Settings to Reactive Values
#'
#' Establishes continuous two-way synchronization between Shiny UI input widgets
#' and a central \code{reactiveValues} container. Whenever a user interacts with a widget,
#' the reactive values container (and any designated subgroups) is updated immediately.
#'
#' @param session The Shiny session object.
#' @param input The Shiny input object.
#' @param settings A Shiny \code{reactivevalues} object storing application settings.
#' @param input_types Optional named list of input types. Defaults to \code{\link{get_registered_types}()}.
#' @param input_subgroups Optional named list of subgroups. Defaults to \code{\link{get_registered_subgroups}()}.
#' @param input_rules Optional named list of \code{\link{bw_rule}} overrides.
#' @param input_bindings Optional named list of logical \code{bind} flags overriding the registry.
#' @param input_validators Optional named list of logical \code{validate} flags overriding the registry.
#' @param default_invalid_action Default UI action when invalid input is caught:
#'   \code{"modal"} (default), \code{"notify"}, \code{"revert"}, or \code{"clamp"}.
#' @param on_invalid Optional global callback \code{function(info)} invoked alongside per-widget hooks
#'   whenever invalid input is rejected.
#'
#' @return Invisibly returns the character vector of bound (\code{bind = TRUE}) input IDs.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   server <- function(input, output, session) {
#'     settings <- reactiveValues()
#'     bind_all_settings(session, input, settings)
#'   }
#' }
bind_all_settings <- function(session,
                              input,
                              settings,
                              input_types = NULL,
                              input_subgroups = NULL,
                              input_rules = NULL,
                              input_bindings = NULL,
                              input_validators = NULL,
                              default_invalid_action = c("modal", "notify", "revert", "clamp"),
                              on_invalid = NULL) {
  default_invalid_action <- match.arg(default_invalid_action)

  types <- get_registered_types(input_types)
  bindings <- get_registered_bindings(input_bindings)

  bind_validators(
    session = session,
    input = input,
    input_types = types,
    input_rules = input_rules,
    input_validators = input_validators,
    default_invalid_action = default_invalid_action,
    on_invalid = on_invalid,
    settings = settings,
    input_bindings = bindings,
    input_subgroups = input_subgroups
  )

  bound_ids <- names(types)[vapply(names(types), function(id) isTRUE(bindings[[id]] %||% TRUE), logical(1))]
  invisible(bound_ids)
}

#' Save Application Settings to Disk
#'
#' Serializes the application settings stored in a \code{reactivevalues} object or
#' list to disk in either RDS or JSON format. Automatically appends audit metadata
#' such as timestamp and username.
#'
#' @param settings A Shiny \code{reactivevalues} object or list.
#' @param file_path File destination path (defaults to \code{"user_settings/current.rds"}).
#' @param format Serialization format: \code{"auto"} (inferred from file extension), \code{"rds"}, or \code{"json"}.
#' @param metadata Optional named list of custom metadata attributes to attach.
#'
#' @return The normalized file path where settings were saved.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   save_settings(settings, "my_config.json")
#' }
save_settings <- function(settings, file_path = "user_settings/current.rds",
                          format = c("auto", "rds", "json"), metadata = list()) {
  format <- match.arg(format)
  if (format == "auto") {
    format <- if (grepl("\\.json$", file_path, ignore.case = TRUE)) "json" else "rds"
  }

  # Safely extract pure list from reactivevalues
  settings_list <- if (inherits(settings, "reactivevalues")) rvsToList(settings) else as.list(settings)

  # Attach metadata
  settings_list$metadata <- utils::modifyList(
    list(
      saved_at = format(Sys.time(), "%Y-%m-%d %H:%M:%S %Z"),
      saved_by = tryCatch(Sys.info()[["user"]], error = function(e) "unknown"),
      package = "BindableWidgets",
      version = "0.1.0"
    ),
    as.list(metadata)
  )

  # Ensure target directory exists
  dir.create(dirname(file_path), recursive = TRUE, showWarnings = FALSE)

  if (format == "rds") {
    saveRDS(settings_list, file_path)
  } else if (format == "json") {
    jsonlite::write_json(settings_list, file_path, pretty = TRUE, auto_unbox = TRUE, null = "null", dataframe = "rows")
  }

  message("Settings saved successfully to: ", file_path)
  return(invisible(file_path))
}

#' Load Application Settings from Disk
#'
#' Reads a saved configuration file (RDS or JSON), updates the corresponding
#' \code{reactivevalues} object, and automatically pushes updated values back to
#' the registered UI widgets on the Shiny client.
#'
#' @param session The Shiny session object.
#' @param settings The Shiny \code{reactivevalues} object storing application settings.
#' @param file_path Path to the RDS or JSON settings file.
#' @param input_types Optional named list of input types. Defaults to \code{\link{get_registered_types}()}.
#' @param input_rules Optional named list of \code{\link{bw_rule}} overrides.
#' @param input_bindings Optional named list of logical \code{bind} flags.
#' @param validate Logical; if \code{TRUE} (default), validate loaded entries against
#'   registered rules before modifying \code{settings} or client widgets.
#' @param invalid_action Feedback mode if a file contains invalid settings:
#'   \code{"modal"} (default), \code{"notify"}, \code{"revert"}, or \code{"warn_only"}.
#' @param fallback_values Optional named list of fallback values used if an invalid setting
#'   is encountered when no prior valid setting exists.
#' @param on_invalid Optional callback \code{function(info)} invoked for each invalid setting loaded.
#'
#' @return A character vector of any bound (\code{bind = TRUE}) setting IDs that were missing from
#'   the file, with an optional \code{"invalid_settings"} attribute naming any rejected entries.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   missing <- load_settings(session, settings, "my_config.json")
#' }
load_settings <- function(session,
                          settings,
                          file_path,
                          input_types = NULL,
                          input_rules = NULL,
                          input_bindings = NULL,
                          validate = TRUE,
                          invalid_action = c("modal", "notify", "revert", "warn_only"),
                          fallback_values = NULL,
                          on_invalid = NULL) {
  invalid_action <- match.arg(invalid_action)

  if (!file.exists(file_path)) {
    warning("Settings file does not exist: ", file_path)
    return(FALSE)
  }

  types <- get_registered_types(input_types)
  bindings <- get_registered_bindings(input_bindings)
  validators <- get_registered_validators()
  rules <- get_registered_rules(input_rules)
  meta_all <- get_registered_meta()
  subgroups <- get_registered_subgroups()

  lst <- tryCatch({
    if (grepl("\\.json$", file_path, ignore.case = TRUE)) {
      jsonlite::read_json(file_path, simplifyVector = FALSE)
    } else {
      readRDS(file_path)
    }
  }, error = function(e) {
    warning("Failed to parse settings file: ", e$message)
    return(NULL)
  })

  if (is.null(lst)) return(FALSE)

  # Remove metadata wrapper if present
  lst$metadata <- NULL

  # Only bound (bind = TRUE) widgets participate in settings save/load
  registered_ids <- names(types)[vapply(names(types), function(id) isTRUE(bindings[[id]] %||% TRUE), logical(1))]
  missing_settings <- character(0)
  invalid_entries <- list()

  state <- .get_session_validation_state(session)
  last_valid <- state$last_valid

  for (id in registered_ids) {
    if (!is.null(lst[[id]])) {
      val <- lst[[id]]
      type <- types[[id]] %||% "text"
      wrule <- rules[[id]]
      wmeta <- meta_all[[id]]
      is_val <- isTRUE(validate) && isTRUE(validators[[id]] %||% TRUE) && !is.null(wrule)

      final_val <- val
      if (is_val && !(type %in% c("table", "bindable_table"))) {
        res <- validate_value(wrule, val, meta = wmeta, type = type)
        if (!isTRUE(res$ok)) {
          current_setting <- if (inherits(settings, "reactivevalues")) {
            shiny::isolate(settings[[id]])
          } else {
            settings[[id]]
          }
          reset_val <- if (!is.null(fallback_values) && !is.null(fallback_values[[id]])) {
            .coerce_by_type(fallback_values[[id]], type)
          } else if (exists(id, envir = last_valid, inherits = FALSE)) {
            get(id, envir = last_valid, inherits = FALSE)
          } else if (!is.null(current_setting)) {
            current_setting
          } else {
            .resolve_reset_value(id, last_valid, wrule, wmeta, type)
          }

          assign(id, reset_val, envir = last_valid)
          settings[[id]] <- reset_val
          state$validated[[id]] <- reset_val
          for (group_name in (subgroups[[id]] %||% character(0))) {
            if (is.null(settings[[group_name]])) settings[[group_name]] <- list()
            settings[[group_name]][[id]] <- reset_val
          }
          .update_widget_value(session, id, type, reset_val)

          info <- list(
            id = id,
            label = wrule$label %||% wmeta$label %||% id,
            raw_value = val,
            reset_value = reset_val,
            message = res$message %||% sprintf("Invalid preset value for %s.", id),
            source = "load_settings"
          )
          invalid_entries[[id]] <- info
          .invoke_invalid_hooks(wrule, on_invalid, info)
          next
        }
        final_val <- res$value
      }

      if (type %in% c("table", "bindable_table")) {
        coerced <- coerce_bindable_table_payload(final_val)
        settings[[id]] <- coerced
        assign(id, coerced, envir = last_valid)
        state$validated[[id]] <- coerced
        .update_widget_value(session, id, type, coerced)
      } else {
        coerced_ok <- .coerce_by_type(final_val, type)
        settings[[id]] <- coerced_ok
        assign(id, coerced_ok, envir = last_valid)
        state$validated[[id]] <- coerced_ok
        for (group_name in (subgroups[[id]] %||% character(0))) {
          if (is.null(settings[[group_name]])) settings[[group_name]] <- list()
          settings[[group_name]][[id]] <- coerced_ok
        }
        .update_widget_value(session, id, type, coerced_ok)
      }
    } else {
      missing_settings <- c(missing_settings, id)
      warning(paste("Missing setting in loaded configuration file:", id))
    }
  }

  if (length(invalid_entries) > 0 && !is.null(session)) {
    lines <- vapply(invalid_entries, function(e) {
      sprintf("%s: rejected '%s', kept '%s' (%s)", e$label, as.character(e$raw_value), as.character(e$reset_value), e$message)
    }, character(1))

    if (identical(invalid_action, "modal")) {
      tryCatch({
        shiny::showModal(
          shiny::modalDialog(
            title = shiny::tagList(shiny::icon("exclamation-triangle"), " Invalid Settings Blocked in File"),
            shiny::p("One or more values in the loaded settings file violated safety/validation rules and were reset:"),
            shiny::tags$ul(lapply(lines, shiny::tags$li)),
            easyClose = TRUE,
            footer = shiny::modalButton("OK")
          ),
          session = session
        )
      }, error = function(e) NULL)
    } else if (identical(invalid_action, "notify")) {
      tryCatch({
        shiny::showNotification(
          paste("Blocked invalid settings in file:", paste(lines, collapse = "; ")),
          type = "error",
          duration = 10,
          session = session
        )
      }, error = function(e) NULL)
    }
  }

  if (length(invalid_entries) > 0) {
    attr(missing_settings, "invalid_settings") <- invalid_entries
  }

  return(invisible(missing_settings))
}

#' Export Settings for Shiny Download Handler
#'
#' Prepares application settings for direct user download via Shiny's \code{downloadHandler}.
#'
#' @param settings A Shiny \code{reactivevalues} object or list.
#' @param format Format to export: \code{"json"} or \code{"rds"}.
#' @param metadata Optional metadata list to attach.
#'
#' @return A function suitable for use inside \code{downloadHandler(content = ...)}.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   output$download_btn <- downloadHandler(
#'     filename = function() "settings.json",
#'     content = export_settings_handler(settings, format = "json")
#'   )
#' }
export_settings_handler <- function(settings, format = c("json", "rds"), metadata = list()) {
  format <- match.arg(format)
  function(file) {
    save_settings(settings = settings, file_path = file, format = format, metadata = metadata)
  }
}

#' Import Settings from Shiny File Input
#'
#' Convenience wrapper for \code{\link{load_settings}()} specifically designed
#' for handling uploaded files from \code{shiny::fileInput()}.
#'
#' @param session The Shiny session object.
#' @param settings The Shiny \code{reactivevalues} object.
#' @param upload_file The list or data frame provided by \code{input$file_upload}.
#' @param input_types Optional named list of input types.
#'
#' @return Missing setting names (invisibly).
#' @export
import_settings_upload <- function(session, settings, upload_file, input_types = NULL) {
  if (is.null(upload_file) || is.null(upload_file$datapath)) {
    warning("No valid file upload provided")
    return(character(0))
  }
  load_settings(session = session, settings = settings, file_path = upload_file$datapath, input_types = input_types)
}

