#' Bindable Table Input Widget
#'
#' Creates an interactive tabular sequencer widget that supports cell editing,
#' optional contiguous multi-row grouping with repeat counts, drag-and-drop reordering,
#' row duplication, and deletion. The widget seamlessly synchronizes its tabular state
#' to Shiny inputs and settings managers via two-way reactive binding.
#'
#' @param inputId The `input` slot that will be used to access the table value.
#' @param label Optional display label for the control.
#' @param columns Named list describing the column specifications. Each entry may specify:
#'   \itemize{
#'     \item \code{name}: Display header label.
#'     \item \code{type}: Type definition (e.g. \code{logical(0)}, \code{numeric(0)}, \code{character(0)}, or string equivalents).
#'     \item \code{default}: Default value for newly inserted rows and recovery fallback.
#'     \item \code{min}, \code{max}: Numeric or open string constraints (e.g. \code{">0"}, \code{"<100"}) for numeric columns.
#'     \item \code{min_inclusive}, \code{max_inclusive}: Logical endpoint inclusivity overrides.
#'     \item \code{allow_na}, \code{allow_empty}, \code{pattern}: Optional empty/regex validation constraints.
#'     \item \code{eps}, \code{step}, \code{validate_fun}, \code{invalid_action}, \code{notify_on_correction}, \code{on_invalid}, \code{message}: Optional per-column cell validation/clamping settings. Supplying \code{validate_fun = function(x)} (or a \code{bw_rule()} object as the column entry) validates individual cell edits immediately in R upon cell commit rather than on the whole table.
#'     \item \code{width}: Optional CSS width for the column (e.g. \code{"100px"}).
#'   }
#' @param validate_fun Optional table-level shorthand: \code{NULL} (default) or \code{"clamp"}
#'   (clamps bounded numeric columns automatically). Custom \code{function(x)} validators are
#'   cell-scoped and must be attached per column inside \code{columns}.
#' @param data Initial data as a \code{data.frame} or \code{data.table}.
#' @param value Alias for \code{data}.
#' @param allow_grouping Logical; if \code{TRUE} (default), enables multi-row grouping, loop repeats, and group drag handles. If \code{FALSE}, all grouping and repeating functionality is omitted.
#' @param enable_groups Alias for \code{allow_grouping}.
#' @param subgroups Optional character vector of setting subgroups this input belongs to.
#' @param width Width of the widget container (e.g. \code{"100\%"}).
#' @param height Height of the widget container (optional).
#' @inheritParams numericInput2
#'
#' @return A Shiny UI widget element.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   library(data.table)
#'
#'   cols <- list(
#'     use = list(name = "Use", type = logical(0), default = TRUE),
#'     name = list(name = "Step Name", type = character(0), default = "Step", allow_empty = FALSE),
#'     position = list(name = "Position (\\%)", type = numeric(0), min = 0, max = 100, default = 0),
#'     speed = list(name = "Speed (\\%)", type = numeric(0), min = 1, max = 100, default = 100),
#'     hold = list(name = "Hold (s)", type = numeric(0), min = ">0", max = 3600, default = 1.0)
#'   )
#'   bindableTableInput("seq_table", label = "Protocol Steps", columns = cols,
#'                      updateOn = "blur", invalid_action = "modal")
#' }
bindableTableInput <- function(inputId,
                               label = NULL,
                               columns = NULL,
                               data = NULL,
                               value = NULL,
                               allow_grouping = TRUE,
                               enable_groups = TRUE,
                               subgroups = character(0),
                               width = "100%",
                               height = NULL,
                               ...,
                               bind = TRUE,
                               validate = TRUE,
                               validate_fun = NULL,
                               updateOn = c("change", "blur"),
                               debounce_ms = NULL,
                               eps = NULL,
                               fallback = NULL,
                               invalid_action = c("modal", "notify", "revert", "clamp", "none"),
                               notify_on_correction = FALSE,
                               on_invalid = NULL,
                               message = NULL,
                               tooltip = NULL,
                               help = NULL) {
  extra_args <- list(...)

  # Resolve data / value alias
  actual_data <- if (!is.null(value)) value else if (!is.null(data)) data else extra_args$data

  # Resolve allow_grouping / enable_groups alias
  is_grouping_allowed <- if (!missing(allow_grouping)) {
    isTRUE(allow_grouping)
  } else if (!missing(enable_groups)) {
    isTRUE(enable_groups)
  } else if (!is.null(extra_args$allow_grouping)) {
    isTRUE(extra_args$allow_grouping)
  } else {
    TRUE
  }

  # If columns was omitted, check if column definitions were passed via ...
  if (is.null(columns) && length(extra_args) > 0) {
    candidate_cols <- extra_args[vapply(extra_args, is.list, logical(1))]
    if (length(candidate_cols) > 0) {
      columns <- candidate_cols
    }
  }

  if (is.function(validate_fun)) {
    stop(
      "bindableTableInput(): custom `validate_fun` closures are cell-scoped and must be attached ",
      "per column inside `columns = list(col = list(..., validate_fun = fn))`. ",
      "Top-level `validate_fun` only accepts NULL or \"clamp\".",
      call. = FALSE
    )
  }

  # Fallback default columns if omitted
  if (is.null(columns)) {
    columns <- list(
      use = list(name = "Use", type = logical(0), default = TRUE),
      name = list(name = "Step Name", type = character(0), default = "Step"),
      position = list(name = "Position (%)", type = numeric(0), min = 0, max = 100, default = 0.0),
      speed = list(name = "Speed (%)", type = numeric(0), min = 1, max = 100, default = 100.0),
      hold = list(name = "Hold (s)", type = numeric(0), min = 0.1, default = 1.0)
    )
  }

  # Normalize column definitions first (allows passing bw_rule() directly as a column spec)
  norm_columns <- list()
  for (col_id in names(columns)) {
    raw_col <- columns[[col_id]]
    if (inherits(raw_col, "bw_rule")) {
      rf <- unclass(raw_col)
      inferred_type <- if (!is.null(rf$min) || !is.null(rf$max)) "numeric" else if (!is.null(rf$choices)) "select" else "character"
      raw_col <- list(
        name = rf$label %||% col_id,
        type = inferred_type,
        default = rf$fallback,
        min = rf$min,
        max = rf$max,
        min_inclusive = rf$min_inclusive,
        max_inclusive = rf$max_inclusive,
        eps = rf$eps,
        allow_na = rf$allow_na,
        allow_empty = rf$allow_empty,
        pattern = rf$pattern,
        choices = rf$choices,
        validate_fun = rf$validate_fun,
        invalid_action = rf$invalid_action,
        notify_on_correction = rf$notify_on_correction,
        on_invalid = rf$on_invalid,
        message = rf$message
      )
    } else if (inherits(raw_col$rule, "bw_rule")) {
      rf <- unclass(raw_col$rule)
      raw_col$min <- raw_col$min %||% rf$min
      raw_col$max <- raw_col$max %||% rf$max
      if (is.null(raw_col$min_inclusive)) raw_col$min_inclusive <- rf$min_inclusive
      if (is.null(raw_col$max_inclusive)) raw_col$max_inclusive <- rf$max_inclusive
      raw_col$eps <- raw_col$eps %||% rf$eps
      if (is.null(raw_col$allow_na)) raw_col$allow_na <- rf$allow_na
      if (is.null(raw_col$allow_empty)) raw_col$allow_empty <- rf$allow_empty
      raw_col$pattern <- raw_col$pattern %||% rf$pattern
      raw_col$choices <- raw_col$choices %||% rf$choices
      raw_col$validate_fun <- raw_col$validate_fun %||% rf$validate_fun
      raw_col$invalid_action <- raw_col$invalid_action %||% rf$invalid_action
      if (is.null(raw_col$notify_on_correction)) raw_col$notify_on_correction <- rf$notify_on_correction
      raw_col$on_invalid <- raw_col$on_invalid %||% rf$on_invalid
      raw_col$message <- raw_col$message %||% rf$message
    }
    norm_columns[[col_id]] <- raw_col
  }
  columns <- norm_columns

  norm_data <- normalize_bindable_table_data(actual_data, columns)

  # Serialize columns cleanly (including open bounds & validation constraints)
  col_specs <- list()
  reg_cols <- list()
  for (col_id in names(columns)) {
    col_def <- columns[[col_id]]
    col_type <- if (is.logical(col_def$type) || identical(col_def$type, "logical")) "logical"
    else if (is.numeric(col_def$type) || identical(col_def$type, "numeric")) "numeric"
    else if (identical(col_def$type, "select")) "select"
    else "character"

    min_spec <- if (identical(col_type, "numeric")) {
      .parse_bound_spec(col_def$min, default_inclusive = col_def$min_inclusive %||% TRUE, side = "min")
    } else NULL
    max_spec <- if (identical(col_type, "numeric")) {
      .parse_bound_spec(col_def$max, default_inclusive = col_def$max_inclusive %||% TRUE, side = "max")
    } else NULL

    col_default <- col_def$default %||% if (identical(col_type, "logical")) TRUE
    else if (identical(col_type, "numeric")) 0 else ""

    col_eps <- if (identical(col_type, "numeric")) .resolve_eps(col_def$eps %||% eps, col_def$step) else NULL
    col_vfun <- col_def$validate_fun
    is_col_clamp_str <- is.character(col_vfun) && length(col_vfun) == 1L && identical(tolower(trimws(col_vfun)), "clamp")
    if (!is.null(col_vfun) && !is.function(col_vfun) && !is_col_clamp_str) {
      stop("bindableTableInput(): column '", col_id, "' `validate_fun` must be a function, \"clamp\", or NULL.", call. = FALSE)
    }
    col_mode <- col_def$invalid_action %||% if (is_col_clamp_str || inherits(col_vfun, "bw_clamping_fun")) "clamp" else NULL
    has_server_fun <- is.function(col_vfun) && !inherits(col_vfun, "bw_clamping_fun")

    col_specs[[col_id]] <- list(
      id = col_id,
      name = col_def$name %||% col_id,
      type = col_type,
      default = col_default,
      min = if (!is.null(min_spec)) min_spec$value else NULL,
      min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else TRUE,
      max = if (!is.null(max_spec)) max_spec$value else NULL,
      max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else TRUE,
      step = col_def$step,
      eps = col_eps,
      allow_na = isTRUE(col_def$allow_na),
      allow_empty = if (is.null(col_def$allow_empty)) TRUE else isTRUE(col_def$allow_empty),
      pattern = col_def$pattern,
      invalid_action = col_mode,
      notify_on_correction = col_def$notify_on_correction,
      has_server_fun = has_server_fun,
      choices = col_def$choices,
      width = col_def$width
    )
    reg_cols[[col_id]] <- utils::modifyList(
      col_specs[[col_id]],
      list(
        validate_fun = col_vfun,
        on_invalid = col_def$on_invalid,
        message = col_def$message
      )
    )
  }

  update_arg <- match.arg(tolower(updateOn[1]), c("change", "blur"))
  debounce_val <- .validate_debounce_ms(debounce_ms)
  invalid_action_arg <- if (missing(invalid_action)) NULL else match.arg(invalid_action)

  initial_json <- jsonlite::toJSON(norm_data, dataframe = "rows", auto_unbox = TRUE, null = "null")
  cols_json <- jsonlite::toJSON(col_specs, auto_unbox = TRUE, null = "null")

  style_attr <- paste0(
    "width: ", htmltools::validateCssUnit(width), ";",
    if (!is.null(height)) paste0(" height: ", htmltools::validateCssUnit(height), ";") else ""
  )

  label_tag <- if (!is.null(label)) {
    lbl_children <- list(label)
    if (!is.null(tooltip) && nzchar(tooltip)) {
      lbl_children <- c(lbl_children, list(
        " ",
        htmltools::tags$span(
          `data-toggle` = "tooltip",
          title = tooltip,
          style = "margin-left: 4px; color: #64748b; cursor: help; font-weight: normal;",
          htmltools::HTML("&#9432;")
        )
      ))
    }
    htmltools::tags$label(class = "bindable-table-label", lbl_children)
  } else NULL

  resolved_action_for_attr <- invalid_action_arg %||% "modal"
  effective_val_attr <- isTRUE(validate) && !identical(resolved_action_for_attr, "none")

  base_widget <- htmltools::tagList(
    htmltools::singleton(
      htmltools::tags$head(
        htmltools::tags$link(rel = "stylesheet", type = "text/css", href = "bindableWidgets/bindable_table.css"),
        htmltools::tags$script(src = "bindableWidgets/bindable_table.js")
      )
    ),
    htmltools::tags$div(
      id = inputId,
      class = "bindable-table-widget",
      style = style_attr,
      title = if (!is.null(tooltip) && nzchar(tooltip)) tooltip else NULL,
      `data-input-id` = inputId,
      `data-allow-grouping` = if (is_grouping_allowed) "true" else "false",
      `data-enable-groups` = if (is_grouping_allowed) "true" else "false",
      `data-bw-validate` = if (effective_val_attr) "1" else "0",
      `data-bw-label` = label %||% inputId,
      `data-bw-invalid-action` = resolved_action_for_attr,
      `data-bw-update-on` = update_arg,
      `data-bw-debounce-ms` = if (!is.null(debounce_val)) format(debounce_val, trim = TRUE, scientific = FALSE) else NULL,
      `data-bw-notify-adjust` = if (isTRUE(notify_on_correction)) "1" else "0",
      label_tag,
      htmltools::tags$script(type = "application/json", class = "bindable-table-schema", htmltools::HTML(cols_json)),
      htmltools::tags$script(type = "application/json", class = "bindable-table-initial-data", htmltools::HTML(initial_json)),
      htmltools::tags$div(class = "bindable-table-container")
    )
  )

  .finalize_widget_registration(
    tag = base_widget,
    inputId = inputId,
    type = "table",
    label = label %||% inputId,
    value = norm_data,
    columns = reg_cols,
    eps = eps,
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = update_arg,
    debounce_ms = debounce_val,
    finite = FALSE,
    allow_na = FALSE,
    fallback = fallback %||% norm_data,
    invalid_action = invalid_action_arg,
    notify_on_correction = notify_on_correction,
    on_invalid = on_invalid,
    message = message,
    tooltip = NULL,
    help = help
  )
}

#' Update a Bindable Table Input on the Client
#'
#' Sends a message to the browser to replace the rows in a [bindableTableInput()].
#'
#' @param session The Shiny session object.
#' @param inputId The ID of the `bindableTableInput` to update.
#' @param value A \code{data.frame} or \code{data.table} of replacement data.
#' @param label Optional new label for the widget.
#'
#' @return Invisibly returns `TRUE`.
#' @export
updateBindableTableInput <- function(session, inputId, value = NULL, label = NULL) {
  if (is.null(value)) return(invisible(FALSE))
  norm_val <- normalize_bindable_table_data(value)
  session$sendCustomMessage("bindableTable_setValue", list(
    id = inputId,
    rows = norm_val
  ))
  invisible(TRUE)
}

#' Normalize Data for Bindable Table
#'
#' Ensures mandatory tracking columns (\code{_step_id}, \code{_group_id}, \code{_repeats})
#' are present and correctly typed as integer vectors.
#'
#' @param data A \code{data.frame}, \code{data.table}, or \code{NULL}.
#' @param columns Optional column specifications list used to initialize defaults if data is NULL.
#'
#' @return A validated \code{data.table}.
#' @export
normalize_bindable_table_data <- function(data, columns = NULL) {
  if (is.null(data) || nrow(data) == 0) {
    if (is.null(columns)) {
      dt <- data.table::data.table(
        use = logical(0),
        name = character(0),
        position = numeric(0),
        speed = numeric(0),
        hold = numeric(0),
        `_step_id` = integer(0),
        `_group_id` = integer(0),
        `_repeats` = integer(0)
      )
      return(dt)
    }
    cols_init <- list()
    for (nm in names(columns)) {
      cols_init[[nm]] <- rep(columns[[nm]]$default %||% NA, 0)
    }
    cols_init[["_step_id"]] <- integer(0)
    cols_init[["_group_id"]] <- integer(0)
    cols_init[["_repeats"]] <- integer(0)
    return(data.table::as.data.table(cols_init))
  }

  dt <- data.table::copy(data.table::as.data.table(data))

  n_rows <- nrow(dt)
  if (!"_step_id" %in% names(dt)) {
    dt[, `_step_id` := seq_len(n_rows)]
  } else {
    dt[, `_step_id` := as.integer(`_step_id`)]
    if (any(is.na(dt$`_step_id`))) {
      dt[is.na(`_step_id`), `_step_id` := seq_len(.N) + 1000L]
    }
  }

  if (!"_group_id" %in% names(dt)) {
    dt[, `_group_id` := NA_integer_]
  } else {
    dt[, `_group_id` := as.integer(`_group_id`)]
    dt[is.na(`_group_id`) | `_group_id` <= 0L, `_group_id` := NA_integer_]
  }

  if (!"_repeats" %in% names(dt)) {
    dt[, `_repeats` := 1L]
  } else {
    dt[, `_repeats` := as.integer(`_repeats`)]
    dt[is.na(`_repeats`) | `_repeats` < 1L, `_repeats` := 1L]
  }

  return(dt)
}

#' Coerce Client Payload from Bindable Table
#'
#' Converts JSON or list data delivered from the browser into a strictly typed
#' \code{data.table} with integer tracking columns. Unpacks wrapped \code{list(rows = ..., _rev = ...)}
#' envelopes automatically.
#'
#' @param payload A list or data.frame returned from Shiny's input handler.
#'
#' @return A clean \code{data.table}.
#' @export
coerce_bindable_table_payload <- function(payload) {
  if (is.null(payload) || length(payload) == 0) {
    return(normalize_bindable_table_data(NULL))
  }

  if (is.data.frame(payload)) {
    return(normalize_bindable_table_data(payload))
  }

  if (is.list(payload)) {
    # If payload is wrapped in an envelope: list(rows = [...], _rev = ...)
    if ("rows" %in% names(payload)) {
      payload <- payload$rows
    }

    if (is.null(payload) || length(payload) == 0) {
      return(normalize_bindable_table_data(NULL))
    }
    if (is.data.frame(payload)) {
      return(normalize_bindable_table_data(payload))
    }

    # If payload is a named list (e.g. column-major table or accidentally nested settings list)
    if (!is.null(names(payload)) && any(nzchar(names(payload)))) {
      # Column-major data.frame-like list: all elements are atomic vectors of the same length
      if (all(vapply(payload, is.atomic, logical(1)))) {
        lens <- lengths(payload)
        if (length(unique(lens)) == 1L) {
          return(normalize_bindable_table_data(data.table::as.data.table(payload)))
        }
      }
      warning("Ignoring non-tabular named list payload in coerce_bindable_table_payload")
      return(normalize_bindable_table_data(NULL))
    }

    cleaned_rows <- lapply(payload, function(row) {
      if (!is.list(row)) return(NULL)
      lapply(row, function(val) {
        if (is.null(val) || length(val) == 0) NA else val
      })
    })
    cleaned_rows <- Filter(Negate(is.null), cleaned_rows)

    dt <- tryCatch({
      data.table::rbindlist(cleaned_rows, fill = TRUE, use.names = TRUE)
    }, error = function(e) {
      warning("Failed to rbind payload list: ", e$message)
      data.table::data.table()
    })
    return(normalize_bindable_table_data(dt))
  }

  return(normalize_bindable_table_data(NULL))
}

#' Dynamically Enable or Disable Grouping on a Bindable Table
#'
#' Sends a message to the client browser to show or hide multi-row grouping and repeats
#' on the specified [bindableTableInput()]. When disabled, group buttons and the repeat column
#' are hidden, and all steps are treated as single ungrouped rows.
#'
#' @param session The Shiny session object.
#' @param inputId The ID of the `bindableTableInput`.
#' @param allow_grouping Logical; `TRUE` to enable grouping, `FALSE` to disable.
#'
#' @return Invisibly returns `TRUE`.
#' @export
setTableGrouping <- function(session, inputId, allow_grouping = TRUE) {
  session$sendCustomMessage("bindableTable_setAllowGrouping", list(
    id = inputId,
    allow_grouping = isTRUE(allow_grouping)
  ))
  invisible(TRUE)
}

# Register Custom Shiny Input Handler on package load so input[[id]] automatically delivers a data.table
.onLoad <- function(libname, pkgname) {
  if (requireNamespace("shiny", quietly = TRUE)) {
    shiny::registerInputHandler("bindableWidgets.table", function(data, ...) {
      coerce_bindable_table_payload(data)
    }, force = TRUE)
  }
}

.onAttach <- function(libname, pkgname) {
  if (requireNamespace("shiny", quietly = TRUE)) {
    shiny::registerInputHandler("bindableWidgets.table", function(data, ...) {
      coerce_bindable_table_payload(data)
    }, force = TRUE)
  }
}
