#' Bindable Numeric Input
#'
#' A drop-in replacement for [shiny::numericInput()] that registers itself with the
#' BindableWidgets state and validation manager, supporting optional two-way
#' synchronization (\code{bind = TRUE}), automatic bounds/custom validation
#' (\code{validate = TRUE}), commit-on-blur (\code{updateOn = "blur"}), tooltips,
#' inline help hints, and modal recovery to the cached previous valid value.
#'
#' @param inputId The `input` slot that will be used to access the value.
#' @param label Display label for the control, or `NULL` for no label.
#' @param value Initial value.
#' @param min Minimum allowed value (numeric scalar or relational string such as `">0"`).
#' @param max Maximum allowed value (numeric scalar or relational string such as `"<80"`).
#' @param step Interval to use when stepping through values.
#' @param width The width of the input, e.g. \code{'400px'} or \code{'100\%'}.
#' @param subgroups Optional character vector of setting subgroups this input belongs to.
#' @param bind Logical; if `TRUE` (default), bind to `settings` in [bind_all_settings()],
#'   [save_settings()], and [load_settings()]. Set `FALSE` for calibration/hardware
#'   configs that should be validated without entering assay parameter presets.
#' @param validate Logical; if `TRUE` (default), validate against `min`/`max`, finiteness,
#'   and optional `validate_fun` via [bind_validators()] / [bind_all_settings()].
#' @param validate_fun Optional custom R validator `function(x)` returning `TRUE`,
#'   `FALSE` or an error string, [bw_adjusted()], or a replacement number. Helpers such
#'   as [bw_clamp()] and [bw_range()] are provided for convenience.
#' @param updateOn Commit trigger: `"change"` (default) or `"blur"` (commit only on
#'   `Enter`, `Tab`, or moving focus out of the field).
#' @param debounce_ms Optional custom debounce delay in milliseconds (e.g. `800`, or `0` for
#'   immediate updates). When supplied, BindableWidgets bypasses Shiny's 250 ms internal
#'   debouncer, manages timing in JS, and validates before committing.
#' @param min_inclusive Logical; whether numeric `min` is inclusive (default `TRUE`).
#' @param max_inclusive Logical; whether numeric `max` is inclusive (default `TRUE`).
#' @param allow_na Logical; whether blank/`NA` values are allowed (default `FALSE`).
#' @param fallback Recovery value used if invalid input occurs before any prior valid
#'   value has been cached (defaults to `value`, or set e.g. `0`).
#' @param invalid_action Recovery mode when invalid: `"modal"` (popup dialog + reset
#'   to cached previous valid value or fallback), `"notify"` (toast + reset),
#'   `"revert"` (silent reset), or `"clamp"`.
#' @param notify_on_adjust Logical; show notification if `validate_fun` adjusts the value.
#' @param on_invalid Optional callback `function(info)` invoked on rejection with fields
#'   `id`, `label`, `raw_value`, `reset_value`, `message`, and `source`.
#' @param message Optional override error message when invalid.
#' @param tooltip Optional hover tooltip string attached to the label/input.
#' @param help Optional inline hint string or HTML tag rendered beneath the input.
#'
#' @return A numeric input control that can be added to a UI definition.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(
#'     numericInput2(
#'       inputId = "block_temp",
#'       label = "Heater Block Temp (C)",
#'       value = 70,
#'       min = 0,
#'       max = 80,
#'       step = 0.1,
#'       updateOn = "blur",
#'       fallback = 0,
#'       invalid_action = "modal",
#'       tooltip = "Commits only on Enter, Tab, or click-away (0-80 C).",
#'       on_invalid = function(info) {
#'         message("Rejected ", info$raw_value, "; reverted to ", info$reset_value)
#'       }
#'     ),
#'     verbatimTextOutput("safe_temp")
#'   )
#'   server <- function(input, output, session) {
#'     # Standalone validation without a settings container (use bind_all_settings() if binding)
#'     safe <- bind_validators(session, input)
#'     output$safe_temp <- renderPrint(safe$block_temp)
#'   }
#'   shinyApp(ui, server)
#' }
numericInput2 <- function(inputId,
                          label,
                          value,
                          min = NA,
                          max = NA,
                          step = NA,
                          width = NULL,
                          subgroups = character(0),
                          bind = TRUE,
                          validate = TRUE,
                          validate_fun = NULL,
                          updateOn = c("change", "blur"),
                          debounce_ms = NULL,
                          min_inclusive = TRUE,
                          max_inclusive = TRUE,
                          allow_na = FALSE,
                          fallback = NULL,
                          invalid_action = c("modal", "notify", "revert", "clamp"),
                          notify_on_adjust = FALSE,
                          on_invalid = NULL,
                          message = NULL,
                          tooltip = NULL,
                          help = NULL) {
  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive)
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive)
  html_min <- if (!is.null(min_spec) && is.finite(min_spec$value)) min_spec$value else NA
  html_max <- if (!is.null(max_spec) && is.finite(max_spec$value)) max_spec$value else NA

  update_arg <- match.arg(tolower(updateOn[1]), c("change", "blur"))
  widget <- shiny::numericInput(
    inputId = inputId,
    label = label,
    value = value,
    min = html_min,
    max = html_max,
    step = step,
    width = width,
    updateOn = update_arg
  )

  .finalize_widget_registration(
    tag = widget,
    inputId = inputId,
    type = "numeric",
    label = label,
    value = value,
    min = min,
    max = max,
    min_inclusive = min_inclusive,
    max_inclusive = max_inclusive,
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = update_arg,
    debounce_ms = debounce_ms,
    finite = TRUE,
    allow_na = allow_na,
    fallback = fallback,
    invalid_action = match.arg(invalid_action),
    notify_on_adjust = notify_on_adjust,
    on_invalid = on_invalid,
    message = message,
    tooltip = tooltip,
    help = help
  )
}

#' Bindable Text Input
#'
#' A drop-in replacement for [shiny::textInput()] with optional state binding
#' (\code{bind}), validation (\code{validate}, \code{pattern}, \code{allow_empty},
#' \code{validate_fun}), commit-on-blur (\code{updateOn}), tooltips, and inline hints.
#'
#' @inheritParams numericInput2
#' @param value Initial character string value.
#' @param placeholder A character string giving the user a hint as to what can be entered.
#' @param allow_empty Logical; set `FALSE` to disallow blank/whitespace-only entries (default `TRUE`).
#' @param pattern Optional Perl-compatible regular expression that non-empty text must match.
#'
#' @return A text input control that can be added to a UI definition.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   textInput2(
#'     "sample_id", "Sample ID", value = "S001",
#'     allow_empty = FALSE, pattern = "^[A-Za-z0-9_-]+$",
#'     updateOn = "blur", invalid_action = "modal"
#'   )
#' }
textInput2 <- function(inputId,
                       label,
                       value = "",
                       width = NULL,
                       placeholder = NULL,
                       subgroups = character(0),
                       bind = TRUE,
                       validate = TRUE,
                       validate_fun = NULL,
                       updateOn = c("change", "blur"),
                       debounce_ms = NULL,
                       allow_empty = TRUE,
                       pattern = NULL,
                       fallback = NULL,
                       invalid_action = c("modal", "notify", "revert"),
                       notify_on_adjust = FALSE,
                       on_invalid = NULL,
                       message = NULL,
                       tooltip = NULL,
                       help = NULL) {
  update_arg <- match.arg(tolower(updateOn[1]), c("change", "blur"))
  widget <- shiny::textInput(
    inputId = inputId,
    label = label,
    value = value,
    width = width,
    placeholder = placeholder,
    updateOn = update_arg
  )

  .finalize_widget_registration(
    tag = widget,
    inputId = inputId,
    type = "text",
    label = label,
    value = value,
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = update_arg,
    debounce_ms = debounce_ms,
    allow_empty = allow_empty,
    pattern = pattern,
    fallback = fallback,
    invalid_action = match.arg(invalid_action),
    notify_on_adjust = notify_on_adjust,
    on_invalid = on_invalid,
    message = message,
    tooltip = tooltip,
    help = help
  )
}

#' Bindable Select Input
#'
#' A drop-in replacement for [shiny::selectInput()] that registers itself with the
#' BindableWidgets state and validation manager. Note that static \code{choices} are
#' not enforced unless supplied via \code{validate_fun} or \code{allow_empty = FALSE},
#' allowing programmatically updated dropdowns to work seamlessly.
#'
#' @inheritParams numericInput2
#' @param choices List of values to select from.
#' @param selected The initially selected value (or multiple values if `multiple = TRUE`).
#' @param multiple Is selection of multiple items allowed?
#' @param selectize Whether to use selectize.js.
#' @param size The number of items to show in the selection list.
#' @param allow_empty Logical; set `FALSE` to reject empty selection (default `TRUE`).
#'
#' @return A select list control that can be added to a UI definition.
#' @export
selectInput2 <- function(inputId,
                         label,
                         choices,
                         selected = NULL,
                         multiple = FALSE,
                         selectize = TRUE,
                         width = NULL,
                         size = NULL,
                         subgroups = character(0),
                         bind = TRUE,
                         validate = TRUE,
                         validate_fun = NULL,
                         allow_empty = TRUE,
                         fallback = NULL,
                         invalid_action = c("modal", "notify", "revert"),
                         notify_on_adjust = FALSE,
                         on_invalid = NULL,
                         message = NULL,
                         tooltip = NULL,
                         help = NULL) {
  type <- if (isTRUE(multiple)) "select-multiple" else "select"
  widget <- shiny::selectInput(
    inputId = inputId,
    label = label,
    choices = choices,
    selected = selected,
    multiple = multiple,
    selectize = selectize,
    width = width,
    size = size
  )

  init_val <- selected %||% if (!isTRUE(multiple) && length(choices) > 0) unlist(choices, use.names = FALSE)[1] else character(0)

  .finalize_widget_registration(
    tag = widget,
    inputId = inputId,
    type = type,
    label = label,
    value = init_val,
    choices = choices,
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = "change",
    allow_empty = allow_empty,
    fallback = fallback,
    invalid_action = match.arg(invalid_action),
    notify_on_adjust = notify_on_adjust,
    on_invalid = on_invalid,
    message = message,
    tooltip = tooltip,
    help = help
  )
}

#' Bindable Checkbox Input
#'
#' A drop-in replacement for [shiny::checkboxInput()] that registers itself with the
#' BindableWidgets state and validation manager.
#'
#' @inheritParams numericInput2
#' @param value Initial value (`TRUE` or `FALSE`).
#'
#' @return A checkbox input control that can be added to a UI definition.
#' @export
checkboxInput2 <- function(inputId,
                           label,
                           value = FALSE,
                           width = NULL,
                           subgroups = character(0),
                           bind = TRUE,
                           validate = TRUE,
                           validate_fun = NULL,
                           fallback = NULL,
                           invalid_action = c("modal", "notify", "revert"),
                           notify_on_adjust = FALSE,
                           on_invalid = NULL,
                           message = NULL,
                           tooltip = NULL,
                           help = NULL) {
  widget <- shiny::checkboxInput(inputId = inputId, label = label, value = value, width = width)

  .finalize_widget_registration(
    tag = widget,
    inputId = inputId,
    type = "checkbox",
    label = label,
    value = isTRUE(value),
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = "change",
    fallback = fallback %||% isTRUE(value),
    invalid_action = match.arg(invalid_action),
    notify_on_adjust = notify_on_adjust,
    on_invalid = on_invalid,
    message = message,
    tooltip = tooltip,
    help = help
  )
}

#' Bindable Slider Input
#'
#' A drop-in replacement for [shiny::sliderInput()] that registers itself with the
#' BindableWidgets state and validation manager.
#'
#' @inheritParams numericInput2
#' @param min The minimum value (inclusive).
#' @param max The maximum value (inclusive).
#' @param value The initial value of the slider.
#' @param step Specifies the interval between each slider value.
#' @param round `TRUE` to round all values to the nearest integer.
#' @param ticks `FALSE` to hide tick marks, `TRUE` to show them.
#' @param animate `TRUE` to show a simple animation control.
#' @param sep Separator between thousands.
#' @param pre A prefix string to put in front of the value.
#' @param post A suffix string to put after the value.
#' @param timeFormat Only used if the slider values are Date or POSIXt objects.
#' @param timezone Only used if the slider values are POSIXt objects.
#' @param dragRange This option is used only if it is a slider of numbers with range.
#' @param ... Additional arguments reserved for forward compatibility.
#'
#' @return A slider control that can be added to a UI definition.
#' @export
sliderInput2 <- function(inputId,
                         label,
                         min,
                         max,
                         value,
                         step = NULL,
                         round = FALSE,
                         ticks = TRUE,
                         animate = FALSE,
                         width = NULL,
                         sep = ",",
                         pre = NULL,
                         post = NULL,
                         timeFormat = NULL,
                         timezone = NULL,
                         dragRange = TRUE,
                         subgroups = character(0),
                         bind = TRUE,
                         validate = TRUE,
                         validate_fun = NULL,
                         debounce_ms = NULL,
                         fallback = NULL,
                         invalid_action = c("modal", "notify", "revert", "clamp"),
                         notify_on_adjust = FALSE,
                         on_invalid = NULL,
                         message = NULL,
                         tooltip = NULL,
                         help = NULL,
                         ...) {
  widget <- shiny::sliderInput(
    inputId = inputId, label = label, min = min, max = max, value = value,
    step = step, round = round, ticks = ticks,
    animate = animate, width = width, sep = sep, pre = pre, post = post,
    timeFormat = timeFormat, timezone = timezone, dragRange = dragRange
  )

  .finalize_widget_registration(
    tag = widget,
    inputId = inputId,
    type = "slider",
    label = label,
    value = value,
    min = min,
    max = max,
    subgroups = subgroups,
    bind = bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = "change",
    debounce_ms = debounce_ms,
    finite = TRUE,
    allow_na = FALSE,
    fallback = fallback,
    invalid_action = match.arg(invalid_action),
    notify_on_adjust = notify_on_adjust,
    on_invalid = on_invalid,
    message = message,
    tooltip = tooltip,
    help = help
  )
}

#' Toggle the Enabled / Disabled State of UI Inputs
#'
#' Disables or enables a set of input widgets. Extremely useful for freezing
#' the user interface while a hardware protocol, long-running calculation, or task sequence is running.
#' Requires `shinyjs::useShinyjs()` in the UI definition.
#'
#' @param enabled Logical; if `TRUE`, enables the inputs; if `FALSE`, disables them.
#' @param ids Character vector of input IDs to toggle. If omitted or empty, all registered inputs are toggled.
#' @param include_unbound Logical; if `TRUE` (default) and `ids` is empty, also toggle widgets registered with `bind = FALSE`.
#'
#' @return Invisibly returns `ids`.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   # Freeze all settings while running
#'   setWidgetState(enabled = FALSE)
#'   # Later, re-enable
#'   setWidgetState(enabled = TRUE)
#' }
setWidgetState <- function(enabled = TRUE, ids = character(0), include_unbound = TRUE) {
  if (length(ids) == 0) {
    types <- get_registered_types(bound_only = !isTRUE(include_unbound))
    ids <- names(types)
  }

  if (requireNamespace("shinyjs", quietly = TRUE)) {
    for (id in ids) {
      if (isTRUE(enabled)) {
        shinyjs::enable(id)
      } else {
        shinyjs::disable(id)
      }
    }
  } else {
    warning("package 'shinyjs' is required to enable/disable widgets via setWidgetState()")
  }

  invisible(ids)
}
