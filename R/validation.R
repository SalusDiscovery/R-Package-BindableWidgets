#' Parse Inclusive or Exclusive Numeric Bound Specification
#'
#' Converts either a scalar numeric bound or a relational string bound
#' (e.g. \code{">0"}, \code{">=0"}, \code{"<80"}, \code{"<=80"}) into a
#' normalized bound record.
#'
#' @param bound Numeric scalar, \code{NULL}/\code{NA}, or character bound string.
#' @param default_inclusive Logical fallback inclusivity when \code{bound} is numeric.
#' @return \code{NULL} if unbounded, or \code{list(value = numeric(1), inclusive = logical(1))}.
#' @noRd
.parse_bound_spec <- function(bound, default_inclusive = TRUE, side = NULL) {
  if (is.null(bound) || length(bound) == 0) return(NULL)
  if (length(bound) != 1L) {
    stop("Bound specification must be a scalar numeric or string.", call. = FALSE)
  }
  if (is.character(bound)) {
    s <- trimws(bound)
    if (!nzchar(s)) return(NULL)
    inc <- isTRUE(default_inclusive)
    op <- NULL
    if (startsWith(s, ">=") || startsWith(s, "<=")) {
      inc <- TRUE
      op <- substring(s, 1L, 2L)
      s <- substring(s, 3L)
    } else if (startsWith(s, ">") || startsWith(s, "<")) {
      inc <- FALSE
      op <- substring(s, 1L, 1L)
      s <- substring(s, 2L)
    }
    if (!is.null(op) && !is.null(side)) {
      if (identical(side, "min") && startsWith(op, "<")) {
        stop("Invalid operator '", op, "' for lower bound `min` (use `>` or `>=` or plain number).", call. = FALSE)
      }
      if (identical(side, "max") && startsWith(op, ">")) {
        stop("Invalid operator '", op, "' for upper bound `max` (use `<` or `<=` or plain number).", call. = FALSE)
      }
    }
    val <- suppressWarnings(as.numeric(trimws(s)))
    if (is.na(val)) {
      stop("Could not parse numeric bound from '", bound, "'.", call. = FALSE)
    }
    return(list(value = val, inclusive = inc))
  }
  if (is.logical(bound) && is.na(bound)) return(NULL)
  val <- suppressWarnings(as.numeric(bound))
  if (length(val) != 1L || is.na(val)) return(NULL)
  list(value = val, inclusive = isTRUE(default_inclusive))
}

#' @noRd
.resolve_eps <- function(eps = NULL, step = NULL) {
  if (!is.null(eps) && length(eps) > 0 && !is.na(eps)) {
    val <- suppressWarnings(as.numeric(eps[1]))
    if (!is.finite(val) || val <= 0) {
      stop("`eps` must be a single finite number > 0.", call. = FALSE)
    }
    return(val)
  }
  if (!is.null(step) && length(step) > 0 && !is.logical(step) && !is.na(step)) {
    st <- suppressWarnings(as.numeric(step[1]))
    if (is.finite(st) && st > 0) return(st)
  }
  1e-6
}

#' Format Numeric Bound Symbol for User-Facing Messages
#' @noRd
.format_bound <- function(spec, side = c("min", "max")) {
  side <- match.arg(side)
  op <- if (side == "min") {
    if (isTRUE(spec$inclusive)) ">=" else ">"
  } else {
    if (isTRUE(spec$inclusive)) "<=" else "<"
  }
  paste0(op, " ", format(spec$value, trim = TRUE, scientific = FALSE))
}

#' Check Whether a Scalar Numeric Value Satisfies Min/Max Bounds
#' @noRd
.check_numeric_bounds <- function(num, min_spec = NULL, max_spec = NULL, label = "Input") {
  if (!is.null(min_spec) && is.finite(min_spec$value)) {
    bad_min <- if (isTRUE(min_spec$inclusive)) num < min_spec$value else num <= min_spec$value
    if (bad_min) {
      return(list(
        ok = FALSE,
        message = sprintf("%s must be %s (got %s).", label, .format_bound(min_spec, "min"), format(num, trim = TRUE))
      ))
    }
  }
  if (!is.null(max_spec) && is.finite(max_spec$value)) {
    bad_max <- if (isTRUE(max_spec$inclusive)) num > max_spec$value else num >= max_spec$value
    if (bad_max) {
      return(list(
        ok = FALSE,
        message = sprintf("%s must be %s (got %s).", label, .format_bound(max_spec, "max"), format(num, trim = TRUE))
      ))
    }
  }
  list(ok = TRUE, message = NULL)
}

#' Wrap an Adjusted Replacement Value Returned by a Validator
#'
#' Use inside a custom \code{validate_fun} when you want validation to
#' accept and write back a corrected value (such as trimmed text or a clamped number)
#' unambiguously across any widget type, including character inputs where a bare
#' string return is interpreted as a validation error message.
#'
#' @param value The replacement value to apply to the widget and bound settings.
#' @param message Optional informational message describing the adjustment.
#'
#' @return An object of class \code{"bw_adjusted"}.
#' @export
#'
#' @examples
#' trim_nonempty <- function(x) {
#'   cleaned <- trimws(x)
#'   if (!nzchar(cleaned)) return("Sample ID cannot be blank.")
#'   if (!identical(cleaned, x)) return(bw_adjusted(cleaned, "Trimmed whitespace."))
#'   TRUE
#' }
bw_adjusted <- function(value, message = NULL) {
  structure(
    list(value = value, message = message),
    class = "bw_adjusted"
  )
}

#' Clamp a Numeric Value to Closed or Open Bounds
#'
#' Clamps numeric values cleanly to inclusive or exclusive lower/upper bounds.
#' Supports both boolean inclusivity flags (\code{min_inclusive}, \code{max_inclusive})
#' and convenient string endpoint expressions such as \code{">0"} or \code{"<80"}.
#'
#' @param x Numeric input value (or vector).
#' @param min Lower bound: numeric scalar or relational string such as \code{">0"} or \code{">=0"}.
#' @param max Upper bound: numeric scalar or relational string such as \code{"<80"} or \code{"<=80"}.
#' @param min_inclusive Logical; whether numeric \code{min} is inclusive (default \code{TRUE}).
#' @param max_inclusive Logical; whether numeric \code{max} is inclusive (default \code{TRUE}).
#' @param eps Small positive step applied inward when clamping against an exclusive endpoint (default \code{1e-6}).
#'
#' @return Clamped numeric vector with non-finite entries preserved as \code{NA_real_}.
#' @export
#'
#' @examples
#' clamp_value(300, 0, 80)          # returns 80
#' clamp_value(-5, 0, 80)           # returns 0
#' clamp_value(0, ">0", 80)         # returns 1e-06 (strictly > 0)
#' clamp_value(0, 0, 80, min_inclusive = FALSE, eps = 0.01) # returns 0.01
clamp_value <- function(x,
                        min = -Inf,
                        max = Inf,
                        min_inclusive = TRUE,
                        max_inclusive = TRUE,
                        eps = NULL) {
  eps_val <- .resolve_eps(eps)
  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive, side = "min")
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive, side = "max")

  lo <- if (!is.null(min_spec)) min_spec$value else -Inf
  hi <- if (!is.null(max_spec)) max_spec$value else Inf
  if (lo > hi) {
    stop("clamp_value(): `min` cannot exceed `max`.", call. = FALSE)
  }
  lo_inc <- if (!is.null(min_spec)) min_spec$inclusive else TRUE
  hi_inc <- if (!is.null(max_spec)) max_spec$inclusive else TRUE

  if (length(x) == 0) return(numeric(0))
  out <- suppressWarnings(as.numeric(x))
  for (i in seq_along(out)) {
    val <- out[[i]]
    if (!is.finite(val)) {
      out[[i]] <- NA_real_
      next
    }
    if (is.finite(lo)) {
      if (!lo_inc && val <= lo) {
        val <- lo + eps_val
      } else if (lo_inc && val < lo) {
        val <- lo
      }
    }
    if (is.finite(hi)) {
      if (!hi_inc && val >= hi) {
        val <- hi - eps_val
      } else if (hi_inc && val > hi) {
        val <- hi
      }
    }
    out[[i]] <- val
  }
  out
}

#' Create a Clamping Validator Function for Numeric Widgets
#'
#' Factory helper returning a \code{validate_fun} closure suitable for
#' \code{\link{numericInput2}()}, \code{\link{sliderInput2}()}, or
#' \code{\link{bindableTableInput}()}. Out-of-range values are clamped and
#' applied back to the widget via \code{\link{bw_adjusted}()}. Passing
#' \code{validate_fun = "clamp"} directly on a widget constructs this closure
#' automatically from the widget's \code{min}, \code{max}, and \code{step}.
#'
#' @inheritParams clamp_value
#' @param message Optional custom adjustment notice string.
#'
#' @return A \code{function(x)} with class \code{"bw_clamping_fun"} suitable for \code{validate_fun}.
#' @export
#'
#' @examples
#' clamp_0_80 <- bw_clamp(0, 80)
#' clamp_0_80(300)  # bw_adjusted(80)
#' clamp_0_80(55)   # TRUE
bw_clamp <- function(min = -Inf,
                     max = Inf,
                     min_inclusive = TRUE,
                     max_inclusive = TRUE,
                     eps = NULL,
                     message = NULL) {
  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive, side = "min")
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive, side = "max")
  eff_eps <- .resolve_eps(eps)

  fn <- function(x) {
    num <- suppressWarnings(as.numeric(x))
    if (length(num) != 1L || !is.finite(num)) {
      return("Value must be a finite number.")
    }
    clamped <- clamp_value(
      num,
      min = if (!is.null(min_spec)) min_spec$value else -Inf,
      max = if (!is.null(max_spec)) max_spec$value else Inf,
      min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else TRUE,
      max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else TRUE,
      eps = eff_eps
    )
    if (!isTRUE(all.equal(clamped, num, tolerance = 0))) {
      msg <- message %||% sprintf("Adjusted %s to allowed bound %s.", format(num, trim = TRUE), format(clamped, trim = TRUE))
      return(bw_adjusted(clamped, message = msg))
    }
    TRUE
  }
  structure(
    fn,
    class = c("bw_clamping_fun", "function"),
    bw_clamp_spec = list(
      min = min_spec,
      max = max_spec,
      eps_explicit = !is.null(eps),
      eps = eff_eps,
      message = message
    )
  )
}

#' Create a Strict Range Validator Function (Supports Open/Closed Bounds)
#'
#' Factory helper returning a strict \code{validate_fun} closure that accepts
#' values inside the interval (inclusive or exclusive) and rejects everything else
#' with a descriptive message.
#'
#' @inheritParams clamp_value
#' @param allow_na Logical; whether \code{NA} / empty numeric entries are permitted (default \code{FALSE}).
#' @param message Optional custom error message when rejected.
#'
#' @return A \code{function(x)} suitable for \code{validate_fun}.
#' @export
#'
#' @examples
#' strictly_pos <- bw_range(">0", 80)
#' strictly_pos(0)   # error message string
#' strictly_pos(10)  # TRUE
bw_range <- function(min = -Inf,
                     max = Inf,
                     min_inclusive = TRUE,
                     max_inclusive = TRUE,
                     allow_na = FALSE,
                     message = NULL) {
  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive)
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive)

  function(x) {
    if (is.null(x) || length(x) == 0 || (length(x) == 1L && is.na(x))) {
      if (isTRUE(allow_na)) return(TRUE)
      return(message %||% "Value cannot be empty.")
    }
    num <- suppressWarnings(as.numeric(x))
    if (length(num) != 1L || !is.finite(num)) {
      return(message %||% "Value must be a finite number.")
    }
    chk <- .check_numeric_bounds(num, min_spec = min_spec, max_spec = max_spec, label = "Value")
    if (!isTRUE(chk$ok)) {
      return(message %||% chk$message)
    }
    TRUE
  }
}

#' @noRd
.validate_debounce_ms <- function(debounce_ms) {
  if (is.null(debounce_ms) || length(debounce_ms) == 0) return(NULL)
  if (is.logical(debounce_ms) || length(debounce_ms) != 1L) {
    stop("`debounce_ms` must be NULL or a single non-negative finite number.", call. = FALSE)
  }
  val <- suppressWarnings(as.numeric(debounce_ms))
  if (!is.finite(val) || val < 0) {
    stop("`debounce_ms` must be a finite number >= 0 (milliseconds).", call. = FALSE)
  }
  as.numeric(val)
}

#' Construct a Declarative Validation Rule for Bindable Widgets
#'
#' Encapsulates built-in type/range/pattern/choice rules, a custom \code{validate_fun},
#' recovery fallback, commit trigger (\code{updateOn}), and invalid-input UI behavior.
#'
#' @param min Optional numeric lower bound or string bound (e.g. \code{">0"}).
#' @param max Optional numeric upper bound or string bound (e.g. \code{"<80"}).
#' @param min_inclusive Logical; whether numeric \code{min} is inclusive (default \code{TRUE}).
#' @param max_inclusive Logical; whether numeric \code{max} is inclusive (default \code{TRUE}).
#' @param finite Logical; require finite numeric values for numeric/slider widgets (default \code{TRUE}).
#' @param allow_na Logical; allow \code{NA} / empty numeric values (default \code{FALSE}).
#' @param allow_empty Logical or \code{NULL}; for text/select inputs, set \code{FALSE} to disallow blank values.
#' @param pattern Optional regular expression string required for non-empty text values.
#' @param choices Optional character vector of allowed values (e.g. for static select validation).
#' @param columns Optional named list of per-column validation specs (used by
#'   \code{\link{bindableTableInput}()}).
#' @param validate_fun Optional validation specification: \code{NULL} (declarative checks only),
#'   \code{"clamp"} (auto-clamp numeric bounds or table columns using \code{eps}), or a custom
#'   R validator \code{function(x)} returning \code{TRUE}, \code{FALSE} or an error string,
#'   \code{\link{bw_adjusted}()}, or (for numeric widgets) a finite replacement number. Helpers
#'   \code{\link{bw_clamp}()} and \code{\link{bw_range}()} are provided for convenience.
#' @param message Optional override error message displayed on failure.
#' @param fallback Default recovery value used when no valid previous value has been cached (e.g. \code{0}).
#' @param invalid_action Recovery behavior on invalid input: \code{"modal"} (popup + revert to cached
#'   previous valid or fallback), \code{"notify"} (toast + revert), \code{"revert"} (silent revert),
#'   \code{"clamp"} (clamp numeric bounds), or \code{"none"} (opt out).
#' @param eps Optional positive tolerance (\code{> 0}) used when clamping open bounds (e.g. \code{">0"}).
#' @param notify_on_correction Logical; if \code{TRUE}, show a notification when \code{validate_fun} adjusts
#'   a value to a replacement value (default \code{FALSE}).
#' @param on_invalid Optional callback \code{function(info)} invoked on rejection, where \code{info} is a list
#'   with \code{id}, \code{label}, \code{raw_value}, \code{reset_value}, \code{message}, and \code{source}.
#' @param updateOn Commit trigger for supported inputs: \code{"blur"} (Enter, Tab, or click-away; default for widgets) or \code{"change"}.
#' @param debounce_ms Optional custom debounce delay in milliseconds for text, numeric, and slider inputs.
#'   When supplied for text/numeric inputs, BindableWidgets bypasses Shiny's internal 250 ms timer and
#'   validates before committing after \code{debounce_ms} ms of inactivity (e.g., \code{800}, or \code{0}
#'   for immediate).
#' @param label Optional human-readable field label used in modals and diagnostic messages.
#'
#' @return An object of class \code{"bw_rule"}.
#' @export
bw_rule <- function(min = NULL,
                    max = NULL,
                    min_inclusive = TRUE,
                    max_inclusive = TRUE,
                    finite = TRUE,
                    allow_na = FALSE,
                    allow_empty = NULL,
                    pattern = NULL,
                    choices = NULL,
                    columns = NULL,
                    validate_fun = NULL,
                    message = NULL,
                    fallback = NULL,
                    invalid_action = NULL,
                    eps = NULL,
                    notify_on_correction = FALSE,
                    on_invalid = NULL,
                    updateOn = NULL,
                    debounce_ms = NULL,
                    label = NULL) {
  debounce_ms <- .validate_debounce_ms(debounce_ms)
  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive, side = "min")
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive, side = "max")
  resolved_eps <- if (!is.null(eps)) .resolve_eps(eps) else NULL

  is_clamp_shorthand <- is.character(validate_fun) && length(validate_fun) == 1L &&
    identical(tolower(trimws(validate_fun)), "clamp")
  if (is_clamp_shorthand) {
    if (!is.null(columns)) {
      validate_fun <- NULL
      if (is.null(invalid_action)) invalid_action <- "clamp"
    } else {
      validate_fun <- bw_clamp(
        min = if (!is.null(min_spec)) min_spec$value else -Inf,
        max = if (!is.null(max_spec)) max_spec$value else Inf,
        min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else isTRUE(min_inclusive),
        max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else isTRUE(max_inclusive),
        eps = resolved_eps
      )
      if (is.null(invalid_action)) invalid_action <- "clamp"
    }
  } else if (inherits(validate_fun, "bw_clamping_fun")) {
    if (is.null(invalid_action)) invalid_action <- "clamp"
  } else if (!is.null(validate_fun) && !is.function(validate_fun)) {
    stop('`validate_fun` must be a function, "clamp", or NULL.', call. = FALSE)
  }

  if (!is.null(on_invalid) && !is.function(on_invalid)) {
    stop("`on_invalid` must be a function or NULL.", call. = FALSE)
  }
  if (!is.null(invalid_action)) {
    invalid_action <- match.arg(invalid_action[1], c("modal", "notify", "revert", "clamp", "none", "ignore"))
  }

  structure(
    list(
      min = if (!is.null(min_spec)) min_spec$value else NULL,
      max = if (!is.null(max_spec)) max_spec$value else NULL,
      min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else isTRUE(min_inclusive),
      max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else isTRUE(max_inclusive),
      finite = isTRUE(finite),
      allow_na = isTRUE(allow_na),
      allow_empty = allow_empty,
      pattern = pattern,
      choices = choices,
      columns = columns,
      validate_fun = validate_fun,
      message = message,
      fallback = fallback,
      invalid_action = invalid_action,
      eps = resolved_eps,
      notify_on_correction = isTRUE(notify_on_correction),
      on_invalid = on_invalid,
      updateOn = updateOn,
      debounce_ms = debounce_ms,
      label = label
    ),
    class = "bw_rule"
  )
}

#' @noRd
.coerce_by_type <- function(raw_val, type) {
  switch(
    type,
    "numeric"         = suppressWarnings(as.numeric(raw_val)),
    "slider"          = suppressWarnings(as.numeric(raw_val)),
    "checkbox"        = suppressWarnings(as.logical(raw_val)),
    "text"            = if (is.null(raw_val) || length(raw_val) == 0) "" else as.character(raw_val),
    "select"          = if (is.null(raw_val) || length(raw_val) == 0) character(0) else as.character(raw_val),
    "select-multiple" = if (is.null(raw_val) || length(raw_val) == 0) character(0) else as.character(raw_val),
    "table"           = coerce_bindable_table_payload(raw_val),
    "bindable_table"  = coerce_bindable_table_payload(raw_val),
    raw_val
  )
}

#' @noRd
.normalize_custom_validation <- function(res, current_val, type, default_msg = NULL) {
  if (inherits(res, "bw_adjusted")) {
    return(list(ok = TRUE, adjusted = TRUE, value = res$value, message = res$message))
  }
  if (is.list(res) && !is.null(res$ok)) {
    return(list(
      ok = isTRUE(res$ok),
      adjusted = isTRUE(res$adjusted),
      value = if (!is.null(res$value)) res$value else current_val,
      message = res$message %||% if (!isTRUE(res$ok)) default_msg else NULL
    ))
  }
  if (is.logical(res) && length(res) == 1L && !is.na(res)) {
    if (isTRUE(res)) {
      return(list(ok = TRUE, adjusted = FALSE, value = current_val, message = NULL))
    }
    return(list(ok = FALSE, adjusted = FALSE, value = current_val, message = default_msg %||% "Validation failed."))
  }
  if (is.character(res) && length(res) >= 1L) {
    msg <- paste(res[!is.na(res)], collapse = " ")
    return(list(ok = FALSE, adjusted = FALSE, value = current_val, message = if (nzchar(msg)) msg else (default_msg %||% "Validation failed.")))
  }
  if (type %in% c("numeric", "slider") && is.numeric(res) && length(res) == 1L && is.finite(res)) {
    new_num <- as.numeric(res)
    changed <- !(length(current_val) == 1L && is.finite(current_val) && isTRUE(all.equal(new_num, as.numeric(current_val), tolerance = 0)))
    return(list(ok = TRUE, adjusted = changed, value = new_num, message = NULL))
  }
  list(ok = FALSE, adjusted = FALSE, value = current_val, message = default_msg %||% "Validation returned an unsupported result.")
}

#' Validate and Optionally Clamp/Clean a Single Cell of a bindableTableInput Column
#' @noRd
.validate_table_cell <- function(col_def,
                                 cell_val,
                                 row_idx = NULL,
                                 col_id = NULL,
                                 table_action = "modal",
                                 table_eps = NULL) {
  col_label <- col_def$name %||% col_id %||% "Column"
  cell_prefix <- if (!is.null(row_idx)) sprintf("Row %d '%s'", as.integer(row_idx), col_label) else sprintf("'%s'", col_label)
  col_type <- if (is.logical(col_def$type) || identical(col_def$type, "logical")) "logical"
  else if (is.numeric(col_def$type) || identical(col_def$type, "numeric")) "numeric"
  else if (identical(col_def$type, "select")) "select"
  else "character"

  col_action <- col_def$invalid_action %||% table_action %||% "modal"
  col_clamping <- identical(col_action, "clamp") ||
    (is.character(col_def$validate_fun) && length(col_def$validate_fun) == 1L &&
       identical(tolower(trimws(col_def$validate_fun)), "clamp")) ||
    inherits(col_def$validate_fun, "bw_clamping_fun")

  decl_adj <- FALSE
  decl_msg <- NULL
  coerced <- cell_val

  if (identical(col_type, "numeric")) {
    num_cell <- suppressWarnings(as.numeric(cell_val))
    if (is.logical(cell_val) || (is.character(cell_val) && length(cell_val) == 1L && nzchar(trimws(cell_val)) && is.na(num_cell))) {
      return(list(ok = FALSE, adjusted = FALSE, value = cell_val, raw_value = cell_val,
                  message = col_def$message %||% sprintf("%s must be a finite number.", cell_prefix)))
    }
    if (is.null(cell_val) || length(num_cell) != 1L || is.na(num_cell)) {
      if (!isTRUE(col_def$allow_na)) {
        return(list(ok = FALSE, adjusted = FALSE, value = NA_real_, raw_value = cell_val,
                    message = col_def$message %||% sprintf("%s cannot be empty.", cell_prefix)))
      }
      coerced <- NA_real_
    } else if (!is.finite(num_cell)) {
      return(list(ok = FALSE, adjusted = FALSE, value = num_cell, raw_value = cell_val,
                  message = col_def$message %||% sprintf("%s must be finite.", cell_prefix)))
    } else {
      cmin <- .parse_bound_spec(col_def$min, default_inclusive = col_def$min_inclusive %||% TRUE, side = "min")
      cmax <- .parse_bound_spec(col_def$max, default_inclusive = col_def$max_inclusive %||% TRUE, side = "max")
      chk_cell <- .check_numeric_bounds(num_cell, min_spec = cmin, max_spec = cmax, label = cell_prefix)
      if (!isTRUE(chk_cell$ok)) {
        if (col_clamping) {
          ceps <- .resolve_eps(col_def$eps %||% table_eps, col_def$step)
          clamped <- clamp_value(
            num_cell,
            min = if (!is.null(cmin)) cmin$value else -Inf,
            max = if (!is.null(cmax)) cmax$value else Inf,
            min_inclusive = if (!is.null(cmin)) cmin$inclusive else TRUE,
            max_inclusive = if (!is.null(cmax)) cmax$inclusive else TRUE,
            eps = ceps
          )
          coerced <- clamped
          decl_adj <- !isTRUE(all.equal(clamped, num_cell, tolerance = 0))
          decl_msg <- col_def$message %||% sprintf("%s adjusted from %s to %s.", cell_prefix, format(num_cell, trim = TRUE), format(clamped, trim = TRUE))
        } else {
          return(list(ok = FALSE, adjusted = FALSE, value = num_cell, raw_value = cell_val,
                      message = col_def$message %||% chk_cell$message))
        }
      } else {
        coerced <- num_cell
      }
    }
  } else if (identical(col_type, "select")) {
    s_cell <- if (is.null(cell_val) || length(cell_val) == 0 || is.na(cell_val)) "" else as.character(cell_val[1])
    if (isFALSE(col_def$allow_empty) && !nzchar(trimws(s_cell))) {
      return(list(ok = FALSE, adjusted = FALSE, value = s_cell, raw_value = cell_val,
                  message = col_def$message %||% sprintf("%s requires a selection.", cell_prefix)))
    }
    if (!is.null(col_def$choices) && nzchar(s_cell)) {
      allowed <- as.character(unlist(col_def$choices, use.names = FALSE))
      if (!(s_cell %in% allowed)) {
        return(list(ok = FALSE, adjusted = FALSE, value = s_cell, raw_value = cell_val,
                    message = col_def$message %||% sprintf("%s must be one of: %s.", cell_prefix, paste(allowed, collapse = ", "))))
      }
    }
    coerced <- s_cell
  } else if (identical(col_type, "logical")) {
    if (is.character(cell_val) && length(cell_val) == 1L) {
      coerced <- tolower(trimws(cell_val)) %in% c("true", "1", "yes")
    } else {
      coerced <- isTRUE(cell_val)
    }
  } else {
    s_cell <- if (is.null(cell_val) || length(cell_val) == 0 || is.na(cell_val)) "" else as.character(cell_val[1])
    if (isFALSE(col_def$allow_empty) && !nzchar(trimws(s_cell))) {
      return(list(ok = FALSE, adjusted = FALSE, value = s_cell, raw_value = cell_val,
                  message = col_def$message %||% sprintf("%s cannot be empty.", cell_prefix)))
    }
    if (!is.null(col_def$pattern) && nzchar(s_cell) && !grepl(col_def$pattern, s_cell, perl = TRUE)) {
      return(list(ok = FALSE, adjusted = FALSE, value = s_cell, raw_value = cell_val,
                  message = col_def$message %||% sprintf("%s does not match required pattern.", cell_prefix)))
    }
    coerced <- s_cell
  }

  # Execute custom per-column validate_fun(cell_value) when supplied (and not already clamped by bw_clamping_fun)
  if (is.function(col_def$validate_fun) && !inherits(col_def$validate_fun, "bw_clamping_fun")) {
    mapped_type <- switch(col_type, "numeric" = "numeric", "logical" = "checkbox", "select" = "select", "text")
    custom_res <- tryCatch(
      col_def$validate_fun(coerced),
      error = function(e) paste("Validation error:", e$message)
    )
    norm <- .normalize_custom_validation(custom_res, coerced, type = mapped_type, default_msg = col_def$message)
    if (!isTRUE(norm$ok)) {
      err_msg <- norm$message %||% "Validation failed."
      if (!startsWith(err_msg, cell_prefix)) {
        err_msg <- sprintf("%s: %s", cell_prefix, err_msg)
      }
      return(list(ok = FALSE, adjusted = FALSE, value = coerced, raw_value = cell_val, message = err_msg))
    }
    return(list(
      ok = TRUE,
      adjusted = isTRUE(norm$adjusted) || decl_adj,
      value = norm$value,
      raw_value = cell_val,
      message = norm$message %||% decl_msg
    ))
  }

  list(ok = TRUE, adjusted = decl_adj, value = coerced, raw_value = cell_val, message = decl_msg)
}

#' Validate a Single Input Value Against a Registered Widget or Rule
#'
#' Validates a value using either a registered \code{inputId} or an explicit
#' \code{\link{bw_rule}} object.
#'
#' @param target Either an \code{inputId} character string or a \code{\link{bw_rule}} object.
#' @param value The candidate value to validate.
#' @param meta Optional metadata list (\code{label}, \code{default}, etc.).
#' @param type Optional widget type override (e.g. \code{"numeric"}, \code{"text"}).
#'
#' @return A list with fields:
#'   \itemize{
#'     \item \code{ok}: Logical indicating whether the input is valid (or adjusted to a valid replacement).
#'     \item \code{adjusted}: Logical indicating whether a replacement value was produced.
#'     \item \code{value}: Coerced or adjusted value.
#'     \item \code{raw_value}: Original input value.
#'     \item \code{message}: Error or adjustment description, or \code{NULL}.
#'   }
#' @export
#'
#' @examples
#' rule <- bw_rule(min = 0, max = 80, label = "Well Temp")
#' validate_value(rule, 73)$ok    # TRUE
#' validate_value(rule, 700)$ok   # FALSE
validate_value <- function(target, value, meta = NULL, type = NULL) {
  if (is.character(target) && length(target) == 1L) {
    id <- target
    rule <- get_registered_rules()[[id]]
    meta <- meta %||% get_registered_meta()[[id]]
    type <- type %||% get_registered_types()[[id]] %||% "numeric"
    if (is.null(rule)) {
      # Unvalidated or ruleless registered widget passes after type coercion
      return(list(ok = TRUE, adjusted = FALSE, value = .coerce_by_type(value, type), raw_value = value, message = NULL))
    }
  } else if (inherits(target, "bw_rule")) {
    rule <- target
    type <- type %||% "numeric"
  } else {
    stop("`target` must be a registered inputId string or a bw_rule() object.", call. = FALSE)
  }

  label <- rule$label %||% meta$label %||% "Input"
  val <- .coerce_by_type(value, type)

  if (identical(rule$invalid_action, "none") || identical(rule$invalid_action, "ignore")) {
    return(list(ok = TRUE, adjusted = FALSE, value = val, raw_value = value, message = NULL))
  }

  is_clamping <- identical(rule$invalid_action, "clamp") || inherits(rule$validate_fun, "bw_clamping_fun")

  if (identical(type, "slider") && !is.null(rule$choices)) {
    if (!is.numeric(rule$choices)) {
      str_val <- if (is.null(value) || length(value) != 1L || is.na(value)) "" else as.character(value)
      allowed <- as.character(rule$choices)
      if (!(str_val %in% allowed)) {
        return(list(
          ok = FALSE, adjusted = FALSE, value = str_val, raw_value = value,
          message = rule$message %||% sprintf("%s must be one of: %s.", label, paste(allowed, collapse = ", "))
        ))
      }
      val <- str_val
    }
  }

  if (type %in% c("numeric", "slider") && !(identical(type, "slider") && !is.null(rule$choices) && !is.numeric(rule$choices))) {
    if (is.logical(value) || (is.character(value) && length(value) == 1L && nzchar(trimws(value)) && is.na(val))) {
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = rule$message %||% sprintf("%s must be a valid finite number.", label)
      ))
    }
    if (is.null(value) || length(val) != 1L || is.na(val)) {
      if (isTRUE(rule$allow_na)) {
        return(list(ok = TRUE, adjusted = FALSE, value = NA_real_, raw_value = value, message = NULL))
      }
      return(list(
        ok = FALSE, adjusted = FALSE, value = NA_real_, raw_value = value,
        message = rule$message %||% sprintf("%s cannot be empty or NA.", label)
      ))
    }
    if (isTRUE(rule$finite) && !is.finite(val)) {
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = rule$message %||% sprintf("%s must be a finite number.", label)
      ))
    }

    min_spec <- if (!is.null(rule$min)) list(value = rule$min, inclusive = isTRUE(rule$min_inclusive)) else NULL
    max_spec <- if (!is.null(rule$max)) list(value = rule$max, inclusive = isTRUE(rule$max_inclusive)) else NULL
    chk <- .check_numeric_bounds(val, min_spec = min_spec, max_spec = max_spec, label = label)
    if (!isTRUE(chk$ok)) {
      if (is_clamping) {
        if (inherits(rule$validate_fun, "bw_clamping_fun")) {
          custom_res <- tryCatch(rule$validate_fun(val), error = function(e) paste("Validation error:", e$message))
          norm <- .normalize_custom_validation(custom_res, val, type = type, default_msg = rule$message)
          if (isTRUE(norm$ok)) {
            return(list(ok = TRUE, adjusted = isTRUE(norm$adjusted), value = norm$value, raw_value = value, message = norm$message))
          }
          return(list(ok = FALSE, adjusted = FALSE, value = val, raw_value = value, message = norm$message))
        }
        clamped <- clamp_value(
          val,
          min = rule$min %||% -Inf,
          max = rule$max %||% Inf,
          min_inclusive = isTRUE(rule$min_inclusive),
          max_inclusive = isTRUE(rule$max_inclusive),
          eps = rule$eps %||% 1e-6
        )
        return(list(
          ok = TRUE, adjusted = TRUE, value = clamped, raw_value = value,
          message = sprintf("%s adjusted from %s to %s.", label, format(val, trim = TRUE), format(clamped, trim = TRUE))
        ))
      }
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = rule$message %||% chk$message
      ))
    }

    if (identical(type, "slider") && !is.null(rule$choices) && is.numeric(rule$choices)) {
      allowed_nums <- as.numeric(rule$choices)
      if (!any(abs(allowed_nums - val) <= 1e-9)) {
        if (is_clamping) {
          snapped <- allowed_nums[which.min(abs(allowed_nums - val))]
          return(list(
            ok = TRUE, adjusted = TRUE, value = snapped, raw_value = value,
            message = sprintf("%s snapped from %s to nearest stop %s.", label, format(val, trim = TRUE), format(snapped, trim = TRUE))
          ))
        }
        return(list(
          ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
          message = rule$message %||% sprintf("%s must match one of the allowed slider stops (%s).",
                                              label, paste(format(allowed_nums, trim = TRUE), collapse = ", "))
        ))
      }
    }
  } else if (type %in% c("table", "bindable_table")) {
    dt <- val
    if (!is.null(rule$columns) && nrow(dt) > 0) {
      dt_adj <- FALSE
      last_adj_msg <- NULL
      for (col_id in names(rule$columns)) {
        if (!(col_id %in% names(dt))) next
        col_def <- rule$columns[[col_id]]
        for (r_idx in seq_len(nrow(dt))) {
          cell_res <- .validate_table_cell(
            col_def = col_def,
            cell_val = dt[[col_id]][[r_idx]],
            row_idx = r_idx,
            col_id = col_id,
            table_action = rule$invalid_action %||% "modal",
            table_eps = rule$eps
          )
          if (!isTRUE(cell_res$ok)) {
            return(list(ok = FALSE, adjusted = FALSE, value = dt, raw_value = value, message = cell_res$message))
          }
          if (isTRUE(cell_res$adjusted)) {
            dt[[col_id]][[r_idx]] <- cell_res$value
            dt_adj <- TRUE
            if (!is.null(cell_res$message)) last_adj_msg <- cell_res$message
          }
        }
      }
      val <- dt
      if (dt_adj && !is.function(rule$validate_fun)) {
        return(list(
          ok = TRUE,
          adjusted = TRUE,
          value = dt,
          raw_value = value,
          message = last_adj_msg %||% sprintf("%s cell value(s) adjusted.", label)
        ))
      }
    }
  } else if (identical(type, "text")) {
    if (is.null(value) || length(val) != 1L || is.na(val)) {
      if (!isTRUE(rule$allow_na)) {
        return(list(
          ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
          message = rule$message %||% sprintf("%s cannot be missing.", label)
        ))
      }
    } else {
      if (isFALSE(rule$allow_empty) && !nzchar(trimws(val))) {
        return(list(
          ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
          message = rule$message %||% sprintf("%s cannot be empty.", label)
        ))
      }
      if (!is.null(rule$pattern) && nzchar(val) && !grepl(rule$pattern, val, perl = TRUE)) {
        return(list(
          ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
          message = rule$message %||% sprintf("%s does not match the required pattern.", label)
        ))
      }
    }
  } else if (type %in% c("select", "select-multiple")) {
    if (isFALSE(rule$allow_empty) && (length(val) == 0L || all(!nzchar(trimws(val))))) {
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = rule$message %||% sprintf("%s requires a selection.", label)
      ))
    }
    if (!is.null(rule$choices) && length(val) > 0L) {
      allowed <- as.character(unlist(rule$choices, use.names = FALSE))
      bad <- setdiff(val, allowed)
      if (length(bad) > 0L) {
        return(list(
          ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
          message = rule$message %||% sprintf("%s contains invalid selection: %s.", label, paste(bad, collapse = ", "))
        ))
      }
    }
  } else if (identical(type, "checkbox")) {
    if (length(val) != 1L || is.na(val)) {
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = rule$message %||% sprintf("%s must be TRUE or FALSE.", label)
      ))
    }
  }

  if (is.function(rule$validate_fun)) {
    custom_res <- tryCatch(
      rule$validate_fun(val),
      error = function(e) paste("Validation error:", e$message)
    )
    norm <- .normalize_custom_validation(custom_res, val, type = type, default_msg = rule$message)
    if (!isTRUE(norm$ok)) {
      return(list(
        ok = FALSE, adjusted = FALSE, value = val, raw_value = value,
        message = norm$message
      ))
    }
    return(list(
      ok = TRUE, adjusted = isTRUE(norm$adjusted), value = norm$value, raw_value = value, message = norm$message
    ))
  }

  list(ok = TRUE, adjusted = FALSE, value = val, raw_value = value, message = NULL)
}

#' Batch-Validate a Named List of Settings Against Registered Rules
#'
#' Validates multiple fields at once (such as \code{params} prior to running an
#' instrument protocol) using registered or supplied \code{\link{bw_rule}} specs.
#'
#' @param values A named list (or \code{reactivevalues}) of parameter values.
#' @param ids Optional character vector of input IDs to validate. Defaults to all IDs
#'   that have validation enabled and registered rules.
#' @param input_rules Optional named list of \code{\link{bw_rule}} overrides.
#' @param input_types Optional named list of input types.
#' @param input_meta Optional named list of widget metadata.
#'
#' @return A list with \code{ok} (logical), \code{errors} (named character vector),
#'   \code{values} (coerced/adjusted values), and \code{results} (per-ID lists).
#' @export
validate_settings <- function(values,
                              ids = NULL,
                              input_rules = NULL,
                              input_types = NULL,
                              input_meta = NULL) {
  vals_list <- if (inherits(values, "reactivevalues")) rvsToList(values) else as.list(values)
  rules <- get_registered_rules(input_rules)
  types <- get_registered_types(input_types)
  meta <- get_registered_meta(input_meta)
  validators <- get_registered_validators()

  if (is.null(ids)) {
    ids <- names(rules)
    if (length(validators) > 0) {
      ids <- ids[vapply(ids, function(id) isTRUE(validators[[id]] %||% TRUE), logical(1))]
    }
  }

  errors <- character(0)
  out_values <- list()
  results <- list()

  for (id in ids) {
    rule <- rules[[id]]
    m <- meta[[id]]
    t <- types[[id]] %||% "numeric"
    if (is.null(rule)) {
      out_values[[id]] <- vals_list[[id]]
      next
    }
    res <- validate_value(rule, vals_list[[id]], meta = m, type = t)
    results[[id]] <- res
    out_values[[id]] <- res$value
    if (!isTRUE(res$ok)) {
      errors[[id]] <- res$message %||% sprintf("Invalid value for %s.", m$label %||% id)
    }
  }

  list(
    ok = length(errors) == 0L,
    errors = errors,
    values = out_values,
    results = results
  )
}

#' @noRd
.bindable_inputs_dep <- function() {
  www_dir <- system.file("www", package = "BindableWidgets")
  if (!nzchar(www_dir)) {
    www_dir <- file.path(getwd(), "inst", "www")
  }
  ver <- tryCatch(as.character(utils::packageVersion("BindableWidgets")), error = function(e) "0.2.0")
  htmltools::htmlDependency(
    name = "bindable-inputs-validation",
    version = ver,
    src = c(file = www_dir),
    script = "bindable_inputs.js"
  )
}

#' @noRd
.inspect_shiny_widget <- function(tag) {
  info <- list(id = NULL, type = NULL, label = NULL, min = NULL, max = NULL, value = NULL, choices = NULL)

  walk_tag <- function(node) {
    if (inherits(node, "shiny.tag")) {
      name <- tolower(node$name %||% "")
      attribs <- node$attribs %||% list()
      cls <- paste(attribs$class %||% "", collapse = " ")

      if (identical(name, "label") && is.null(info$label)) {
        lbl <- paste(unlist(node$children), collapse = "")
        if (nzchar(trimws(lbl))) info$label <<- trimws(lbl)
      }

      if (identical(name, "input") && !is.null(attribs$id) && is.null(info$id)) {
        in_type <- tolower(attribs$type %||% "text")
        info$id <<- attribs$id
        if (grepl("js-range-slider", cls, fixed = TRUE)) {
          info$type <<- "slider"
          info$min <<- suppressWarnings(as.numeric(attribs$`data-min`))
          info$max <<- suppressWarnings(as.numeric(attribs$`data-max`))
          info$value <<- suppressWarnings(as.numeric(attribs$`data-from`))
        } else if (identical(in_type, "number")) {
          info$type <<- "numeric"
          if (!is.null(attribs$min)) info$min <<- suppressWarnings(as.numeric(attribs$min))
          if (!is.null(attribs$max)) info$max <<- suppressWarnings(as.numeric(attribs$max))
          if (!is.null(attribs$value)) info$value <<- suppressWarnings(as.numeric(attribs$value))
        } else if (identical(in_type, "checkbox")) {
          info$type <<- "checkbox"
          info$value <<- !is.null(attribs$checked)
        } else {
          info$type <<- "text"
          info$value <<- attribs$value %||% ""
        }
      } else if (identical(name, "textarea") && !is.null(attribs$id) && is.null(info$id)) {
        info$id <<- attribs$id
        info$type <<- "text"
        info$value <<- paste(unlist(node$children), collapse = "")
      } else if (identical(name, "select") && !is.null(attribs$id) && is.null(info$id)) {
        info$id <<- attribs$id
        is_mult <- !is.null(attribs$multiple)
        info$type <<- if (is_mult) "select-multiple" else "select"
        opts <- Filter(function(ch) inherits(ch, "shiny.tag") && identical(tolower(ch$name %||% ""), "option"), node$children)
        if (length(opts) > 0) {
          opt_vals <- vapply(opts, function(o) as.character(o$attribs$value %||% ""), character(1))
          sel_idx <- vapply(opts, function(o) !is.null(o$attribs$selected), logical(1))
          info$choices <<- opt_vals
          info$value <<- if (any(sel_idx)) opt_vals[sel_idx] else opt_vals[1]
        }
      }

      for (ch in node$children) walk_tag(ch)
    } else if (is.list(node)) {
      for (ch in node) walk_tag(ch)
    }
  }

  walk_tag(tag)
  info
}

#' @noRd
.apply_input_attributes <- function(tag,
                                    target_id,
                                    type,
                                    update_on = "change",
                                    debounce_ms = NULL,
                                    rule = NULL,
                                    validate = TRUE,
                                    fallback = NULL,
                                    label = NULL,
                                    invalid_action = "modal",
                                    tooltip = NULL,
                                    help = NULL,
                                    values_str = NULL,
                                    values_json = NULL,
                                    table_trigger = NULL,
                                    table_debounce_ms = NULL) {
  has_client_checks <- isTRUE(validate) && !is.null(rule) && !(identical(rule$invalid_action, "none") || identical(rule$invalid_action, "ignore")) && (
    type %in% c("numeric", "slider") ||
    (identical(type, "text") && (isFALSE(rule$allow_empty) || !is.null(rule$pattern)))
  )
  uses_custom_debounce <- !is.null(debounce_ms) && (type %in% c("numeric", "text", "slider"))
  has_discrete_slider <- identical(type, "slider") && !is.null(values_json)
  needs_js_dep <- has_client_checks || uses_custom_debounce || has_discrete_slider || (type %in% c("table", "bindable_table"))

  mutate_node <- function(node) {
    if (inherits(node, "shiny.tag")) {
      name <- tolower(node$name %||% "")
      attribs <- node$attribs %||% list()
      is_target <- (name %in% c("input", "textarea", "select")) && identical(attribs$id, target_id)

      if (identical(name, "label") && identical(attribs$`for`, target_id) && !is.null(tooltip) && nzchar(tooltip)) {
        tip_badge <- htmltools::tags$span(
          `data-toggle` = "tooltip",
          title = tooltip,
          style = "margin-left: 5px; color: #64748b; cursor: help; font-weight: normal;",
          htmltools::HTML("&#9432;")
        )
        node$children <- c(node$children, list(" ", tip_badge))
      }

      if (is_target) {
        if (!is.null(tooltip) && nzchar(tooltip)) {
          node$attribs[["title"]] <- tooltip
        }
        if (has_discrete_slider) {
          node$attribs[["data-values"]] <- values_str
          node$attribs[["data-bw-values"]] <- values_json
        }
        if (name %in% c("input", "textarea") && !(tolower(attribs$type %||% "") %in% c("checkbox", "radio"))) {
          if (uses_custom_debounce && !identical(type, "slider")) {
            # Suppress Shiny's internal 250 ms keyup/input Debouncer; bindable_inputs.js runs the timer
            node$attribs[["data-update-on"]] <- "blur"
            node$attribs[["data-bw-trigger"]] <- "debounced"
            node$attribs[["data-bw-debounce-ms"]] <- format(debounce_ms, trim = TRUE, scientific = FALSE)
          } else {
            node$attribs[["data-update-on"]] <- update_on
            if (uses_custom_debounce) {
              node$attribs[["data-bw-debounce-ms"]] <- format(debounce_ms, trim = TRUE, scientific = FALSE)
            }
          }
        }
        if (has_client_checks) {
          node$attribs[["data-bw-validate"]] <- "1"
          node$attribs[["data-bw-type"]] <- type
          node$attribs[["data-bw-label"]] <- label %||% target_id
          node$attribs[["data-bw-invalid-action"]] <- invalid_action %||% "modal"
          node$attribs[["data-bw-allow-na"]] <- if (isTRUE(rule$allow_na)) "1" else "0"
          if (isTRUE(rule$notify_on_correction)) {
            node$attribs[["data-bw-notify-adjust"]] <- "1"
          }
          if (!is.null(rule$eps) && is.finite(rule$eps)) {
            node$attribs[["data-bw-eps"]] <- format(rule$eps, trim = TRUE, scientific = FALSE)
          }
          if (!is.null(fallback) && length(fallback) == 1L && !is.na(fallback)) {
            node$attribs[["data-bw-fallback"]] <- as.character(fallback)
          }
          if (!is.null(rule$min) && is.finite(rule$min)) {
            node$attribs[["data-bw-min"]] <- format(rule$min, trim = TRUE, scientific = FALSE)
            node$attribs[["data-bw-min-inc"]] <- if (isTRUE(rule$min_inclusive)) "1" else "0"
          }
          if (!is.null(rule$max) && is.finite(rule$max)) {
            node$attribs[["data-bw-max"]] <- format(rule$max, trim = TRUE, scientific = FALSE)
            node$attribs[["data-bw-max-inc"]] <- if (isTRUE(rule$max_inclusive)) "1" else "0"
          }
          if (isFALSE(rule$allow_empty)) {
            node$attribs[["data-bw-allow-empty"]] <- "0"
          }
          if (!is.null(rule$pattern) && nzchar(rule$pattern)) {
            node$attribs[["data-bw-pattern"]] <- rule$pattern
          }
        }
      }
      if (length(node$children) > 0) {
        node$children <- lapply(node$children, mutate_node)
      }
      return(node)
    } else if (is.list(node)) {
      attrs <- attributes(node)
      res <- lapply(node, mutate_node)
      attributes(res) <- attrs
      return(res)
    }
    node
  }

  out <- mutate_node(tag)
  if (!is.null(help) && nzchar(paste(as.character(help), collapse = ""))) {
    help_el <- htmltools::tags$span(
      class = "help-block bw-help-text",
      style = "font-size: 0.85em; color: #64748b; margin-top: 3px; margin-bottom: 0; display: block;",
      help
    )
    if (inherits(out, "shiny.tag")) {
      out$children <- c(out$children, list(help_el))
    } else if (inherits(out, "shiny.tag.list")) {
      out <- do.call(htmltools::tagList, c(unclass(out), list(help_el)))
    }
  }
  if (needs_js_dep) {
    out <- htmltools::attachDependencies(out, .bindable_inputs_dep(), append = TRUE)
  }
  out
}

#' @noRd
.finalize_widget_registration <- function(tag,
                                          inputId,
                                          type,
                                          label = NULL,
                                          value = NULL,
                                          min = NULL,
                                          max = NULL,
                                          min_inclusive = TRUE,
                                          max_inclusive = TRUE,
                                          step = NULL,
                                          eps = NULL,
                                          choices = NULL,
                                          columns = NULL,
                                          values_str = NULL,
                                          values_json = NULL,
                                          subgroups = character(0),
                                          bind = TRUE,
                                          validate = TRUE,
                                          validate_fun = NULL,
                                          updateOn = c("blur", "change"),
                                          debounce_ms = NULL,
                                          finite = TRUE,
                                          allow_na = FALSE,
                                          allow_empty = NULL,
                                          pattern = NULL,
                                          fallback = NULL,
                                          invalid_action = NULL,
                                          notify_on_correction = FALSE,
                                          on_invalid = NULL,
                                          message = NULL,
                                          tooltip = NULL,
                                          help = NULL) {
  debounce_ms <- .validate_debounce_ms(debounce_ms)
  if (is.character(updateOn)) {
    updateOn <- tolower(updateOn[1])
    if (updateOn %in% c("tab_enter_blur", "enter_blur", "blur_enter")) {
      updateOn <- "blur"
    }
    updateOn <- match.arg(updateOn, c("change", "blur"))
  } else {
    updateOn <- "blur"
  }

  min_spec <- .parse_bound_spec(min, default_inclusive = min_inclusive, side = "min")
  max_spec <- .parse_bound_spec(max, default_inclusive = max_inclusive, side = "max")

  # Support validate_fun = "clamp" shorthand and bw_clamp() auto-action detection
  resolved_eps <- .resolve_eps(eps, step)
  is_table_widget <- type %in% c("table", "bindable_table")
  is_clamp_shorthand <- is.character(validate_fun) && length(validate_fun) == 1L &&
    identical(tolower(trimws(validate_fun)), "clamp")
  auto_clamp_action <- FALSE
  if (is_clamp_shorthand) {
    if (is_table_widget) {
      # Table columns clamp individually inside validate_value() via invalid_action = "clamp"
      validate_fun <- NULL
      auto_clamp_action <- TRUE
    } else {
      validate_fun <- bw_clamp(
        min = if (!is.null(min_spec)) min_spec$value else -Inf,
        max = if (!is.null(max_spec)) max_spec$value else Inf,
        min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else isTRUE(min_inclusive),
        max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else isTRUE(max_inclusive),
        eps = resolved_eps
      )
      auto_clamp_action <- TRUE
    }
  } else if (inherits(validate_fun, "bw_clamping_fun")) {
    auto_clamp_action <- TRUE
    spec <- attr(validate_fun, "bw_clamp_spec")
    if (!is.null(spec) && isTRUE(spec$eps_explicit)) {
      resolved_eps <- spec$eps
    } else if (!is.null(spec)) {
      # Rebuild bw_clamp using resolved widget step/eps when eps wasn't explicitly locked
      resolved_eps <- .resolve_eps(eps, step)
      validate_fun <- bw_clamp(
        min = if (!is.null(spec$min)) spec$min$value else -Inf,
        max = if (!is.null(spec$max)) spec$max$value else Inf,
        min_inclusive = if (!is.null(spec$min)) spec$min$inclusive else TRUE,
        max_inclusive = if (!is.null(spec$max)) spec$max$inclusive else TRUE,
        eps = resolved_eps,
        message = spec$message
      )
    }
  }

  action_explicit <- !is.null(invalid_action)
  if (action_explicit) {
    invalid_action <- match.arg(invalid_action[1], c("modal", "notify", "revert", "clamp", "none", "ignore"))
  } else if (auto_clamp_action) {
    invalid_action <- "clamp"
  } else {
    invalid_action <- "modal"
  }

  effective_validate <- isTRUE(validate) && !identical(invalid_action, "none") && !identical(invalid_action, "ignore")

  resolved_fallback <- fallback
  if (is.null(resolved_fallback)) {
    resolved_fallback <- value
  }

  has_constraints <- !is.null(min_spec) || !is.null(max_spec) || is.function(validate_fun) ||
    !is.null(columns) || isFALSE(allow_empty) || !is.null(pattern) ||
    isTRUE(effective_validate && type %in% c("numeric", "slider") && (!isTRUE(allow_na) || isTRUE(finite)))

  rule_obj <- NULL
  if (effective_validate) {
    if (inherits(validate_fun, "bw_rule")) {
      rule_obj <- validate_fun
    } else if (has_constraints) {
      rule_obj <- bw_rule(
        min = if (!is.null(min_spec)) min_spec$value else NULL,
        max = if (!is.null(max_spec)) max_spec$value else NULL,
        min_inclusive = if (!is.null(min_spec)) min_spec$inclusive else isTRUE(min_inclusive),
        max_inclusive = if (!is.null(max_spec)) max_spec$inclusive else isTRUE(max_inclusive),
        finite = finite,
        allow_na = allow_na,
        allow_empty = allow_empty,
        pattern = pattern,
        choices = if (identical(type, "select") || identical(type, "select-multiple")) NULL else choices,
        columns = columns,
        validate_fun = validate_fun,
        message = message,
        fallback = resolved_fallback,
        invalid_action = invalid_action,
        eps = resolved_eps,
        notify_on_correction = notify_on_correction,
        on_invalid = on_invalid,
        updateOn = updateOn,
        debounce_ms = debounce_ms,
        label = label %||% inputId
      )
    }
  }

  meta <- list(
    label = label %||% inputId,
    default = value,
    min = if (!is.null(min_spec)) min_spec$value else NULL,
    max = if (!is.null(max_spec)) max_spec$value else NULL,
    choices = choices,
    columns = columns,
    updateOn = updateOn,
    debounce_ms = debounce_ms,
    eps = resolved_eps
  )

  register_input(
    inputId = inputId,
    type = type,
    subgroups = subgroups,
    bind = bind,
    validate = effective_validate,
    meta = meta,
    rule = rule_obj
  )

  .apply_input_attributes(
    tag = tag,
    target_id = inputId,
    type = type,
    update_on = updateOn,
    debounce_ms = debounce_ms,
    rule = rule_obj,
    validate = effective_validate,
    fallback = resolved_fallback,
    label = label %||% inputId,
    invalid_action = invalid_action,
    tooltip = tooltip,
    help = help,
    values_str = values_str,
    values_json = values_json
  )
}

#' Add Validation, Commit Control, and Recovery to Any Shiny Input Widget
#'
#' Generic UI wrapper that attaches validation rules, commit triggers
#' (\code{trigger = "blur"} for Enter / Tab / focus-out), popup recovery,
#' and custom hooks (\code{validate_fun}, \code{on_invalid}) onto any basic
#' Shiny widget (such as \code{shiny::numericInput()}, \code{shiny::textInput()},
#' \code{shiny::selectInput()}, or \code{\link{numericInput2}()}).
#'
#' Works both **with** \code{\link{bind_all_settings}()} and **standalone without**
#' a \code{settings} container by calling \code{\link{bind_validators}(session, input)}
#' inside your Shiny server function. Declarative constraints (\code{min}, \code{max},
#' \code{allow_na}, \code{pattern}) are also enforced client-side in browser JS
#' before invalid values can cross the WebSocket.
#'
#' @note Named \code{validate_input()} rather than \code{validate()} so it never
#'   masks \code{\link[shiny:validate]{shiny::validate()}}.
#'
#' @param widget A Shiny UI input tag (e.g., from \code{shiny::numericInput()} or \code{\link{numericInput2}()}).
#' @param validate_fun Optional validation rule: \code{NULL} (declarative checks only),
#'   \code{"clamp"} (auto-clamp numeric bounds using \code{eps} or widget \code{step}), a
#'   \code{\link{bw_rule}()} object, or a custom R validator \code{function(x)} returning
#'   \code{TRUE}, \code{FALSE} or a character error message, \code{\link{bw_adjusted}()}, or
#'   (for numeric widgets) a replacement number (see \code{\link{bw_clamp}()} and \code{\link{bw_range}()}).
#' @param trigger Commit trigger: \code{"blur"} (Enter, Tab, or click-away; alias
#'   \code{"tab_enter_blur"}) or \code{"change"}. Defaults to \code{"blur"}.
#' @param debounce_ms Optional custom debounce delay (ms) for numeric, text, and slider widgets
#'   (bypassing Shiny's built-in 250 ms timer for text/numeric inputs).
#' @param min Optional numeric or string lower bound (automatically inferred from numeric widgets if \code{NULL}).
#' @param max Optional numeric or string upper bound (automatically inferred from numeric widgets if \code{NULL}).
#' @param min_inclusive Logical; whether numeric \code{min} is inclusive (default \code{TRUE}).
#' @param max_inclusive Logical; whether numeric \code{max} is inclusive (default \code{TRUE}).
#' @param finite Logical; require finite values for numeric widgets (default \code{TRUE}).
#' @param allow_na Logical; allow empty/\code{NA} numeric values (default \code{FALSE}).
#' @param allow_empty Logical or \code{NULL}; disallow blank text/select entries when \code{FALSE}.
#' @param pattern Optional regex string for text validation.
#' @param choices Optional character vector restricting allowed select choices.
#' @param fallback Default fallback value when no valid prior value is cached (defaults to initial widget value).
#' @param invalid_action Behavior when invalid: \code{"modal"} (default), \code{"notify"},
#'   \code{"revert"}, \code{"clamp"}, or \code{"none"}.
#' @param eps Optional positive tolerance used when clamping against open bounds (defaults to step or \code{1e-6}).
#' @param notify_on_correction Logical; show a notification when \code{validate_fun} adjusts a value.
#' @param on_invalid Optional callback \code{function(info)} executed whenever invalid input is caught.
#' @param message Optional custom error message string.
#' @param bind Logical or \code{NULL}; whether to bind in \code{bind_all_settings()} (preserves existing binding if \code{NULL}).
#' @param validate Logical; whether validation is enabled (default \code{TRUE}).
#' @param label Optional label override for messages and modals.
#' @param subgroups Optional character vector of subgroup names.
#'
#' @return The modified Shiny UI tag ready to place in your UI.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(
#'     validate_input(
#'       numericInput("temp", "Block Temp (C)", value = 70, min = 0, max = 80, step = 0.5),
#'       trigger = "blur",
#'       fallback = 0,
#'       invalid_action = "modal",
#'       on_invalid = function(info) {
#'         message("Rejected ", info$raw_value, "; reverted to ", info$reset_value)
#'       }
#'     ),
#'     verbatimTextOutput("active_temp")
#'   )
#'   server <- function(input, output, session) {
#'     safe <- bind_validators(session, input)
#'     output$active_temp <- renderPrint(safe$temp)
#'   }
#'   shinyApp(ui, server)
#' }
validate_input <- function(widget,
                           validate_fun = NULL,
                           trigger = c("blur", "change", "tab_enter_blur"),
                           debounce_ms = NULL,
                           min = NULL,
                           max = NULL,
                           min_inclusive = TRUE,
                           max_inclusive = TRUE,
                           finite = TRUE,
                           allow_na = FALSE,
                           allow_empty = NULL,
                           pattern = NULL,
                           choices = NULL,
                           fallback = NULL,
                           invalid_action = c("modal", "notify", "revert", "clamp", "none"),
                           eps = NULL,
                           notify_on_correction = FALSE,
                           on_invalid = NULL,
                           message = NULL,
                           bind = NULL,
                           validate = TRUE,
                           label = NULL,
                           subgroups = NULL) {
  extracted <- .inspect_shiny_widget(widget)
  if (is.null(extracted$id) || !nzchar(extracted$id)) {
    stop("validate_input(): Could not locate an input element with an `id` inside `widget`.", call. = FALSE)
  }

  id <- extracted$id
  existing_bind <- get_registered_bindings()[[id]]
  existing_sg <- get_registered_subgroups()[[id]]
  resolved_bind <- if (!is.null(bind)) isTRUE(bind) else (existing_bind %||% FALSE)
  resolved_sg <- if (!is.null(subgroups)) subgroups else (existing_sg %||% character(0))

  trigger <- tolower(trigger[1])
  if (trigger %in% c("tab_enter_blur", "enter_blur", "blur_enter")) trigger <- "blur"
  trigger <- match.arg(trigger, c("blur", "change"))
  invalid_action_arg <- if (missing(invalid_action)) NULL else match.arg(invalid_action[1], c("modal", "notify", "revert", "clamp", "none", "ignore"))

  .finalize_widget_registration(
    tag = widget,
    inputId = id,
    type = extracted$type %||% "text",
    label = label %||% extracted$label %||% id,
    value = extracted$value,
    min = if (!is.null(min)) min else extracted$min,
    max = if (!is.null(max)) max else extracted$max,
    min_inclusive = min_inclusive,
    max_inclusive = max_inclusive,
    eps = eps,
    choices = if (!is.null(choices)) choices else extracted$choices,
    subgroups = resolved_sg,
    bind = resolved_bind,
    validate = validate,
    validate_fun = validate_fun,
    updateOn = trigger,
    debounce_ms = debounce_ms,
    finite = finite,
    allow_na = allow_na,
    allow_empty = allow_empty,
    pattern = pattern,
    fallback = fallback,
    invalid_action = invalid_action_arg,
    notify_on_correction = notify_on_correction,
    on_invalid = on_invalid,
    message = message
  )
}

#' Update a Shiny Widget on the Client by Registered Type
#' @noRd
.update_widget_value <- function(session, id, type, value) {
  if (is.null(session)) return(invisible(FALSE))
  tryCatch({
    switch(
      type,
      "numeric"         = shiny::updateNumericInput(session, id, value = as.numeric(value)),
      "slider"          = shiny::updateSliderInput(session, id, value = as.numeric(value)),
      "text"            = shiny::updateTextInput(session, id, value = as.character(value)),
      "select"          = shiny::updateSelectInput(session, id, selected = value),
      "select-multiple" = shiny::updateSelectInput(session, id, selected = value),
      "checkbox"        = shiny::updateCheckboxInput(session, id, value = as.logical(value)),
      "table"           = updateBindableTableInput(session, id, value = coerce_bindable_table_payload(value)),
      "bindable_table"  = updateBindableTableInput(session, id, value = coerce_bindable_table_payload(value))
    )
    invisible(TRUE)
  }, error = function(e) {
    warning("Failed to update widget '", id, "': ", e$message)
    invisible(FALSE)
  })
}

#' Display Validation Modal or Notification on Invalid/Adjusted Input
#' @noRd
.show_validation_feedback <- function(session, action, info) {
  if (is.null(session) || identical(action, "revert") || identical(action, "ignore")) {
    return(invisible(NULL))
  }
  fmt_val <- function(v) {
    if (is.null(v) || length(v) == 0) return("<empty>")
    if (is.data.frame(v)) return(sprintf("<%d valid table row(s)>", nrow(v)))
    if (length(v) == 1L && is.na(v)) return("NA")
    if (is.character(v) && length(v) == 1L && !nzchar(v)) return("<empty>")
    paste(as.character(v), collapse = ", ")
  }

  tryCatch({
    if (identical(action, "modal")) {
      shiny::showModal(
        shiny::modalDialog(
          title = shiny::tagList(shiny::icon("exclamation-triangle"), " Invalid Input: ", info$label),
          shiny::p(shiny::strong(info$message %||% "The entered value is invalid.")),
          shiny::tags$ul(
            shiny::tags$li(shiny::strong("Entered value: "), shiny::code(fmt_val(info$raw_value))),
            shiny::tags$li(shiny::strong("Restored to: "), shiny::code(fmt_val(info$reset_value)))
          ),
          easyClose = TRUE,
          footer = shiny::modalButton("OK")
        ),
        session = session
      )
    } else if (identical(action, "notify")) {
      notif_type <- if (isTRUE(info$is_adjust)) "warning" else "error"
      msg_text <- if (isTRUE(info$is_adjust)) {
        info$message %||% sprintf("%s adjusted to %s.", info$label, fmt_val(info$reset_value))
      } else {
        sprintf("%s (%s). Restored to %s.", info$message %||% "Invalid input", fmt_val(info$raw_value), fmt_val(info$reset_value))
      }
      shiny::showNotification(msg_text, type = notif_type, duration = 6, session = session)
    }
  }, error = function(e) NULL)
  invisible(NULL)
}

#' Invoke Per-Rule and Global Invalid Input Callbacks Safely
#' @noRd
.invoke_invalid_hooks <- function(rule, global_hook, info) {
  if (!is.null(rule) && is.function(rule$on_invalid)) {
    tryCatch(rule$on_invalid(info), error = function(e) warning("Rule `on_invalid` callback failed: ", e$message))
  }
  if (is.function(global_hook)) {
    tryCatch(global_hook(info), error = function(e) warning("Global `on_invalid` callback failed: ", e$message))
  }
  invisible(NULL)
}

#' Retrieve or Initialize Shared Per-Session Validation Cache
#' @noRd
.get_session_validation_state <- function(session) {
  if (!is.null(session) && !is.null(session$userData)) {
    st <- session$userData$.bw_validation_state
    if (!is.null(st)) return(st)
  }
  st <- new.env(parent = emptyenv())
  st$last_valid <- new.env(parent = emptyenv())
  st$validated <- shiny::reactiveValues()
  st$wired_ids <- character(0)
  st$client_wired <- FALSE
  if (!is.null(session) && !is.null(session$userData)) {
    session$userData$.bw_validation_state <- st
  }
  st
}

#' Resolve Fallback Recovery Value for an Input ID
#' @noRd
.resolve_reset_value <- function(id, last_valid_env, rule, meta, type) {
  if (exists(id, envir = last_valid_env, inherits = FALSE)) {
    return(get(id, envir = last_valid_env, inherits = FALSE))
  }
  if (!is.null(rule) && !is.null(rule$fallback)) {
    return(.coerce_by_type(rule$fallback, type))
  }
  if (!is.null(meta) && !is.null(meta$default)) {
    return(.coerce_by_type(meta$default, type))
  }
  if (type %in% c("numeric", "slider")) return(0)
  if (identical(type, "text")) return("")
  if (identical(type, "checkbox")) return(FALSE)
  NULL
}

#' Activate Server-Side Validation for Registered Bindable Widgets
#'
#' Wires per-session validation observers for all widgets registered with
#' \code{validate = TRUE} (regardless of whether \code{bind} is \code{TRUE} or
#' \code{FALSE}). Useful both standalone (apps without a \code{settings} container)
#' and internally inside \code{\link{bind_all_settings}()}.
#'
#' Maintains a cached \code{last_valid} history per input in \code{session$userData}.
#' Whenever an input fails validation (either caught by browser JS on Enter/Tab/blur
#' or rejected server-side by a custom \code{validate_fun}), the cached valid value
#' (or \code{fallback}) is restored cleanly to the widget, feedback is shown
#' (\code{"modal"} / \code{"notify"}), and \code{on_invalid} hooks are invoked.
#'
#' @param session The Shiny \code{session} object.
#' @param input The Shiny \code{input} object.
#' @param input_types Optional named list of widget types.
#' @param input_rules Optional named list of \code{\link{bw_rule}} overrides.
#' @param input_validators Optional named list of logical flags overriding \code{\link{get_registered_validators}()}.
#' @param default_invalid_action Default UI action on invalid input: \code{"modal"} (default),
#'   \code{"notify"}, \code{"revert"}, or \code{"clamp"}.
#' @param on_invalid Optional global callback \code{function(info)} run alongside any per-widget hook.
#' @param settings Optional \code{reactivevalues} container synced only for \code{bind = TRUE} inputs.
#' @param input_bindings Optional named list of \code{bind} logical flags.
#' @param input_subgroups Optional named list of subgroup memberships.
#'
#' @return A Shiny \code{reactivevalues} object holding only validated values for each active input.
#' @export
#'
#' @examples
#' if (interactive()) {
#'   library(shiny)
#'   ui <- fluidPage(
#'     numericInput2(
#'       "Temp1", "Well Temp (C)", value = 73, min = 0, max = 80, step = 0.1,
#'       updateOn = "blur", fallback = 0, invalid_action = "modal"
#'     ),
#'     verbatimTextOutput("safe_val")
#'   )
#'   server <- function(input, output, session) {
#'     safe <- bind_validators(session, input)
#'     output$safe_val <- renderPrint(safe$Temp1)
#'   }
#'   shinyApp(ui, server)
#' }
bind_validators <- function(session,
                            input,
                            input_types = NULL,
                            input_rules = NULL,
                            input_validators = NULL,
                            default_invalid_action = c("modal", "notify", "revert", "clamp"),
                            on_invalid = NULL,
                            settings = NULL,
                            input_bindings = NULL,
                            input_subgroups = NULL) {
  default_invalid_action <- match.arg(default_invalid_action)

  types <- get_registered_types(input_types)
  rules <- get_registered_rules(input_rules)
  meta_all <- get_registered_meta()
  validators <- get_registered_validators(input_validators)
  bindings <- get_registered_bindings(input_bindings)
  subgroups <- get_registered_subgroups(input_subgroups)

  state <- .get_session_validation_state(session)
  if (!is.null(settings)) {
    state$settings <- settings
  }
  last_valid <- state$last_valid
  validated <- state$validated

  sync_targets <- function(id, val, bind_flag, sg) {
    validated[[id]] <- val
    target_settings <- state$settings
    if (!is.null(target_settings) && isTRUE(bind_flag)) {
      target_settings[[id]] <- val
      for (group_name in sg) {
        if (is.null(target_settings[[group_name]])) {
          target_settings[[group_name]] <- list()
        }
        target_settings[[group_name]][[id]] <- val
      }
    }
  }

  # Handle invalid edits blocked client-side before WebSocket send
  if (!isTRUE(state$client_wired)) {
    state$client_wired <- TRUE
    shiny::observeEvent(input[["__bw_client_invalid"]], {
      payload <- input[["__bw_client_invalid"]]
      if (is.null(payload) || is.null(payload$id)) return()

      cid <- as.character(payload$id)
      col_id <- if (!is.null(payload$col)) as.character(payload$col) else NULL
      crule <- get_registered_rules(input_rules)[[cid]]
      cmeta <- get_registered_meta()[[cid]]
      ctype <- get_registered_types(input_types)[[cid]] %||% "numeric"
      col_def <- if (!is.null(crule) && !is.null(col_id) && !is.null(crule$columns)) crule$columns[[col_id]] else NULL
      is_table_cell <- ctype %in% c("table", "bindable_table")

      reset_val <- if (is_table_cell) {
        if (!is.null(payload$reset_value)) {
          if (identical(col_id, "_repeats")) {
            suppressWarnings(as.integer(payload$reset_value))
          } else if (!is.null(col_def)) {
            ct <- col_def$type %||% "character"
            if (identical(ct, "numeric")) suppressWarnings(as.numeric(payload$reset_value))
            else if (identical(ct, "logical")) isTRUE(payload$reset_value) || identical(tolower(as.character(payload$reset_value)), "true")
            else as.character(payload$reset_value)
          } else {
            payload$reset_value
          }
        } else if (!is.null(col_def) && !is.null(col_def$default)) {
          col_def$default
        } else {
          .resolve_reset_value(cid, last_valid, crule, cmeta, ctype)
        }
      } else if (!is.null(payload$reset_value) && (identical(ctype, "text") || nzchar(as.character(payload$reset_value)))) {
        .coerce_by_type(payload$reset_value, ctype)
      } else {
        .resolve_reset_value(cid, last_valid, crule, cmeta, ctype)
      }

      info <- list(
        id = cid,
        col = col_id,
        row_index = payload$row_index,
        label = payload$label %||% (if (!is.null(crule)) crule$label else NULL) %||% (if (!is.null(cmeta)) cmeta$label else cid),
        raw_value = payload$raw_value,
        reset_value = reset_val,
        message = payload$reason %||% "Invalid input value.",
        source = "client"
      )
      action <- payload$action %||% (if (!is.null(col_def)) col_def$invalid_action else NULL) %||%
        (if (!is.null(crule)) crule$invalid_action else NULL) %||% default_invalid_action
      .show_validation_feedback(session, action, info)
      if (!is.null(col_def) && is.function(col_def$on_invalid)) {
        tryCatch(col_def$on_invalid(info), error = function(e) warning("Column `on_invalid` callback failed: ", e$message))
      }
      .invoke_invalid_hooks(crule, on_invalid, info)
    }, ignoreInit = FALSE)

    shiny::observeEvent(input[["__bw_client_adjusted"]], {
      payload <- input[["__bw_client_adjusted"]]
      if (is.null(payload) || is.null(payload$id)) return()
      .show_validation_feedback(session, "notify", list(
        id = as.character(payload$id),
        label = payload$label %||% payload$id,
        raw_value = payload$raw_value,
        reset_value = payload$adjusted_value,
        message = payload$reason %||% "Adjusted to allowed bounds.",
        is_adjust = TRUE
      ))
    }, ignoreInit = FALSE)

    # Single-cell RPC validation for bindableTableInput columns with custom R validate_fun(cell)
    shiny::observeEvent(input[["__bw_table_cell_edit"]], {
      payload <- input[["__bw_table_cell_edit"]]
      if (is.null(payload) || is.null(payload$id) || is.null(payload$col)) return()

      cid <- as.character(payload$id)
      col_id <- as.character(payload$col)
      crule <- get_registered_rules(input_rules)[[cid]]
      cmeta <- get_registered_meta()[[cid]]
      tbl_label <- (if (!is.null(crule)) crule$label else NULL) %||% (if (!is.null(cmeta)) cmeta$label else cid)
      col_def <- if (!is.null(crule) && !is.null(crule$columns)) crule$columns[[col_id]] else NULL

      if (is.null(col_def)) {
        tryCatch(session$sendCustomMessage("bindableTable_cellResult", list(
          id = cid,
          step_id = payload$step_id,
          row_index = payload$row_index,
          col = col_id,
          nonce = payload$nonce,
          ok = TRUE,
          adjusted = FALSE,
          value = payload$value
        )), error = function(e) NULL)
        return()
      }

      col_action <- payload$action %||% col_def$invalid_action %||%
        (if (!is.null(crule)) crule$invalid_action else NULL) %||% default_invalid_action
      table_eps <- if (!is.null(crule)) crule$eps else NULL
      res <- .validate_table_cell(
        col_def = col_def,
        cell_val = payload$raw_value,
        row_idx = payload$row_index,
        col_id = col_id,
        table_action = col_action,
        table_eps = table_eps
      )

      col_type <- col_def$type %||% "character"
      coerce_cell <- function(v) {
        if (is.null(v) || length(v) == 0) return(col_def$default)
        if (identical(col_type, "numeric")) return(suppressWarnings(as.numeric(v)))
        if (identical(col_type, "logical")) return(isTRUE(v) || identical(tolower(as.character(v)), "true"))
        as.character(v)
      }
      reset_val <- if (!is.null(payload$last_valid_value)) coerce_cell(payload$last_valid_value) else col_def$default

      tryCatch(session$sendCustomMessage("bindableTable_cellResult", list(
        id = cid,
        step_id = payload$step_id,
        row_index = payload$row_index,
        col = col_id,
        nonce = payload$nonce,
        ok = isTRUE(res$ok),
        adjusted = isTRUE(res$adjusted),
        value = res$value,
        raw_value = payload$raw_value,
        reset_value = reset_val,
        message = res$message
      )), error = function(e) NULL)

      cell_label <- sprintf("%s: %s (Row %s)", tbl_label, col_def$name %||% col_id, as.character(payload$row_index %||% "?"))
      if (!isTRUE(res$ok)) {
        info <- list(
          id = cid,
          col = col_id,
          row_index = payload$row_index,
          label = cell_label,
          raw_value = payload$raw_value,
          reset_value = reset_val,
          message = res$message %||% "Invalid table cell value.",
          source = "client_cell"
        )
        .show_validation_feedback(session, col_action, info)
        if (is.function(col_def$on_invalid)) {
          tryCatch(col_def$on_invalid(info), error = function(e) warning("Column `on_invalid` callback failed: ", e$message))
        }
        .invoke_invalid_hooks(crule, on_invalid, info)
      } else if (isTRUE(res$adjusted)) {
        notify_corr <- if (!is.null(col_def$notify_on_correction)) isTRUE(col_def$notify_on_correction) else isTRUE(crule$notify_on_correction)
        if (notify_corr) {
          .show_validation_feedback(session, "notify", list(
            id = cid,
            label = cell_label,
            raw_value = payload$raw_value,
            reset_value = res$value,
            message = res$message %||% sprintf("%s adjusted to %s.", cell_label, as.character(res$value)),
            is_adjust = TRUE
          ))
        }
      }
    }, ignoreInit = FALSE)
  }

  for (input_id in names(types)) {
    if (input_id %in% state$wired_ids) next

    t <- types[[input_id]]
    if (t %in% c("button", "actionButton")) next

    bind_flag <- isTRUE(bindings[[input_id]] %||% TRUE)
    val_flag <- isTRUE(validators[[input_id]] %||% TRUE)
    if (!bind_flag && !val_flag) next

    state$wired_ids <- c(state$wired_ids, input_id)

    local({
      id <- input_id
      wtype <- t
      sg <- subgroups[[id]] %||% character(0)
      is_bound <- bind_flag
      is_validated <- val_flag

      # Prime initial cached value & targets
      shiny::observe({
        raw_init <- input[[id]]
        wrule <- get_registered_rules(input_rules)[[id]]
        wmeta <- get_registered_meta()[[id]]

        if (is.null(validated[[id]]) && !is.null(raw_init)) {
          coerced_init <- .coerce_by_type(raw_init, wtype)
          if (is_validated && !is.null(wrule)) {
            res <- validate_value(wrule, raw_init, meta = wmeta, type = wtype)
            init_val <- if (isTRUE(res$ok)) res$value else .resolve_reset_value(id, last_valid, wrule, wmeta, wtype)
          } else {
            init_val <- coerced_init
          }
          assign(id, init_val, envir = last_valid)
          target_settings <- state$settings
          if (!is.null(target_settings) && isTRUE(is_bound) && !is.null(target_settings[[id]])) {
            validated[[id]] <- target_settings[[id]]
          } else {
            sync_targets(id, init_val, is_bound, sg)
          }
        }
      })

      # Guarded reactive synchronization
      shiny::observeEvent(input[[id]], {
        raw_val <- input[[id]]
        wrule <- get_registered_rules(input_rules)[[id]]
        wmeta <- get_registered_meta()[[id]]

        if (!is_validated || is.null(wrule)) {
          val <- .coerce_by_type(raw_val, wtype)
          assign(id, val, envir = last_valid)
          sync_targets(id, val, is_bound, sg)
          return()
        }

        res <- validate_value(wrule, raw_val, meta = wmeta, type = wtype)
        if (isTRUE(res$ok)) {
          final_val <- res$value
          assign(id, final_val, envir = last_valid)
          sync_targets(id, final_val, is_bound, sg)

          if (isTRUE(res$adjusted)) {
            .update_widget_value(session, id, wtype, final_val)
            if (isTRUE(wrule$notify_on_correction)) {
              .show_validation_feedback(session, "notify", list(
                id = id,
                label = wrule$label %||% wmeta$label %||% id,
                raw_value = raw_val,
                reset_value = final_val,
                message = res$message %||% sprintf("%s adjusted.", wrule$label %||% id),
                source = "server_adjust",
                is_adjust = TRUE
              ))
            }
          }
          return()
        }

        # Invalid input on server: protect settings, restore cached value + DOM
        action <- wrule$invalid_action %||% default_invalid_action
        if (identical(action, "clamp") && wtype %in% c("numeric", "slider") &&
            is.numeric(res$value) && length(res$value) == 1L && is.finite(res$value) &&
            (!is.null(wrule$min) || !is.null(wrule$max))) {
          clamped <- clamp_value(
            res$value,
            min = wrule$min %||% -Inf,
            max = wrule$max %||% Inf,
            min_inclusive = isTRUE(wrule$min_inclusive),
            max_inclusive = isTRUE(wrule$max_inclusive)
          )
          assign(id, clamped, envir = last_valid)
          sync_targets(id, clamped, is_bound, sg)
          .update_widget_value(session, id, wtype, clamped)
          return()
        }

        reset_val <- .resolve_reset_value(id, last_valid, wrule, wmeta, wtype)
        assign(id, reset_val, envir = last_valid)
        sync_targets(id, reset_val, is_bound, sg)
        .update_widget_value(session, id, wtype, reset_val)

        info <- list(
          id = id,
          label = wrule$label %||% wmeta$label %||% id,
          raw_value = raw_val,
          reset_value = reset_val,
          message = res$message %||% "Invalid input value.",
          source = "server"
        )
        .show_validation_feedback(session, action, info)
        .invoke_invalid_hooks(wrule, on_invalid, info)
      }, ignoreNULL = FALSE, ignoreInit = TRUE)
    })
  }

  validated
}
