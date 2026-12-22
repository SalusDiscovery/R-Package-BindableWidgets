#' Internal Environment for Widget Registry
#' @noRd
.registry <- new.env(parent = emptyenv())
.registry$types <- list()
.registry$subgroups <- list()
.registry$bind <- list()
.registry$validate <- list()
.registry$rules <- list()
.registry$meta <- list()

#' Register a Bindable Widget in the Registry
#'
#' Records widget type, organizational subgroup memberships, binding participation,
#' and optional validation metadata/rules for automated state synchronization,
#' validation, and settings persistence.
#'
#' @param inputId Character string, the input widget ID.
#' @param type Character string, type classification (e.g. "numeric", "text", "checkbox", "select", "slider", "table").
#' @param subgroups Character vector of setting subgroups this input belongs to.
#' @param bind Logical; if \code{TRUE} (default), include this widget in \code{settings}
#'   synchronization, \code{save_settings()}, and \code{load_settings()}.
#' @param validate Logical; if \code{TRUE} (default), include this widget in
#'   \code{bind_validators()} / validation enforcement.
#' @param meta Optional named list of widget metadata (e.g. \code{label}, \code{default},
#'   \code{min}, \code{max}, \code{choices}, \code{updateOn}).
#' @param rule Optional \code{\link{bw_rule}} validation specification.
#'
#' @return Invisibly returns the updated registry state list.
#' @export
#'
#' @examples
#' register_input("temperature_target", "numeric", c("thermal", "hardware"))
register_input <- function(inputId,
                           type,
                           subgroups = character(0),
                           bind = TRUE,
                           validate = TRUE,
                           meta = NULL,
                           rule = NULL) {
  bind_flag <- isTRUE(bind)
  val_flag <- isTRUE(validate)
  unique_sg <- unique(subgroups)

  .registry$types[[inputId]] <- type
  .registry$subgroups[[inputId]] <- unique_sg
  .registry$bind[[inputId]] <- bind_flag
  .registry$validate[[inputId]] <- val_flag
  if (!is.null(meta)) {
    .registry$meta[[inputId]] <- meta
  }
  if (!is.null(rule)) {
    .registry$rules[[inputId]] <- rule
  }

  # Maintain backward-compatibility with legacy global environments only for bound inputs
  if (bind_flag) {
    if (exists("input_types", envir = .GlobalEnv, inherits = FALSE)) {
      assign("input_types", `[[<-`(.GlobalEnv$input_types, inputId, type), envir = .GlobalEnv)
    }
    if (exists("input_subgroups", envir = .GlobalEnv, inherits = FALSE)) {
      assign("input_subgroups", `[[<-`(.GlobalEnv$input_subgroups, inputId, unique_sg), envir = .GlobalEnv)
    }
  }

  invisible(list(
    types = .registry$types,
    subgroups = .registry$subgroups,
    bind = .registry$bind,
    validate = .registry$validate,
    rules = .registry$rules,
    meta = .registry$meta
  ))
}

#' Register or Update a Validation Rule for an Input
#'
#' @param inputId Character string, the input widget ID.
#' @param rule A \code{\link{bw_rule}} object (or \code{NULL} to clear).
#' @param validate Logical; whether validation is enabled for this widget.
#' @param meta Optional metadata list to merge into \code{.registry$meta[[inputId]]}.
#'
#' @return Invisibly returns the stored rule.
#' @export
register_rule <- function(inputId, rule, validate = TRUE, meta = NULL) {
  .registry$validate[[inputId]] <- isTRUE(validate)
  .registry$rules[[inputId]] <- rule
  if (!is.null(meta)) {
    existing <- .registry$meta[[inputId]] %||% list()
    .registry$meta[[inputId]] <- utils::modifyList(existing, meta)
  }
  invisible(rule)
}

#' Retrieve All Registered Input Types
#'
#' @param custom_types Optional named list of types to override or supplement package registry.
#' @param bound_only Logical; if \code{TRUE}, return only inputs registered with \code{bind = TRUE}.
#' @return Named list of input types keyed by input ID.
#' @export
get_registered_types <- function(custom_types = NULL, bound_only = FALSE) {
  types <- if (!is.null(custom_types)) {
    custom_types
  } else if (exists("input_types", envir = .GlobalEnv, inherits = FALSE)) {
    c(.registry$types, .GlobalEnv$input_types)
  } else {
    .registry$types
  }
  if (isTRUE(bound_only) && length(types) > 0) {
    bindings <- get_registered_bindings()
    keep <- vapply(names(types), function(id) isTRUE(bindings[[id]] %||% TRUE), logical(1))
    types <- types[keep]
  }
  types
}

#' Retrieve All Registered Input Subgroups
#'
#' @param custom_subgroups Optional named list of subgroups to override or supplement package registry.
#' @return Named list of character vectors of subgroup names keyed by input ID.
#' @export
get_registered_subgroups <- function(custom_subgroups = NULL) {
  if (!is.null(custom_subgroups)) return(custom_subgroups)
  if (exists("input_subgroups", envir = .GlobalEnv, inherits = FALSE)) {
    return(c(.registry$subgroups, .GlobalEnv$input_subgroups))
  }
  .registry$subgroups
}

#' Retrieve Binding Participation Flags
#'
#' @param custom_bindings Optional named list of logical flags to use instead of registry.
#' @return Named list of logical flags keyed by input ID.
#' @export
get_registered_bindings <- function(custom_bindings = NULL) {
  if (!is.null(custom_bindings)) return(custom_bindings)
  .registry$bind
}

#' Retrieve Validation Participation Flags
#'
#' @param custom_validators Optional named list of logical flags to use instead of registry.
#' @return Named list of logical flags keyed by input ID.
#' @export
get_registered_validators <- function(custom_validators = NULL) {
  if (!is.null(custom_validators)) return(custom_validators)
  .registry$validate
}

#' Retrieve Registered Validation Rules
#'
#' @param custom_rules Optional named list of \code{\link{bw_rule}} objects.
#' @return Named list of rules keyed by input ID.
#' @export
get_registered_rules <- function(custom_rules = NULL) {
  if (!is.null(custom_rules)) return(custom_rules)
  .registry$rules
}

#' Retrieve Registered Widget Metadata
#'
#' @param custom_meta Optional named list of widget metadata lists.
#' @return Named list of metadata lists keyed by input ID.
#' @export
get_registered_meta <- function(custom_meta = NULL) {
  if (!is.null(custom_meta)) return(custom_meta)
  .registry$meta
}

#' Clear the Widget Registry
#'
#' Resets the internal registry of registered widget types, subgroups, bindings,
#' validators, rules, and metadata.
#'
#' @export
clear_registry <- function() {
  .registry$types <- list()
  .registry$subgroups <- list()
  .registry$bind <- list()
  .registry$validate <- list()
  .registry$rules <- list()
  .registry$meta <- list()
  invisible(TRUE)
}
