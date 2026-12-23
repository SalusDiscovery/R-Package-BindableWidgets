library(testthat)
library(shiny)

test_that("clamp_value and bw_clamp handle closed and open endpoints", {
  expect_equal(clamp_value(300, 0, 80), 80)
  expect_equal(clamp_value(-10, 0, 80), 0)
  expect_equal(clamp_value(55, 0, 80), 55)

  expect_equal(clamp_value(0, ">0", 80, eps = 0.01), 0.01)
  expect_equal(clamp_value(80, 0, "<80", eps = 0.01), 79.99)
  expect_equal(clamp_value(0, 0, 80, min_inclusive = FALSE, eps = 0.05), 0.05)

  fn <- bw_clamp(0, 80)
  expect_true(isTRUE(fn(50)))
  adj <- fn(700)
  expect_s3_class(adj, "bw_adjusted")
  expect_equal(adj$value, 80)

  strict_fn <- bw_range(">0", 80)
  expect_true(isTRUE(strict_fn(0.1)))
  expect_true(is.character(strict_fn(0)))
  expect_true(is.character(strict_fn(80.1)))
  expect_true(isTRUE(strict_fn(80)))
})

test_that("validate_value enforces numeric, text, select, checkbox, and custom rules", {
  num_rule <- bw_rule(min = 0, max = 80, label = "Well Temp")
  expect_true(validate_value(num_rule, 0)$ok)
  expect_true(validate_value(num_rule, 80)$ok)
  expect_true(validate_value(num_rule, 73.5)$ok)
  expect_false(validate_value(num_rule, 700)$ok)
  expect_false(validate_value(num_rule, -0.1)$ok)
  expect_false(validate_value(num_rule, NA)$ok)
  expect_false(validate_value(num_rule, Inf)$ok)
  expect_false(validate_value(num_rule, "")$ok)
  expect_false(validate_value(num_rule, TRUE)$ok)

  txt_rule <- bw_rule(allow_empty = FALSE, pattern = "^[A-Za-z0-9_-]+$", label = "Sample ID")
  expect_true(validate_value(txt_rule, "S_01", type = "text")$ok)
  expect_false(validate_value(txt_rule, "   ", type = "text")$ok)
  expect_false(validate_value(txt_rule, "bad id!", type = "text")$ok)

  custom_rule <- bw_rule(validate_fun = function(x) {
    if (x == 99) return(bw_adjusted(50, "Reset magic 99"))
    if (x > 10) return(FALSE)
    TRUE
  })
  expect_true(validate_value(custom_rule, 5)$ok)
  expect_false(validate_value(custom_rule, 20)$ok)
  r_adj <- validate_value(custom_rule, 99)
  expect_true(r_adj$ok)
  expect_true(r_adj$adjusted)
  expect_equal(r_adj$value, 50)
})

test_that("widgets register bind, validate, updateOn, tooltips, and help correctly", {
  clear_registry()
  w1 <- numericInput2(
    "Temp1", "Well Temp", value = 73, min = 0, max = 80, step = 0.1,
    bind = TRUE, validate = TRUE, updateOn = "blur", fallback = 0,
    tooltip = "Target setpoint", help = "0-80 C"
  )
  w2 <- numericInput2(
    "cal_x", "Calibration X", value = 980, min = 0, max = 1920,
    bind = FALSE, validate = TRUE, updateOn = "blur"
  )

  expect_true(get_registered_bindings()[["Temp1"]])
  expect_false(get_registered_bindings()[["cal_x"]])
  expect_true("cal_x" %in% names(get_registered_types(bound_only = FALSE)))
  expect_false("cal_x" %in% names(get_registered_types(bound_only = TRUE)))

  html1 <- as.character(w1)
  expect_match(html1, 'data-update-on="blur"', fixed = TRUE)
  expect_match(html1, 'data-bw-validate="1"', fixed = TRUE)
  expect_match(html1, 'data-bw-min="0"', fixed = TRUE)
  expect_match(html1, 'data-bw-max="80"', fixed = TRUE)
  expect_match(html1, 'data-bw-fallback="0"', fixed = TRUE)
  expect_match(html1, 'bw-help-text', fixed = TRUE)

  clear_registry()
})

test_that("validate_input wraps plain shiny::numericInput cleanly", {
  clear_registry()
  hook_calls <- list()
  w <- validate_input(
    shiny::numericInput("plain_temp", "Plain Temp", value = 50, min = 0, max = 80),
    trigger = "blur",
    fallback = 0,
    on_invalid = function(info) hook_calls <<- c(hook_calls, list(info))
  )
  html <- as.character(w)
  expect_match(html, 'data-update-on="blur"', fixed = TRUE)
  expect_match(html, 'data-bw-max="80"', fixed = TRUE)
  expect_false(get_registered_bindings()[["plain_temp"]])
  expect_true(get_registered_validators()[["plain_temp"]])
  expect_false(validate_value("plain_temp", 700)$ok)
  expect_true(validate_value("plain_temp", 75)$ok)
  clear_registry()
})

test_that("custom debounce_ms configures self-controlled JS timer and validates invalid specs", {
  clear_registry()
  w_num <- numericInput2(
    "deb_temp", "Debounced Temp", value = 55, min = 0, max = 80,
    debounce_ms = 850
  )
  html_num <- as.character(w_num)
  expect_match(html_num, 'data-update-on="blur"', fixed = TRUE)
  expect_match(html_num, 'data-bw-trigger="debounced"', fixed = TRUE)
  expect_match(html_num, 'data-bw-debounce-ms="850"', fixed = TRUE)
  expect_equal(get_registered_meta()[["deb_temp"]]$debounce_ms, 850)

  w_noval <- textInput2("deb_txt", "Notes", value = "ok", validate = FALSE, debounce_ms = 0)
  html_noval <- as.character(w_noval)
  expect_match(html_noval, 'data-bw-trigger="debounced"', fixed = TRUE)
  expect_match(html_noval, 'data-bw-debounce-ms="0"', fixed = TRUE)
  deps <- htmltools::htmlDependencies(w_noval)
  expect_true(any(vapply(deps, function(d) identical(d$name, "bindable-inputs-validation"), logical(1))))

  expect_error(numericInput2("bad_deb", "Bad", value = 1, debounce_ms = -10), "finite number >= 0")
  expect_error(numericInput2("bad_deb2", "Bad", value = 1, debounce_ms = NA_real_), "finite number >= 0")
  clear_registry()
})

test_that("bind_all_settings rejects out-of-range edits without contaminating settings and caches last valid", {
  clear_registry()
  rejected_events <- list()
  numericInput2(
    "Temp1", "Well Temp", value = 73, min = 0, max = 80,
    bind = TRUE, validate = TRUE, fallback = 0, invalid_action = "revert",
    on_invalid = function(info) rejected_events <<- c(rejected_events, list(info))
  )
  numericInput2(
    "cal_gain", "Cal Gain", value = 2, min = 1, max = 10,
    bind = FALSE, validate = TRUE, invalid_action = "revert"
  )

  server_fn <- function(input, output, session) {
    settings <- shiny::reactiveValues()
    safe <- bind_validators(session, input, settings = NULL, default_invalid_action = "revert")
    bind_all_settings(session, input, settings, default_invalid_action = "revert")
    session$userData$settings <- settings
    session$userData$safe <- safe
  }

  shiny::testServer(server_fn, {
    session$setInputs(Temp1 = 73, cal_gain = 2)
    session$flushReact()
    expect_equal(session$userData$settings$Temp1, 73)
    expect_null(session$userData$settings$cal_gain) # bind = FALSE excluded from settings
    expect_equal(session$userData$safe$cal_gain, 2)

    # Valid update becomes the new cached previous valid value
    session$setInputs(Temp1 = 68)
    session$flushReact()
    expect_equal(session$userData$settings$Temp1, 68)

    # Invalid 700 must never enter settings$Temp1 and reverts to cached 68 (not initial 73!)
    session$setInputs(Temp1 = 700)
    session$flushReact()
    expect_equal(session$userData$settings$Temp1, 68)
    expect_equal(session$userData$safe$Temp1, 68)
    expect_equal(length(rejected_events), 1L)
    expect_equal(rejected_events[[1]]$raw_value, 700)
    expect_equal(rejected_events[[1]]$reset_value, 68)

    # Unbound widget is still validated in safe$cal_gain
    session$setInputs(cal_gain = 99)
    session$flushReact()
    expect_equal(session$userData$safe$cal_gain, 2)
    expect_null(session$userData$settings$cal_gain)
  })
  clear_registry()
})

test_that("load_settings skips bind = FALSE controls and blocks invalid file entries", {
  clear_registry()
  numericInput2("Temp1", "Well Temp", value = 73, min = 0, max = 80, bind = TRUE, fallback = 0)
  numericInput2("cal_x", "Cal X", value = 980, min = 0, max = 1920, bind = FALSE)

  tmp_json <- tempfile(fileext = ".json")
  jsonlite::write_json(list(Temp1 = 700), tmp_json, auto_unbox = TRUE)

  settings <- shiny::reactiveValues(Temp1 = 70)
  res <- load_settings(NULL, settings, tmp_json, invalid_action = "warn_only")

  # cal_x (bind = FALSE) must NOT trigger a missing setting warning
  expect_false("cal_x" %in% res)
  # Invalid 700 from file must NOT overwrite safe 70
  expect_equal(shiny::isolate(settings$Temp1), 70)
  inv <- attr(res, "invalid_settings")
  expect_true(!is.null(inv$Temp1))
  expect_equal(inv$Temp1$raw_value, 700)

  unlink(tmp_json)
  clear_registry()
})

test_that("open bounds, clamp shorthand, eps step fallback, and invalid_action = 'none' work cleanly", {
  clear_registry()

  # Flipping bound operators must error immediately
  expect_error(numericInput2("bad_min", "Bad", value = 1, min = "<2"), "Invalid operator '<'")
  expect_error(numericInput2("bad_max", "Bad", value = 1, max = ">80"), "Invalid operator '>'")

  # validate_fun = "clamp" reads min/max/step and defaults invalid_action to "clamp"
  numericInput2("pos_num", "Pos", value = 2.5, min = ">2", max = "<10", step = 0.25,
                validate_fun = "clamp")
  rules <- get_registered_rules()
  expect_equal(rules$pos_num$invalid_action, "clamp")
  expect_equal(validate_value("pos_num", 2)$value, 2.25)
  expect_equal(validate_value("pos_num", 10)$value, 9.75)
  expect_true(validate_value("pos_num", 2.1)$ok)

  # Plain bounds with validate_fun = NULL still validate strictly unless invalid_action = "none"
  numericInput2("strict_num", "Strict", value = 1, min = ">0", max = 5, fallback = 1)
  expect_false(validate_value("strict_num", 0)$ok)

  # invalid_action = "none" (or validate = FALSE) opts out of enforcement while keeping rules registered
  numericInput2("opt_out", "OptOut", value = 1, min = ">0", max = 5, invalid_action = "none")
  expect_false(isTRUE(get_registered_validators()$opt_out))
  expect_true(validate_value(bw_rule(min = ">0", max = 5, invalid_action = "none"), 0)$ok)

  # custom debounce_ms configures self-controlled JS timer and validates invalid specs
  tag <- numericInput2("deb_ok", "Deb", value = 1, min = 0, max = 10,
                       updateOn = "change", debounce_ms = 500)
  html <- as.character(tag)
  expect_true(grepl('data-bw-debounce-ms="500"', html, fixed = TRUE))
  expect_error(numericInput2("bad_deb", "Bad", value = 1, debounce_ms = -10), "finite number >= 0")
  expect_error(numericInput2("bad_deb2", "Bad", value = 1, debounce_ms = NA_real_), "finite number >= 0")

  clear_registry()
})

test_that("sliderInput2 supports open-bound discrete stops and explicit values vector", {
  clear_registry()

  # Open lower bound generates c(eps, 1, 2, 3, 4, 5)
  sl_open <- sliderInput2("sl_open", "Open Slider", value = 1,
                          min = ">0", max = 5, step = 1, eps = 0.01,
                          validate_fun = "clamp")
  sl_html <- as.character(sl_open)
  expect_true(grepl("data-bw-values", sl_html, fixed = TRUE))
  expect_true(grepl("0.01,1,2,3,4,5", sl_html, fixed = TRUE))
  expect_equal(validate_value("sl_open", 0)$value, 0.01)
  expect_true(validate_value("sl_open", 0.01)$ok)

  # Explicit non-uniform values vector
  sl_custom <- sliderInput2("sl_custom", "Custom Stops", value = 1,
                            values = c(0.1, 0.5, 1, 2, 5, 10))
  sl_custom_html <- as.character(sl_custom)
  expect_true(grepl("0.1,0.5,1,2,5,10", sl_custom_html, fixed = TRUE))
  expect_true(validate_value("sl_custom", 0.5)$ok)
  expect_false(validate_value("sl_custom", 0.3)$ok)
  expect_false(validate_value("sl_custom", 99)$ok)

  clear_registry()
})

test_that("bindableTableInput supports column validation, bind=FALSE, clamping, server revert, and load_settings checks", {
  clear_registry()

  df0 <- data.frame(position = c(0, 90), speed = c(30, 100), label = c("Init", "End"), stringsAsFactors = FALSE)
  tbl_tag <- bindableTableInput(
    "proto",
    data = df0,
    columns = list(
      position = list(type = "numeric", min = 0, max = 100),
      speed    = list(type = "numeric", min = ">0", max = 100, step = 0.5),
      label    = list(type = "character", allow_empty = FALSE, pattern = "^[A-Za-z0-9_ -]+$")
    ),
    updateOn = "blur",
    debounce_ms = 300,
    invalid_action = "revert",
    tooltip = "Actuator steps",
    help = "Valid position is 0..100"
  )
  tbl_html <- as.character(tbl_tag)
  expect_true(grepl('data-bw-update-on="blur"', tbl_html, fixed = TRUE))
  expect_true(grepl('data-bw-debounce-ms="300"', tbl_html, fixed = TRUE))
  expect_true(grepl('title="Actuator steps"', tbl_html, fixed = TRUE))
  expect_true(grepl('Valid position is 0..100', tbl_html, fixed = TRUE))

  # Valid table passes
  expect_true(validate_value("proto", df0)$ok)

  # Out-of-bounds cell is rejected
  bad_df <- df0
  bad_df$position[2] <- 500
  res_bad <- validate_value("proto", bad_df)
  expect_false(res_bad$ok)
  expect_true(grepl("position", res_bad$message))

  # Open bound violation (speed = 0 for min = ">0") is rejected
  zero_df <- df0
  zero_df$speed[1] <- 0
  expect_false(validate_value("proto", zero_df)$ok)

  # Shorthand clamp on table clamps out-of-bounds numeric cells
  bindableTableInput(
    "proto_clamp",
    data = df0,
    columns = list(
      position = list(type = "numeric", min = 0, max = 100),
      speed    = list(type = "numeric", min = ">0", max = 100, step = 0.5)
    ),
    validate_fun = "clamp"
  )
  clamped <- validate_value("proto_clamp", data.frame(position = c(-5, 150), speed = c(0, 120)))
  expect_true(clamped$ok)
  expect_true(clamped$adjusted)
  expect_equal(clamped$value$position, c(0, 100))
  expect_equal(clamped$value$speed, c(0.5, 100))

  # bind = FALSE table is skipped by bind_all_settings() preset save/load while bind_validators() guards it
  bindableTableInput(
    "proto_nobind",
    data = df0,
    columns = list(position = list(type = "numeric", min = 0, max = 100)),
    bind = FALSE,
    invalid_action = "revert"
  )
  tbl_server <- function(input, output, session) {
    settings <- shiny::reactiveValues()
    safe <- bind_validators(session, input, settings = NULL, default_invalid_action = "revert")
    bind_all_settings(session, input, settings, default_invalid_action = "revert")
    session$userData$settings <- settings
    session$userData$safe <- safe
  }
  shiny::testServer(tbl_server, {
    session$setInputs(proto_nobind = df0)
    session$flushReact()
    expect_null(session$userData$settings$proto_nobind)
    expect_equal(nrow(session$userData$safe$proto_nobind), 2)

    bad_tbl <- df0
    bad_tbl$position[1] <- 999
    session$setInputs(proto_nobind = bad_tbl)
    session$flushReact()
    expect_equal(session$userData$safe$proto_nobind$position, c(0, 90))
  })

  # load_settings validates bound table presets
  clear_registry()
  bindableTableInput(
    "proto",
    data = df0,
    columns = list(position = list(type = "numeric", min = 0, max = 100))
  )
  tmp_rds <- tempfile(fileext = ".rds")
  saveRDS(list(proto = bad_df), tmp_rds)
  settings <- shiny::reactiveValues(proto = data.table::as.data.table(df0))
  res_load <- load_settings(NULL, settings, tmp_rds, invalid_action = "warn_only")
  expect_equal(shiny::isolate(settings$proto)$position, c(0, 90))
  expect_true(!is.null(attr(res_load, "invalid_settings")$proto))
  unlink(tmp_rds)

  clear_registry()
})

test_that("unconstrained checkboxInput2, selectInput2, and textInput2 register cleanly", {
  clear_registry()
  cb <- checkboxInput2("cb_plain", "Plain Checkbox", value = FALSE)
  sel <- selectInput2("sel_plain", "Plain Select", choices = c("A", "B"), selected = "A")
  txt <- textInput2("txt_plain", "Plain Text", value = "")
  expect_true(inherits(cb, "shiny.tag"))
  expect_true(inherits(sel, "shiny.tag"))
  expect_true(inherits(txt, "shiny.tag"))
  expect_true(validate_value("cb_plain", TRUE)$ok)
  expect_true(validate_value("sel_plain", "B")$ok)
  expect_true(validate_value("txt_plain", "")$ok)
  txt_abbr <- textInput2("txt_abbr", "", val = "SnapShotPrefix")
  expect_true(grepl("SnapShotPrefix", as.character(txt_abbr), fixed = TRUE))
  num_abbr <- numericInput2("num_abbr", "Num", val = 5, min = 0, max = 10)
  expect_true(validate_value("num_abbr", 5)$ok)

  num_corr <- numericInput2("num_corr", "Corrected", value = 5, min = ">0", max = 10,
                            step = 0.5, validate_fun = "clamp", notify_on_correction = TRUE)
  expect_true(grepl('data-bw-notify-adjust="1"', as.character(num_corr), fixed = TRUE))
  expect_true(isTRUE(get_registered_rules()$num_corr$notify_on_correction))

  # bw_rule() accepts validate_fun = "clamp" for both numeric rules and table column rules
  r_clamp <- bw_rule(min = ">0", max = 10, eps = 0.5, validate_fun = "clamp")
  expect_equal(r_clamp$invalid_action, "clamp")
  expect_equal(validate_value(r_clamp, 0)$value, 0.5)
  expect_true(validate_value(r_clamp, 0.01)$ok)

  r_tbl_clamp <- bw_rule(
    columns = list(position = list(type = "numeric", min = 0, max = 100)),
    validate_fun = "clamp"
  )
  expect_equal(r_tbl_clamp$invalid_action, "clamp")
  tbl_res <- validate_value(r_tbl_clamp, data.frame(position = c(-5, 120)), type = "table")
  expect_true(tbl_res$ok)
  expect_equal(tbl_res$value$position, c(0, 100))

  clear_registry()
})

test_that("bindableTableInput supports per-column custom validate_fun(cell), select choices, bw_rule columns, and __bw_table_cell_edit", {
  clear_registry()

  # Top-level function validate_fun must error cleanly
  expect_error(
    bindableTableInput("bad_top", columns = list(a = list(type = "numeric")), validate_fun = function(df) TRUE),
    "cell-scoped and must be attached per column"
  )

  cell_hooks <- list()
  df_init <- data.frame(
    name = c("Home", "Mix"),
    speed = c(20, 40),
    mode = c("Fast", "Slow"),
    stringsAsFactors = FALSE
  )

  tbl <- bindableTableInput(
    "cell_tbl",
    data = df_init,
    columns = list(
      name = list(
        type = "character",
        validate_fun = function(x) {
          s <- trimws(x)
          if (!nzchar(s)) return("Name cannot be blank.")
          if (!identical(s, x)) return(bw_adjusted(s, "Trimmed spaces."))
          TRUE
        }
      ),
      speed = bw_rule(
        min = 0, max = 100,
        validate_fun = function(x) {
          if ((x %% 10) != 0) return("Speed must be a multiple of 10.")
          TRUE
        },
        on_invalid = function(info) cell_hooks <<- c(cell_hooks, list(info)),
        label = "Speed (%)"
      ),
      mode = list(type = "select", choices = c("Fast", "Slow"))
    ),
    invalid_action = "revert",
    notify_on_correction = TRUE
  )

  html_str <- as.character(tbl)
  expect_true(grepl('"has_server_fun":true', html_str, fixed = TRUE))

  # Valid table passes
  expect_true(validate_value("cell_tbl", df_init)$ok)

  # Per-column bw_adjusted() rewrites single cell cleanly
  df_trim <- df_init
  df_trim$name[1] <- "  Home  "
  res_trim <- validate_value("cell_tbl", df_trim)
  expect_true(res_trim$ok)
  expect_true(res_trim$adjusted)
  expect_equal(res_trim$value$name[1], "Home")

  # Per-column custom rejection includes Row & Column context
  df_odd_speed <- df_init
  df_odd_speed$speed[2] <- 35
  res_odd <- validate_value("cell_tbl", df_odd_speed)
  expect_false(res_odd$ok)
  expect_true(grepl("Row 2 'Speed (%)'", res_odd$message, fixed = TRUE))
  expect_true(grepl("multiple of 10", res_odd$message, fixed = TRUE))

  # Select column rejects invalid choice
  df_bad_mode <- df_init
  df_bad_mode$mode[1] <- "Turbo"
  res_mode <- validate_value("cell_tbl", df_bad_mode)
  expect_false(res_mode$ok)
  expect_true(grepl("must be one of: Fast, Slow", res_mode$message, fixed = TRUE))

  # __bw_table_cell_edit single-cell server handler validates and invokes column on_invalid
  tbl_srv <- function(input, output, session) {
    settings <- shiny::reactiveValues()
    safe <- bind_validators(session, input, settings = settings, default_invalid_action = "revert")
    session$userData$safe <- safe
  }
  shiny::testServer(tbl_srv, {
    # Invalid cell edit (multiple of 10 violated) fires col on_invalid with exact col/row metadata
    session$setInputs(`__bw_table_cell_edit` = list(
      id = "cell_tbl",
      step_id = 2L,
      row_index = 2L,
      col = "speed",
      raw_value = 35,
      value = 35,
      last_valid_value = 40,
      action = "revert",
      nonce = "n1"
    ))
    session$flushReact()
    expect_equal(length(cell_hooks), 1L)
    expect_equal(cell_hooks[[1]]$col, "speed")
    expect_equal(cell_hooks[[1]]$row_index, 2L)
    expect_equal(cell_hooks[[1]]$reset_value, 40)

    # Valid + adjusted single-cell edit runs cleanly without firing on_invalid
    session$setInputs(`__bw_table_cell_edit` = list(
      id = "cell_tbl",
      step_id = 1L,
      row_index = 1L,
      col = "name",
      raw_value = "  Ready  ",
      value = "  Ready  ",
      last_valid_value = "Home",
      action = "revert",
      nonce = "n2"
    ))
    session$flushReact()
    expect_equal(length(cell_hooks), 1L)
  })

  clear_registry()
})

test_that("numericInput2, textInput2, bindableTableInput, and validate_input default to updateOn = 'blur'", {
  clear_registry()
  w_num <- numericInput2("def_num", "Default Num", value = 10, min = 0, max = 100)
  w_txt <- textInput2("def_txt", "Default Txt", value = "abc")
  w_tbl <- bindableTableInput("def_tbl", data = data.frame(a = 1), columns = list(a = list(type = "numeric", min = 0, max = 100)))

  expect_true(grepl('data-update-on="blur"', as.character(w_num), fixed = TRUE))
  expect_true(grepl('data-update-on="blur"', as.character(w_txt), fixed = TRUE))
  expect_true(grepl('data-bw-update-on="blur"', as.character(w_tbl), fixed = TRUE))
  expect_equal(get_registered_rules()$def_num$updateOn, "blur")
  expect_equal(get_registered_rules()$def_tbl$updateOn, "blur")
  clear_registry()
})

test_that("__bw_client_invalid preserves scalar reset_value for bindableTableInput cells", {
  clear_registry()
  hooks <- list()
  col_hooks <- list()
  bindableTableInput(
    "act_tbl",
    data = data.frame(name = c("Init", "End"), position = c(0, 90), stringsAsFactors = FALSE),
    columns = list(
      name = list(type = "character", allow_empty = FALSE),
      position = list(type = "numeric", min = 0, max = 100, on_invalid = function(info) col_hooks <<- c(col_hooks, list(info)))
    ),
    invalid_action = "revert",
    on_invalid = function(info) hooks <<- c(hooks, list(info))
  )

  shiny::testServer(function(input, output, session) {
    bind_validators(session, input, default_invalid_action = "revert")
  }, {
    session$setInputs(`__bw_client_invalid` = list(
      id = "act_tbl",
      col = "position",
      row_index = 2L,
      label = "Actuator: Position (%) (Row 2)",
      raw_value = 110,
      reset_value = 90,
      reason = "Position (%) (Row 2) must be <= 100 (got 110).",
      action = "revert",
      nonce = "c1"
    ))
    session$flushReact()
    expect_equal(length(hooks), 1L)
    expect_equal(hooks[[1]]$reset_value, 90)
    expect_equal(hooks[[1]]$raw_value, 110)
    expect_equal(length(col_hooks), 1L)
    expect_equal(col_hooks[[1]]$reset_value, 90)

    # Empty-string character reset_value must stay "" (not dump entire table)
    session$setInputs(`__bw_client_invalid` = list(
      id = "act_tbl",
      col = "name",
      row_index = 1L,
      label = "Actuator: name (Row 1)",
      raw_value = "   ",
      reset_value = "",
      reason = "name (Row 1) cannot be empty.",
      action = "revert",
      nonce = "c2"
    ))
    session$flushReact()
    expect_equal(length(hooks), 2L)
    expect_identical(hooks[[2]]$reset_value, "")

    # Table cell fallback even without col metadata still preserves scalar numeric 0
    session$setInputs(`__bw_client_invalid` = list(
      id = "act_tbl",
      label = "Actuator: Position (%) (Row 1)",
      raw_value = 105,
      reset_value = 0,
      reason = "Position (%) (Row 1) must be <= 100 (got 105).",
      action = "revert",
      nonce = "c3"
    ))
    session$flushReact()
    expect_equal(hooks[[3]]$reset_value, 0)
  })
  clear_registry()
})
