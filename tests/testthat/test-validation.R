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
