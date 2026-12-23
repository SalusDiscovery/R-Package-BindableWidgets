# BindableWidgets 🎛️

**Two-Way Bindable UI Widgets and Reactive App State Management for R Shiny**

[![License: MIT](https://img.shields.io/badge/License-MIT-blue.svg)](LICENSE)
[![R](https://img.shields.io/badge/R-%3E%3D%204.0-brightgreen.svg)]()
[![Shiny](https://img.shields.io/badge/Shiny-1.7%2B-blue.svg)]()

`BindableWidgets` provides a complete toolkit for managing, persisting, and synchronizing application state in R Shiny. It includes drop-in replacements for standard Shiny inputs (`numericInput2`, `textInput2`, `selectInput2`, `checkboxInput2`, `sliderInput2`), an interactive tabular sequencer (`bindableTableInput`) with multi-row grouping and repeats, and a unified state engine (`bind_all_settings`, `save_settings`, `load_settings`, `export_settings_handler`, `import_settings_upload`).

---

## The Problem

In non-trivial Shiny applications—such as instrument controllers, scientific pipelines, parameter optimizers, or multi-step wizard apps—managing state is notoriously challenging:
1. **Scattered State**: Standard Shiny inputs live independently in `input[[id]]`. Passing them to background tasks or business logic requires repetitive boilerplate.
2. **One-Way UI Updates**: When loading a saved preset or configuration from disk, you must manually write dozens of `updateNumericInput`, `updateTextInput`, etc.
3. **Tabular Step Sequencers**: Hardware actuation and automation workflows (e.g., linear actuators, syringe pumps, incubation heaters) require specifying loops and wait times. Standard table packages (`DT`, `rhandsontable`) do not natively support contiguous row grouping with repeat counters, drag-and-drop reordering of grouped units, or seamless two-way binding to reactive states.

## The Solution

`BindableWidgets` bridges this gap:
- **Drop-in Widgets**: Add a `'2'` to your input names (`numericInput2`, etc.) and provide optional `subgroups`.
- **Decoupled Binding (`bind`) & Validation (`validate`)**: Keep `bind = TRUE` for assay parameters synced into `settings`, or set `bind = FALSE` for instrument calibration inputs so they still get validation, tooltips, `updateOn = "blur"`, and `setWidgetState()` without entering saved presets.
- **Built-In Validation, Caching & Recovery**: Every widget can require `Enter`/`Tab`/focus-out (`updateOn = "blur"`), enforce bounds (`min`/`max`, open intervals like `">0"`, regex `pattern`, or custom `validate_fun`), automatically cache the last valid value across both browser DOM and Shiny session, pop a modal (`invalid_action = "modal"`), and invoke your `on_invalid` hook.
- **One-Line State Binding**: `bind_all_settings(session, input, settings)` creates continuous two-way synchronization between the UI and your central `reactiveValues()` container (or use `bind_validators(session, input)` standalone when no `settings` container is needed).
- **Validated Preset Loading**: `load_settings(session, settings, "config.json")` validates disk presets against your rules before updating `settings` or UI widgets.
- **Full JSON & RDS Persistence**: Clean serialization with audit metadata (timestamp, user, version).
- **Tabular Sequencer (`bindableTableInput`)**: Interactive table with cell editing, multi-row grouping, loop repeat counts, and `expand_protocol()` compiler.

---

## Installation

Install the package directly from GitHub:

```r
# Install devtools if not already installed
if (!requireNamespace("devtools", quietly = TRUE)) {
  install.packages("devtools")
}

devtools::install_github("jaywarrick/R-Package-BindableWidgets")
```

Or clone the repository locally and install:

```r
devtools::install("/path/to/R-Package-BindableWidgets")
```

---

## Quickstart: Application State Management

```r
library(shiny)
library(shinythemes)
library(BindableWidgets)

ui <- fluidPage(
  theme = shinytheme("spacelab"),
  titlePanel("Instrument Controller"),

  sidebarLayout(
    sidebarPanel(
      # Drop-in bindable inputs with subgroup tagging
      numericInput2("laser_power", "Laser Power (mW)", value = 50, min = 0, max = 100, subgroups = "optical"),
      sliderInput2("exposure_ms", "Exposure Time (ms)", min = 10, max = 500, value = 100, subgroups = "optical"),
      textInput2("sample_id", "Sample Name", value = "Plate_01", subgroups = "experiment"),
      selectInput2("filter_cube", "Filter Cube", choices = c("DAPI", "FITC", "Cy5"), subgroups = "optical"),
      checkboxInput2("save_raw", "Save Raw Images", value = TRUE, subgroups = "experiment"),

      hr(),
      actionButton("btn_save", "Save Preset", class = "btn-primary"),
      actionButton("btn_load", "Load Preset", class = "btn-default"),
      downloadButton("btn_export", "Export JSON")
    ),

    mainPanel(
      h4("Central Settings Container (Reactive State)"),
      verbatimTextOutput("state_preview")
    )
  )
)

server <- function(input, output, session) {
  # 1. Create a reactiveValues container
  settings <- reactiveValues()

  # 2. Wire two-way binding in one line
  bind_all_settings(session, input, settings)

  # Inspect live state
  output$state_preview <- renderPrint({
    rvsToList(settings)
  })

  # 3. Save state (JSON or RDS)
  observeEvent(input$btn_save, {
    save_settings(settings, file_path = "preset.json", format = "json")
  })

  # 4. Load state (UI inputs update automatically!)
  observeEvent(input$btn_load, {
    load_settings(session, settings, file_path = "preset.json")
  })

  # 5. Export via downloadHandler
  output$btn_export <- downloadHandler(
    filename = function() "settings.json",
    content = export_settings_handler(settings, format = "json")
  )
}

shinyApp(ui, server)
```

---

## Tabular Sequencer: `bindableTableInput`

The `bindableTableInput` widget provides a complete interface for building multi-step protocols with repeating cycles.

```r
# Define column schema
cols <- list(
  use = list(name = "Use", type = logical(0), default = TRUE),
  name = list(name = "Step Name", type = character(0), default = "Step"),
  position = list(name = "Position (%)", type = numeric(0), min = 0, max = 100, default = 0),
  speed = list(name = "Speed (%)", type = numeric(0), min = 1, max = 100, default = 100),
  hold = list(name = "Hold (s)", type = numeric(0), min = 0.1, default = 1.0)
)

# In UI:
bindableTableInput("magnet_steps", label = "Actuation Sequence", columns = cols, data = initial_dt)
```

### Features
1. **Cell Editing**: Click to edit names, toggles, and numeric parameters with validation constraints.
2. **Contiguous Row Grouping**: Click-drag or Shift+Click across rows, then click `Group & Repeat`. The widget creates a merged repeat cell with an inline cycle counter and ungroup (`✕`) button.
3. **Smart Drag-and-Drop Handles**: Grouped rows share a single, merged drag handle. Dragging a group moves the entire loop as an atomic block and prevents illegal insertions into the middle of another group.
4. **Logical Unit Alternating Shading**: Instead of alternating single rows, background shading alternates by logical execution block (`unit-shade-a` and `unit-shade-b`). If rows 2–5 are grouped, row 1 is shade A, rows 2–5 all share shade B, row 6 is shade A, and row 7 is shade B.
5. **Theme Inheritance**: Inherits typography, colors, and borders directly from whichever Shiny/Bootstrap theme is active (`spacelab`, `flatly`, `slate`, etc.).

### Unrolling into Sequential Tasks (`expand_protocol`)

Convert your compressed loop protocol into a linear execution queue:

```r
# Given a grouped protocol table with 10x repeats on steps 2 & 3:
expanded <- expand_protocol(input$magnet_steps, filter_active = TRUE)

# Output:
# execution_step  name                   position  speed  hold  cycle_index  total_cycles
#              1  Homing / Pre-position         0    100   1.0            1             1
#              2  Raise Magnet (Top)            0    100  10.0            1            10
#              3  Lower Magnet (Bottom)        90    100   5.0            1            10
#              4  Raise Magnet (Top)            0    100  10.0            2            10
#              5  Lower Magnet (Bottom)        90    100   5.0            2            10
#            ...  ...
```

---

## State Management Architecture (POP-Interface Pattern)

`BindableWidgets` was designed from real-world laboratory instrumentation (`POP-Interface`). Here is the recommended architecture pattern:

```
[ UI Inputs (numericInput2, table, etc.) ]
                   │
                   ▼  (User Interaction)
         [ bind_all_settings() ]
                   │
                   ▼  (Two-Way Sync)
     [ settings (reactiveValues) ] ──────────────► [ Background Hardware Tasks / Queues ]
                   ▲
                   │  (load_settings() / presets)
         [ Disk / Presets JSON ]
```

### Freezing UI During Runs

Use `setWidgetState()` to prevent user modification of parameters while hardware or tasks are executing:

```r
# When starting a protocol:
setWidgetState(enabled = FALSE)

# When task finishes or aborts:
setWidgetState(enabled = TRUE)
```

---

## Validation, Caching & Recovery Guide

Base Shiny widgets (`shiny::numericInput()`, `shiny::textInput()`) do **not** cache previous valid values—once an invalid value like `700` is submitted, `input$x` overwrites the prior value (`73`), and HTML `min`/`max` only constrains spinner buttons rather than typed numbers.

`BindableWidgets` solves this across two synchronized layers:
1. **Browser Client Gate (`bindable_inputs.js` + default `updateOn = "blur"` / `debounce_ms`):** Caches the last valid value (`data-bw-last-valid`) on the DOM element—updated **only** when a valid value passes, so repeated invalid edits never overwrite it. By default, `numericInput2()`, `textInput2()`, `bindableTableInput()`, and `validate_input()` use `updateOn = "blur"` (waiting for `Enter`, `Tab`, or focus-out so partial keystrokes like `"1"`, `"11"`, `"110"` never overwrite the cached previous value); pass `updateOn = "change"` or `debounce_ms` (e.g. `debounce_ms = 800`) to enable debounced live updates instead. Invalid declarative inputs (`700`, `110`, empty/`NA`, regex failures) are stopped **before** leaving the browser, restored to the cached value, and reported to the server to show your modal/hook.
2. **Server Validation Cache (`bind_validators()` / `bind_all_settings()`):** Caches `last_valid` per widget in `session$userData`, prevents rejected values from ever entering `settings`, runs custom R `validate_fun` closures and `load_settings()` file checks, restores both DOM + `settings`, pops the modal/toast, and triggers `on_invalid(info)`.

### Example 1: Modal Popup & Automatic Reset to Previous Valid Value (No `settings` Binding Needed)

```r
library(shiny)
library(BindableWidgets)

ui <- fluidPage(
  numericInput2(
    inputId = "block_temp",
    label = "Well Temperature (C)",
    value = 73.0,
    min = 0,
    max = 80,
    step = 0.1,
    bind = FALSE,            # Do not include in assay settings() / save_settings()
    updateOn = "blur",       # Commit only on Enter, Tab, or clicking outside the input
    fallback = 0,            # Used only if no prior valid value has been cached
    invalid_action = "modal",
    tooltip = "Allowed range: 0 - 80 C",
    help = "Press Enter or Tab to apply.",
    on_invalid = function(info) {
      message("Rejected ", info$raw_value, " for ", info$id, "; restored to ", info$reset_value)
    }
  ),
  verbatimTextOutput("safe_temp")
)

server <- function(input, output, session) {
  # Standalone validation (or call bind_all_settings(session, input, settings) if using settings)
  safe <- bind_validators(session, input)
  output$safe_temp <- renderPrint(safe$block_temp)
}

shinyApp(ui, server)
```

### Example 2: Custom `validate_fun` Forms, `"clamp"` Shorthand & Open Bounds

| `validate_fun` value | Meaning | Applies to |
| :--- | :--- | :--- |
| `NULL` (default) | Declarative bounds/regex only (`min`, `max`, `allow_na`, `allow_empty`, `pattern`, `choices`, `columns`) | All widgets |
| `"clamp"` | Built-in keyword shorthand; clamps numeric inputs/table columns to `min`/`max` using `eps` (or `step`) and sets `invalid_action = "clamp"` | `numericInput2()`, `sliderInput2()`, `bindableTableInput()` (table or per-column), `bw_rule()`, `validate_input()` |
| `bw_clamp(...)` / `bw_range(...)` | Helper factories returning clamping or strict open/closed range closures | Numeric / slider / table columns / `bw_rule()` |
| `bw_rule(...)` | Prebuilt declarative rule bundle | All `*Input2()` / `columns` / `validate_input()` |
| `function(x)` | Custom R validator returning `TRUE`, `FALSE` or `"error message"` (string rejection), `bw_adjusted(new_val, message = ...)` (rewrite value + optional toast if `notify_on_correction = TRUE`), or (numeric) a finite replacement number | All widgets (`x` is the coerced scalar input or edited table cell value) |

```r
# Open lower bound (> 0) up to 80 using shorthand clamping
numericInput2("flow_rate", "Flow Rate", value = 10, min = ">0", max = 80,
              step = 0.01, validate_fun = "clamp", notify_on_correction = TRUE)

# Discrete slider stops for open lower bound (> 0 to 5, step = 1, eps = 0.01)
# Generates uniform slider stops: c(0.01, 1, 2, 3, 4, 5)
sliderInput2("ratio_slider", "Ratio", value = 1, min = ">0", max = 5,
             step = 1, eps = 0.01, validate_fun = "clamp")

# Explicit non-uniform slider stops
sliderInput2("gain_steps", "Gain", value = 1, values = c(0.1, 0.5, 1, 2, 5, 10))

# Validated bindableTableInput with per-column rules & custom cell validate_fun
bindableTableInput(
  "protocol_steps",
  data = data.frame(name = c("Step 1", "Step 2"), position = c(0, 50), speed = c(10, 40)),
  columns = list(
    name     = list(type = "character", validate_fun = function(x) {
      s <- trimws(x)
      if (!nzchar(s)) return("Step name cannot be blank.")
      if (!identical(s, x)) return(bw_adjusted(s, "Trimmed whitespace."))
      TRUE
    }),
    position = list(type = "numeric", min = 0, max = 100),
    speed    = list(type = "numeric", validate_fun = bw_range(">0", 100))
  ),
  updateOn = "blur",
  notify_on_correction = TRUE,
  invalid_action = "modal"
)
```

### Example 3: Generic `validate_input()` Wrapper for Plain Shiny Widgets

If you already have a `shiny::numericInput()` or `shiny::textInput()`, wrap it with `validate_input()` (named `validate_input()` so it never masks `shiny::validate()`):

```r
validate_input(
  shiny::textInput("cartridge_id", "Cartridge ID", value = "CART-01"),
  trigger = "blur",
  allow_empty = FALSE,
  pattern = "^[A-Z0-9-]+$",
  invalid_action = "modal"
)
```

---

## Included Examples

Run the bundled example applications:

```r
# 1. Simple application state management
shiny::runApp(system.file("examples/01_simple_app", package = "BindableWidgets"))

# 2. Hardware protocol sequencer with table grouping and repeats
shiny::runApp(system.file("examples/02_protocol_sequencer", package = "BindableWidgets"))

# 3. Validation, blur commit, clamping, and modal reset demo
shiny::runApp(system.file("examples/03_validation_demo", package = "BindableWidgets"))
```

---

## API Summary

| Category | Function | Description |
| :--- | :--- | :--- |
| **Widgets** | `numericInput2()` | Bindable & validated numeric input (`bind`, `validate`, `updateOn`, tooltips/hints) |
| | `textInput2()` | Bindable & validated text input (`pattern`, `allow_empty`, `updateOn`) |
| | `selectInput2()` | Bindable select / multi-select input |
| | `checkboxInput2()` | Bindable boolean checkbox |
| | `sliderInput2()` | Bindable slider / range slider supporting open bounds & custom `values` stops |
| | `validate_input()` | Generic wrapper adding validation & blur triggers to plain Shiny widgets |
| | `bindableTableInput()` | Interactive tabular sequencer with column/repeat validation, blur commit, and tooltips |
| | `updateBindableTableInput()` | Push updated data.table to the client table widget |
| **Validation & Rules** | `bind_validators()` | Standalone server validation with `last_valid` caching and modal recovery |
| | `bw_rule()` | Construct declarative rule specs |
| | `bw_clamp()` / `clamp_value()` | Clamping validator factory & helper supporting closed/open bounds (`">0"`) |
| | `bw_range()` / `bw_adjusted()` | Strict open/closed range helper & adjusted return wrapper |
| | `validate_value()` / `validate_settings()` | Single-value and batch pre-flight validation against registered rules |
| **State Management** | `bind_all_settings()` | Two-way binding (`bind = TRUE`) + validation (`validate = TRUE`) |
| | `save_settings()` | Serializes state to RDS or JSON with metadata |
| | `load_settings()` | Deserializes state and updates reactiveValues + UI |
| | `export_settings_handler()` | Prepares download handler for settings export |
| | `import_settings_upload()` | Imports settings from Shiny `fileInput` |
| | `rvsToList()` | Recursively converts reactive values to pure R lists |
| | `setWidgetState()` | Enables or disables registered inputs |
| **Protocol Sequencing** | `expand_protocol()` | Unrolls grouped sequences into linear execution steps |
| | `normalize_bindable_table_data()` | Validates tracking columns (`_step_id`, `_group_id`, `_repeats`) |
| | `coerce_bindable_table_payload()` | Converts client JSON payload to strict `data.table` |

---

## License

MIT © Jay Warrick / Salus Team

