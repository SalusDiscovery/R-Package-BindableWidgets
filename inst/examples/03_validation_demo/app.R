library(shiny)
library(BindableWidgets)

ui <- fluidPage(
  titlePanel("BindableWidgets: Validation, Caching & Safe Recovery Demo"),

  sidebarLayout(
    sidebarPanel(
      h4("1. Strict Heater Safety (Modal + Cache Revert)"),
      numericInput2(
        "heater_temp",
        "Heater Target (C)",
        value = 70.0,
        min = 0,
        max = 80,
        step = 0.5,
        updateOn = "blur",
        fallback = 0,
        invalid_action = "modal",
        tooltip = "Commits only on Enter, Tab, or click-away (0-80 C).",
        help = "Try typing 700 and pressing Enter/Tab to trigger modal & reset to last valid.",
        on_invalid = function(info) {
          message(sprintf("[Demo Log] Rejected %s='%s'; restored to '%s'",
                          info$id, as.character(info$raw_value), as.character(info$reset_value)))
        }
      ),

      hr(),
      h4("2. Clamped Input (validate_fun = \"clamp\")"),
      numericInput2(
        "exposure_ms",
        "Camera Exposure (ms)",
        value = 150,
        min = ">0",
        max = 1000,
        step = 10,
        eps = 1,
        updateOn = "blur",
        validate_fun = "clamp",
        notify_on_correction = TRUE,
        help = "Values <= 0 or > 1000 are automatically clamped instead of rejected."
      ),
      sliderInput2(
        "gain_stop",
        "Gain Stop (>0..5, step 1, eps 0.01)",
        value = 1,
        min = ">0",
        max = 5,
        step = 1,
        eps = 0.01,
        validate_fun = "clamp"
      ),

      hr(),
      h4("3. Unbound Calibration Input (bind = FALSE)"),
      numericInput2(
        "optical_center_x",
        "Optical Center X [px]",
        value = 980,
        min = 0,
        max = 1920,
        bind = FALSE,
        updateOn = "blur",
        invalid_action = "notify",
        help = "Validated, but omitted from settings() / saved assay presets."
      ),

      hr(),
      h4("4. Generic validate_input() Wrapper"),
      validate_input(
        shiny::textInput("sample_id", "Sample ID (A-Z, 0-9, _ or -)", value = "SAMPLE_01"),
        trigger = "blur",
        allow_empty = FALSE,
        pattern = "^[A-Za-z0-9_-]+$",
        invalid_action = "modal"
      )
    ),

    mainPanel(
      h4("Bound Assay Settings (bind = TRUE only)"),
      verbatimTextOutput("bound_preview"),
      h4("Last Validation Event"),
      verbatimTextOutput("event_log")
    )
  )
)

server <- function(input, output, session) {
  settings <- reactiveValues()
  last_event <- reactiveVal("No validation rejections yet.")

  bind_all_settings(
    session, input, settings,
    on_invalid = function(info) {
      last_event(sprintf("[%s] %s: rejected '%s', restored '%s' (%s)",
                         info$source, info$id, as.character(info$raw_value),
                         as.character(info$reset_value), info$message))
    }
  )

  output$bound_preview <- renderPrint({
    rvsToList(settings)
  })

  output$event_log <- renderText({
    last_event()
  })
}

shinyApp(ui, server)
