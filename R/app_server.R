#' MERIDIAN application server
#'
#' @param input,output,session Internal Shiny objects.
#' @keywords internal
#' @noRd
app_server <- function(input, output, session) {
  report_registry <- shiny::reactiveValues()

  shiny::showModal(shiny::modalDialog(
    title = shiny::tags$div(
      class = "meridian-modal-title",
      shiny::tags$img(src = "assets/logo.png", height = "40px", alt = ""),
      shiny::tags$span("Welcome to MERIDIAN")
    ),
    shiny::tags$div(
      class = "meridian-welcome",
      shiny::tags$p(
        "Analyze multi-environment trial data from upload to exploratory summaries, ",
        "variance components, spatial trends, stability models, and reports."
      ),
      bslib::layout_column_wrap(
        width = 1 / 2,
        fill = FALSE,
        shiny::actionButton(
          "btn_load_example",
          shiny::tags$span(shiny::icon("seedling"), " Load Example Data"),
          class = "btn btn-success btn-lg w-100"
        ),
        shiny::actionButton(
          "btn_upload_own",
          shiny::tags$span(shiny::icon("upload"), " Upload My Data"),
          class = "btn btn-outline-primary btn-lg w-100"
        )
      ),
      shiny::tags$p(
        class = "meridian-welcome-note",
        "Example: 20 genotypes x 5 environments x 3 reps (RCBD) with 4 traits"
      )
    ),
    footer = NULL,
    size = "m",
    easyClose = TRUE
  ))

  data_result <- mod_data_upload_server("data")

  mod_eda_server("eda", data_result, report_registry = report_registry)

  mod_anova_server("anova", data_result, report_registry = report_registry)

  mod_stability_server("stability", data_result, report_registry = report_registry)

  mod_adaptation_server("adaptation", data_result, report_registry = report_registry)

  mod_spatial_server("spatial", data_result, report_registry = report_registry)

  mod_reports_server("reports", data_result, plot_registry = report_registry)

  previous_dataset_signature <- shiny::reactiveVal(NULL)
  shiny::observeEvent(data_result$data_bundle(), {
    sig <- bundle_signature(data_result$data_bundle())
    old <- previous_dataset_signature()
    if (!is.null(old) && !identical(old, sig) && length(get_report_registry_items(report_registry))) {
      clear_report_registry(report_registry, "all")
      shiny::showNotification(
        "Saved items cleared because the trial data or settings changed.",
        type = "message", duration = 5
      )
    }
    previous_dataset_signature(sig)
  }, ignoreInit = FALSE)

  shiny::observeEvent(input$btn_load_example, {
    shiny::removeModal()
    data_result$load_example()
  })

  shiny::observeEvent(input$btn_upload_own, {
    shiny::removeModal()
  })

  shiny::observeEvent(input$main_navbar, {
    data_tabs <- c("tab_eda", "tab_anova", "tab_stability", "tab_adaptation", "tab_spatial", "tab_reports")
    if (input$main_navbar %in% data_tabs) {
      if (is.null(data_result$raw_data())) {
        shiny::showNotification(
          LABELS$no_data_warning,
          type = "warning", duration = 5
        )
      }
    }
  })
}
