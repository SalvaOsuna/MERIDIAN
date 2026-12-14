# =============================================================================
# MERIDIAN — Module 1: Data Upload & Validation
# Shiny module for file upload, column mapping, design detection, data preview
# =============================================================================


# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------
mod_data_upload_ui <- function(id) {
  ns <- shiny::NS(id)
  csv_separator <- function(upload, id, label) {
    shiny::conditionalPanel(
      condition = paste0("output.", upload, "_csv"),
      ns = ns,
      shiny::selectInput(ns(id), label, choices = c(
        "Comma (,)" = ",", "Semicolon (;)" = ";", "Tab" = "\t", "Space" = " "
      ))
    )
  }

  bslib::layout_sidebar(
    fillable = FALSE,
    # ---- Sidebar: Inputs ----
    sidebar = bslib::sidebar(
      width = 320,
      title = shiny::tagList(
        shiny::icon("upload"),
        LABELS$m1_title
      ),

      # File upload
      shiny::fileInput(
        ns("file_upload"),
        label = "Phenotypic Data (Required)",
        accept = c(".csv", ".xlsx", ".xls"),
        placeholder = LABELS$m1_upload_hint
      ),

      shiny::fileInput(
        ns("file_env_upload"),
        label = "Environmental Covariates (Optional)",
        accept = c(".csv", ".xlsx", ".xls"),
        placeholder = "e.g., example_envdata.csv"
      ),

      # Keep separator controls available even when CSV parsing initially fails.
      csv_separator("file_upload", "csv_sep", LABELS$m1_separator),
      csv_separator("file_env_upload", "csv_sep_env", "Environmental Data Separator"),

      shiny::checkboxInput(ns("header"), LABELS$m1_header, value = TRUE),

      shiny::tags$hr(),
      shiny::tags$h6(shiny::icon("sliders-h"), " Experimental Design"),
      shiny::selectInput(
        ns("design_manual"),
        "Design Selection",
        choices = c(
          "Auto-detect" = "Auto",
          "RCBD" = "RCBD",
          "Alpha-Lattice" = "Alpha-Lattice",
          "Augmented" = "Augmented",
          "Unbalanced" = "Unbalanced"
        ),
        selected = "Auto"
      ),
      shiny::conditionalPanel(
        condition = "input.design_manual === 'Augmented' || (input.design_manual === 'Auto' && output.design_type === 'Augmented')",
        ns = ns,
        shinyWidgets::pickerInput(
          ns("aug_checks"),
          "Control Checks (Genotypes)",
          choices = NULL,
          multiple = TRUE,
          options = list(
            `actions-box` = TRUE,
            `live-search` = TRUE,
            `selected-text-format` = "count > 3",
            `count-selected-text` = "{0} checks selected"
          )
        )
      ),

      shiny::tags$hr(),

      # Column mapping
      shiny::tags$h6(
        shiny::icon("columns"), " Column Mapping",
        shiny::tags$span(
          class = "info-tooltip",
          title = "Map your data columns to the expected roles. Auto-detection is attempted based on column names.",
          "?"
        )
      ),

      shiny::selectInput(ns("col_gen"),   LABELS$m1_select_gen,   choices = NULL),
      shiny::selectInput(ns("col_env"),   LABELS$m1_select_env,   choices = NULL),
      shiny::selectInput(ns("col_rep"),   LABELS$m1_select_rep,   choices = NULL),
      shiny::selectInput(ns("col_block"), LABELS$m1_select_block, choices = NULL),
      shiny::selectInput(ns("col_row"),   LABELS$m1_select_row,   choices = NULL),
      shiny::selectInput(ns("col_col"),   LABELS$m1_select_col,   choices = NULL),
      shiny::selectInput(ns("col_pheno_flowering"), "Days to Flowering (Optional)", choices = NULL),
      shiny::selectInput(ns("col_pheno_maturity"),  "Days to Maturity (Optional)",  choices = NULL),

      shinyWidgets::pickerInput(
        ns("col_traits"),
        LABELS$m1_select_traits,
        choices  = NULL,
        multiple = TRUE,
        options  = list(
          `actions-box`   = TRUE,
          `live-search`   = TRUE,
          `selected-text-format` = "count > 3",
          `count-selected-text`  = "{0} traits selected"
        )
      ),

      shiny::tags$hr(),

      # Download example
      shiny::downloadButton(
        ns("download_example"),
        LABELS$m1_download_ex,
        class = "btn-outline-primary btn-sm w-100"
      )
    ),

    # ---- Main Panel: Outputs ----
    shiny::tags$section(
      class = "meridian-dashboard-intro",
      shiny::tags$div(
        class = "meridian-intro-copy",
        shiny::tags$span(class = "meridian-eyebrow", "Trial Overview"),
        shiny::tags$h1("Plant phenotype workspace"),
        shiny::tags$p(
          "Load a MET dataset, map the experimental design, and move from raw trial records ",
          "to trait summaries, field maps, stability models, and report-ready outputs."
        ),
        shiny::tags$div(
          class = "meridian-chip-row",
          shiny::tags$span(shiny::icon("seedling"), " Phenotype traits"),
          shiny::tags$span(shiny::icon("map"), " Field layout"),
          shiny::tags$span(shiny::icon("chart-line"), " Model outputs")
        )
      )
    ),

    # Row 1: Value boxes
    bslib::layout_column_wrap(
      width = 1 / 4,
      fill  = FALSE,
      bslib::value_box(
        title = "Observations",
        value = shiny::textOutput(ns("n_obs")),
        showcase = shiny::icon("table"),
        theme = "primary"
      ),
      bslib::value_box(
        title = "Genotypes",
        value = shiny::textOutput(ns("n_gen")),
        showcase = shiny::icon("dna"),
        theme = "success"
      ),
      bslib::value_box(
        title = "Environments",
        value = shiny::textOutput(ns("n_env")),
        showcase = shiny::icon("globe"),
        theme = "info"
      ),
      bslib::value_box(
        title = LABELS$m1_design,
        value = shiny::textOutput(ns("design_type")),
        showcase = shiny::icon("th-large"),
        theme = "warning"
      )
    ),

    # Row 2: Data preview
    bslib::navset_card_tab(
      full_screen = TRUE,
      bslib::nav_panel(
        "Phenotypic Data",
        shiny::tagList(shiny::icon("table-list"), " ", LABELS$m1_preview),
        shiny::div(style = "min-height: 420px;",
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("data_table")),
            type  = 6,
            color = "#2c7a51"
          )
        )
      ),
      bslib::nav_panel(
        "Environmental Data",
        shiny::tags$p("Optional. Fetching weather sends site coordinates and date ranges to NASA POWER. ",
                      "Uploaded covariates are used until you request weather."),
        shiny::actionButton(ns("fetch_weather"), "Fetch NASA POWER weather",
                            icon = shiny::icon("cloud-sun"), class = "btn-outline-primary mb-2"),
        shiny::textOutput(ns("weather_status")),
        shiny::div(style = "min-height: 420px;",
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("env_data_table")),
            type  = 6,
            color = "#2c7a51"
          )
        )
      )
    ),

    # Row 3: Missing values + Design details
    bslib::layout_column_wrap(
      width = 1 / 2,
      fill  = FALSE,
      # Missing value summary
      bslib::card(
        bslib::card_header(
          shiny::tagList(shiny::icon("exclamation-triangle"), " ", LABELS$m1_missing)
        ),
        full_screen = TRUE,
        style = "min-height: 280px;",
        DT::dataTableOutput(ns("missing_table"))
      ),
      # Design description
      bslib::card(
        bslib::card_header(
          shiny::tagList(shiny::icon("info-circle"), " Design Details")
        ),
        full_screen = TRUE,
        style = "min-height: 280px;",
        shiny::uiOutput(ns("design_details")),
        shiny::uiOutput(ns("validation_messages"))
      )
    ),

    # Row 4: Descriptive summaries in tabs
    bslib::navset_card_tab(
      title = "Descriptive Statistics",
      full_screen = TRUE,
      bslib::nav_panel(
        LABELS$m1_summary_env,
        shiny::div(style = "min-height: 350px;",
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("summary_env_table")),
            type = 6, color = "#2c7a51"
          )
        )
      ),
      bslib::nav_panel(
        LABELS$m1_summary_gen,
        shiny::div(style = "min-height: 350px;",
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("summary_gen_table")),
            type = 6, color = "#2c7a51"
          )
        )
      ),
      bslib::nav_panel(
        "Quick Visualization",
        shiny::div(style = "min-height: 350px;",
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("quick_boxplot"), height = "400px"),
            type = 6, color = "#2c7a51"
          )
        )
      )
    )
  )
}


# ---------------------------------------------------------------------------
# Server
# ---------------------------------------------------------------------------
mod_data_upload_server <- function(id) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    is_csv <- function(file) !is.null(file) && tolower(tools::file_ext(file$name)) == "csv"
    output$file_upload_csv <- shiny::reactive(is_csv(input$file_upload))
    output$file_env_upload_csv <- shiny::reactive(is_csv(input$file_env_upload))
    shiny::outputOptions(output, "file_upload_csv", suspendWhenHidden = FALSE)
    shiny::outputOptions(output, "file_env_upload_csv", suspendWhenHidden = FALSE)
    example_loaded <- shiny::reactiveVal(FALSE)
    read_source <- function(upload, sep, example, use_example, label) {
      tryCatch({
        if (!is.null(upload)) {
          read_met_file(upload$datapath, sep, input$header, upload$name)
        } else if (use_example) {
          read_met_file(app_sys("extdata", example))
        }
      }, error = function(e) {
        shiny::showNotification(paste("Error reading", label, "data:", conditionMessage(e)),
                                type = "error", duration = 10)
        NULL
      })
    }
    source_data <- shiny::reactive({
      read_source(input$file_upload, input$csv_sep, "example_phenotypic.csv",
                  example_loaded(), "phenotypic")
    })
    data_edits <- shiny::reactiveVal(NULL)
    shiny::observeEvent(source_data(), data_edits(NULL), ignoreNULL = FALSE, priority = 100)
    raw_data <- shiny::reactive(data_edits() %||% source_data())
    raw_env_data <- shiny::reactive({
      read_source(input$file_env_upload, input$csv_sep_env, "example_envdata.csv",
                  example_loaded() && is.null(input$file_upload), "environmental")
    })

    validated_env <- shiny::reactive({
      env <- raw_env_data()
      if (is.null(env)) return(NULL)
      check <- validate_environmental_data(env)
      for (msg in check$errors) shiny::showNotification(msg, type = "error", duration = 10)
      for (msg in check$warnings) shiny::showNotification(msg, type = "warning", duration = 8)
      if (check$valid) env else NULL
    })

    # The request is keyed only by the environmental file and relevant stage means.
    weather_inputs <- shiny::reactive({
      env <- validated_env()
      if (is.null(env) || anyNA(environment_columns(env))) return(NULL)
      stage_means <- function(column) {
        if (!length(column) || !nzchar(column)) return(NULL)
        df <- raw_data()
        key <- input$col_env
        if (!length(key) || !all(c(key, column) %in% names(df)) || !is.numeric(df[[column]])) return(NULL)
        values <- tapply(df[[column]], df[[key]], mean, na.rm = TRUE)
        stats::setNames(as.numeric(values), names(values))
      }
      list(env_data = env, dtf_means = stage_means(input$col_pheno_flowering),
           dtm_means = stage_means(input$col_pheno_maturity))
    })
    weather_result <- shiny::reactiveVal(NULL)
    shiny::observeEvent(input$fetch_weather, {
      args <- weather_inputs()
      if (is.null(args)) {
        shiny::showNotification("Supply an environment, latitude, longitude, planting date and harvest date column.",
                                type = "warning")
        return()
      }
      tryCatch({
        result <- shiny::withProgress(message = "Fetching NASA POWER daily weather...", value = 0, {
          do.call(process_environmental_covariates, c(args, list(session = session)))
        })
        weather_result(list(inputs = args, data = result))
      }, error = function(e) {
        weather_result(NULL)
        shiny::showNotification(paste("Using uploaded covariates.", conditionMessage(e)),
                                type = "warning", duration = 10)
      })
    })
    weather_current <- shiny::reactive({
      result <- weather_result()
      !is.null(result) && identical(result$inputs, weather_inputs())
    })
    processed_env_data <- shiny::reactive({
      if (weather_current()) weather_result()$data else validated_env()
    })
    output$weather_status <- shiny::renderText({
      if (weather_current()) return("Using NASA POWER weather for the current inputs.")
      if (is.null(validated_env())) return("Load the example or upload environmental data to see a preview.")
      if (!is.null(weather_result())) return("Inputs changed. Fetch weather again to update the indices.")
      "Using the original environmental data."
    })

    shiny::observeEvent(source_data(), {
      req(source_data())
      df <- source_data()
      col_names <- names(df)
      detected <- auto_detect_columns(col_names)

      required <- c(col_gen = "genotype", col_env = "environment", col_rep = "rep")
      for (position in seq_along(required)) {
        role <- required[[position]]
        shiny::updateSelectInput(session, names(required)[position], choices = col_names,
          selected = detected[[role]] %||% col_names[min(position, length(col_names))])
      }
      optional <- c(col_block = "block", col_row = "row", col_col = "col",
                    col_pheno_flowering = "flowering", col_pheno_maturity = "maturity")
      for (id in names(optional)) {
        shiny::updateSelectInput(session, id, choices = c("(none)" = "", col_names),
                                 selected = detected[[optional[[id]]]] %||% "")
      }

      # Detect numeric columns for traits
      numeric_cols <- col_names[sapply(df, is.numeric)]
      # Remove already-mapped columns from trait candidates
      mapped <- c(detected$genotype, detected$environment,
                  detected$rep, detected$block, detected$row, detected$col)
      trait_candidates <- setdiff(numeric_cols, mapped)

      shinyWidgets::updatePickerInput(session, "col_traits",
        choices  = numeric_cols,
        selected = trait_candidates
      )

      shiny::showNotification(
        paste0("\u2705 Data loaded: ", nrow(df), " rows \u00D7 ", ncol(df), " columns"),
        type = "message", duration = 5
      )
    })

    # Recompute suggested checks only when the design or identifiers change.
    shiny::observeEvent(
      list(source_data(), input$col_gen, input$col_env, input$col_rep, input$col_block, input$design_manual),
      {
        req(raw_data(), input$col_gen)
        df <- raw_data()
        if (!input$col_gen %in% names(df)) return(NULL)

        gen_vals <- sort(unique(as.character(df[[input$col_gen]])))
        gen_vals <- gen_vals[!is.na(gen_vals) & nzchar(gen_vals)]
        if (length(gen_vals) == 0) return(NULL)

        detected_aug_checks <- character(0)
        design_sel <- input$design_manual %||% "Auto"
        if (design_sel %in% c("Auto", "Augmented") && length(input$col_env) &&
            input$col_env %in% names(df)) {
          counts <- table(df[[input$col_gen]], df[[input$col_env]])
          replicated <- rowSums(counts > 1L) > 0L
          if (!all(replicated)) detected_aug_checks <- rownames(counts)[replicated]
        }
        shinyWidgets::updatePickerInput(
          session, "aug_checks",
          choices = gen_vals,
          selected = detected_aug_checks
        )
      },
      ignoreInit = FALSE
    )

    # ---- Reactive: Validated data bundle ----
    data_bundle <- shiny::reactive({
      req(raw_data())
      df <- raw_data()

      gen_col   <- input$col_gen
      env_col   <- input$col_env
      rep_col   <- input$col_rep
      block_col <- if (is.null(input$col_block) || input$col_block == "") NULL else input$col_block
      row_col   <- if (is.null(input$col_row) || input$col_row == "") NULL else input$col_row
      col_col   <- if (is.null(input$col_col) || input$col_col == "") NULL else input$col_col
      traits    <- input$col_traits

      # Validate
      validation <- validate_met_data(df, gen_col, env_col, rep_col, traits, block_col)

      # Detect design
      selected_design <- input$design_manual %||% "Auto"

      design <- if (!identical(selected_design, "Auto")) {
        list(
          design = selected_design,
          description = paste0(
            selected_design, " selected manually by user."
          ),
          icon = "sliders-h",
          source = "Manual"
        )
      } else {
        detected_design <- detect_design(df, gen_col, env_col, rep_col, block_col)
        detected_design$source <- "Auto"
        detected_design
      }

      aug_checks <- character(0)
      if (identical(design$design, "Augmented") && length(gen_col) && gen_col %in% names(df)) {
        aug_checks <- intersect(input$aug_checks %||% character(0), unique(as.character(df[[gen_col]])))
      }

      bundle <- list(
        data       = df,
        gen_col    = gen_col,
        env_col    = env_col,
        rep_col    = rep_col,
        block_col  = block_col,
        row_col    = row_col,
        col_col    = col_col,
        traits     = traits,
        col_pheno_flowering = if (is.null(input$col_pheno_flowering) || input$col_pheno_flowering == "") NULL else input$col_pheno_flowering,
        col_pheno_maturity  = if (is.null(input$col_pheno_maturity) || input$col_pheno_maturity == "") NULL else input$col_pheno_maturity,
        design     = design,
        augmented_checks = aug_checks,
        validation = validation,
        env_data   = processed_env_data()
      )
      bundle$signature <- make_dataset_signature(bundle)
      bundle
    })
    # ---- Outputs: Value boxes ----
    output$n_obs <- shiny::renderText({
      req(raw_data())
      format(nrow(raw_data()), big.mark = ",")
    })

    output$n_gen <- shiny::renderText({
      req(raw_data(), input$col_gen)
      format(dplyr::n_distinct(raw_data()[[input$col_gen]]), big.mark = ",")
    })

    output$n_env <- shiny::renderText({
      req(raw_data(), input$col_env)
      format(dplyr::n_distinct(raw_data()[[input$col_env]]), big.mark = ",")
    })

    output$design_type <- shiny::renderText({
      req(data_bundle())
      data_bundle()$design$design
    })

    preview <- function(data) {
      DT::datatable(req(data), rownames = FALSE, class = "compact stripe hover",
                    options = list(pageLength = 15, scrollX = TRUE, dom = "lfrtip"))
    }
    output$data_table <- DT::renderDataTable(preview(raw_data()))
    output$env_data_table <- DT::renderDataTable(preview(processed_env_data()))

    # ---- Output: Missing value summary ----
    output$missing_table <- DT::renderDataTable({
      req(raw_data())
      missing_df <- compute_missing_summary(raw_data())
      # Only show columns with missing values, or all if none
      if (any(missing_df$N_Missing > 0)) {
        missing_df <- missing_df |> dplyr::filter(N_Missing > 0)
      }
      DT::datatable(
        missing_df,
        options  = list(pageLength = 10, dom = "t", scrollX = TRUE),
        class    = "compact stripe",
        rownames = FALSE
      ) |>
        DT::formatStyle(
          "N_Missing",
          backgroundColor = DT::styleInterval(c(0, 5), c("#e8f5e9", "#fff9c4", "#ffebee"))
        )
    })


    # ---- Output: Design details ----
    output$design_details <- shiny::renderUI({
      req(data_bundle())
      design <- data_bundle()$design
      checks <- data_bundle()$augmented_checks %||% character(0)

      badge_class <- switch(tolower(design$design),
        "rcbd"        = "badge-rcbd",
        "alpha-lattice" = "badge-alpha",
        "augmented"   = "badge-augmented",
        "badge-unknown"
      )

      shiny::tagList(
        shiny::tags$p(
          shiny::tags$span(class = paste("badge badge-design", badge_class),
                           design$design),
          shiny::tags$span(
            style = "margin-left: 8px; color: #666; font-size: 0.8rem;",
            paste0("(", design$source %||% "Auto", ")")
          ),
          style = "margin-bottom: 0.5rem;"
        ),
        shiny::tags$p(design$description, style = "font-size: 0.9rem; color: #555;"),
        if (identical(design$design, "Augmented")) {
          shiny::tags$p(
            paste0("Selected check genotypes: ", length(checks),
                   if (length(checks) > 0) paste0(" (", paste(utils::head(checks, 8), collapse = ", "),
                                                if (length(checks) > 8) ", ..." else "", ")") else ""),
            style = "font-size: 0.85rem; color: #444;"
          )
        }
      )
    })

    # ---- Output: Validation messages ----
    output$validation_messages <- shiny::renderUI({
      req(data_bundle())
      db <- data_bundle()
      v <- db$validation

      msgs <- shiny::tagList()

      if (length(v$errors) > 0) {
        msgs <- shiny::tagList(msgs, lapply(v$errors, function(e) {
          shiny::tags$div(
            class = "alert alert-danger py-1 px-2 mb-1",
            style = "font-size: 0.85rem;",
            shiny::icon("times-circle"), " ", e
          )
        }))
      }

      if (length(v$warnings) > 0) {
        msgs <- shiny::tagList(msgs, lapply(v$warnings, function(w) {
          shiny::tags$div(
            class = "alert alert-warning py-1 px-2 mb-1",
            style = "font-size: 0.85rem;",
            shiny::icon("exclamation-triangle"), " ", w
          )
        }))
      }

      if (v$valid && length(v$warnings) == 0) {
        msgs <- shiny::tags$div(
          class = "alert alert-success py-1 px-2",
          style = "font-size: 0.85rem;",
          shiny::icon("check-circle"), " All validations passed."
        )
      }

      # Augmented-design specific validation
      if (db$design$design == "Augmented" &&
          length(db$augmented_checks %||% character(0)) == 0) {
        msgs <- shiny::tagList(
          msgs,
          shiny::tags$div(
            class = "alert alert-warning py-1 px-2 mb-1",
            style = "font-size: 0.85rem;",
            shiny::icon("exclamation-triangle"),
            " Augmented design selected but no control checks were selected."
          )
        )
      }

      msgs
    })

    # ---- Output: Summary by Environment ----
    output$summary_env_table <- DT::renderDataTable({
      req(data_bundle())
      db <- data_bundle()
      req(db$validation$valid)

      summary_df <- descriptive_summary(db$data, db$env_col, db$traits)

      DT::datatable(
        summary_df,
        options  = list(pageLength = 20, scrollX = TRUE, dom = "lfrtip"),
        class    = "compact stripe hover",
        rownames = FALSE
      ) |>
        DT::formatRound(c("Mean", "SD", "Min", "Max", "CV_pct"), digits = 2)
    })

    # ---- Output: Summary by Genotype ----
    output$summary_gen_table <- DT::renderDataTable({
      req(data_bundle())
      db <- data_bundle()
      req(db$validation$valid)

      summary_df <- descriptive_summary(db$data, db$gen_col, db$traits)

      DT::datatable(
        summary_df,
        options  = list(pageLength = 20, scrollX = TRUE, dom = "lfrtip"),
        class    = "compact stripe hover",
        rownames = FALSE
      ) |>
        DT::formatRound(c("Mean", "SD", "Min", "Max", "CV_pct"), digits = 2)
    })

    # ---- Output: Quick boxplot ----
    output$quick_boxplot <- plotly::renderPlotly({
      req(data_bundle())
      db <- data_bundle()
      req(db$validation$valid)

      trait <- db$traits[1]
      p <- plot_boxplots(db$data, trait, db$env_col, db$env_col, show_points = TRUE)
      plotly::ggplotly(p, tooltip = c("x", "y")) |>
        meridian_plotly_layout(
          margin = list(b = 80),
          legend = list(orientation = "h", y = -0.2)
        )
    })

    # ---- Download: Example dataset ----
    output$download_example <- shiny::downloadHandler(
      filename = function() "example_phenotypic.csv",
      content  = function(file) {
        file.copy(app_sys("extdata", "example_phenotypic.csv"), file)
      }
    )

    # ---- Public: Load example data (called from app.R) ----
    load_example <- function() {
      example_loaded(TRUE)
    }

    # Return reactive data bundle + load_example function
    list(
      raw_data     = raw_data,
      data_bundle  = data_bundle,
      load_example = load_example,
      exclude_values = function(rows, trait) {
        d <- raw_data()
        if (!trait %in% names(d) || !is.numeric(d[[trait]])) stop("Select a numeric trait.")
        if (length(rows)) { d[[trait]][rows] <- NA_real_; data_edits(d) }
        invisible(NULL)
      },
      restore_values = function() data_edits(NULL)
    )
  })
}

#' Validate environmental covariates dataset
#' @param env_df Data frame
#' @return List of errors and warnings
#' @noRd
validate_environmental_data <- function(env_df) {
  errors <- character(0)
  warnings <- character(0)

  if (is.null(env_df) || nrow(env_df) == 0) {
    return(list(valid = FALSE, errors = "Environmental data is empty.", warnings = warnings))
  }

  col_names <- names(env_df)
  keys <- environment_columns(env_df)
  env_col <- keys[["env"]]
  lat_col <- keys[["lat"]]
  lon_col <- keys[["lon"]]
  if (is.na(env_col)) {
    return(list(valid = FALSE, errors = "An 'Environment' column is required.", warnings = warnings))
  }
  tryCatch(validate_covariate_keys(env_df, env_col), error = function(e) {
    errors <<- c(errors, conditionMessage(e))
  })

  has_gps_dates <- !anyNA(keys)
  if (!has_gps_dates) {
    num_cols <- col_names[sapply(env_df, is.numeric)]
    num_cols <- setdiff(num_cols, c(env_col, lat_col, lon_col))
    if (length(num_cols) == 0) {
      errors <- c(errors, "Environmental data must either contain all five geolocational columns (Environment, Latitude, Longitude, PlantingDate, HarvestDate) or pre-computed numeric covariates.")
    } else {
      warnings <- c(warnings, "Missing Latitude, Longitude, PlantingDate, or HarvestDate. Online weather retrieval via NASA POWER is disabled; relying on pre-computed covariates.")
    }
  } else {
    lats <- suppressWarnings(as.numeric(as.character(env_df[[lat_col]])))
    lons <- suppressWarnings(as.numeric(as.character(env_df[[lon_col]])))
    if (any(is.na(lats)) || any(lats < -90) || any(lats > 90)) {
      errors <- c(errors, "Latitude values must be numeric and between -90 and 90.")
    }
    if (any(is.na(lons)) || any(lons < -180) || any(lons > 180)) {
      errors <- c(errors, "Longitude values must be numeric and between -180 and 180.")
    }

    p_dates <- parse_date_robustly(env_df[[keys[["planting"]]]])
    harvest <- env_df[[keys[["harvest"]]]]
    h_dates <- parse_date_robustly(harvest)
    if (anyNA(p_dates)) errors <- c(errors, "PlantingDate contains invalid or missing dates.")
    missing <- is.na(harvest) | !nzchar(trimws(as.character(harvest)))
    if (any(is.na(h_dates) & !missing)) errors <- c(errors, "HarvestDate contains invalid dates.")
    if (any(h_dates <= p_dates, na.rm = TRUE)) errors <- c(errors, "HarvestDate must be strictly after PlantingDate.")
    if (any(missing)) {
      warnings <- c(warnings, sprintf(
        "Environments with missing HarvestDate values (%s) will use %d days from planting for weather requests.",
        paste(env_df[[env_col]][missing], collapse = ", "), crop_duration(p_dates, h_dates)))
    }
  }

  list(
    valid = length(errors) == 0,
    errors = errors,
    warnings = warnings
  )
}
