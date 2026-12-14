# =============================================================================
# MERIDIAN — Module 4: Stability Analysis
# Native AMMI (ammi.R + ammi_plots.R), GGE (metan), native fast Eberhart-Russell,
# Wricke, Shukla, Combined rankings
# =============================================================================


# ---------------------------------------------------------------------------
# UI
# ---------------------------------------------------------------------------
mod_stability_ui <- function(id) {
  ns <- shiny::NS(id)

  bslib::layout_sidebar(
    fillable = FALSE,
    sidebar = bslib::sidebar(
      width = 300,
      title = shiny::tagList(shiny::icon("balance-scale"), " ", LABELS$m4_title),

      shiny::selectInput(ns("trait"), LABELS$m2_select_trait, choices = NULL),
      shiny::uiOutput(ns("preprocessing_status")),
      shiny::actionButton(ns("send_processing_report"), "Send processing details to Reports", class = "btn-sm w-100"),

      shiny::tags$hr(),

      # AMMI-specific: number of axes
      shiny::numericInput(ns("ammi_n_axes"), "AMMI Axes to Retain",
        value = 2, min = 1, max = 10, step = 1
      ),

      # AMMI1 axis selector
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'AMMI1'", ns("stability_tabs")),
        shiny::selectInput(ns("ammi1_axis"), "IPCA Axis (Y)",
          choices = paste0("IPCA", 1:4), selected = "IPCA1")
      ),

      # AMMI2 axes selector
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'AMMI2'", ns("stability_tabs")),
        shiny::selectInput(ns("ammi2_x"), "X-axis",
          choices = 1:4, selected = 1),
        shiny::selectInput(ns("ammi2_y"), "Y-axis",
          choices = 1:4, selected = 2)
      ),

      # GGE biplot type selector
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'GGE Biplot'", ns("stability_tabs")),
        shiny::selectInput(ns("gge_type"), "Biplot Type",
          choices  = c(
            "Basic"                = 1,
            "Mean vs. Stability"   = 2,
            "Which-Won-Where"      = 3,
            "Discriminativeness"   = 4,
            "Ranking Genotypes"    = 6,
            "Ranking Environments" = 8
          ),
          selected = 2
        )
      ),

      # Stability metric selector
      shiny::conditionalPanel(
        condition = sprintf("input['%s'] == 'Stability'", ns("stability_tabs")),
        shiny::selectInput(ns("stability_metric"), "Stability Metric",
          choices  = c("WAAS", "ASV", "SIPC"),
          selected = "WAAS"
        )
      ),

      shiny::tags$hr(),

      shiny::actionButton(ns("run_stability"), LABELS$run_analysis,
        icon  = shiny::icon("play"),
        class = "btn-success btn-lg w-100",
        style = "padding: 0.8rem; font-weight: 600;"
      ),

      shiny::tags$hr(),

      # Info tooltips
      shiny::tags$div(
        class = "info-tooltip-text",
        style = "font-size: 0.8rem; color: #777;",
        shiny::tags$p(
          shiny::icon("info-circle"),
          " AMMI: Native SVD decomposition of G x E interaction matrix."
        ),
        shiny::tags$p(
          shiny::icon("info-circle"),
          " AMMI1: Mean vs IPCA axis (stability vs performance)."
        ),
        shiny::tags$p(
          shiny::icon("info-circle"),
          " AMMI2: IPCA1 vs IPCA2 biplot (interaction patterns)."
        ),
        shiny::tags$p(
          shiny::icon("info-circle"),
          " GGE: G + GxE biplot via metan (which-won-where, etc.)."
        ),
        shiny::tags$p(
          shiny::icon("info-circle"),
          " Eberhart-Russell: bi=1 (avg stability), S\u00B2di=0 (predictable)."
        )
      )
    ),

    # ---- Main Panel: Sub-tabs ----
    bslib::navset_card_tab(
      id         = ns("stability_tabs"),
      title      = shiny::tagList(shiny::icon("balance-scale"), " Stability Analysis"),
      full_screen = TRUE,

      # Tab 1: AMMI1 Biplot (Mean vs IPCA)
      bslib::nav_panel(
        title = "AMMI1",
        style = "min-height: 500px;",
        bslib::card(
          bslib::card_header("AMMI1 Biplot: Mean vs IPCA"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_ammi1_report"), "Send this plot to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("plot_ammi1"), height = "520px"),
            type = 6, color = "#2c7a51"
          )
        ),
        bslib::card(
          bslib::card_header("AMMI ANOVA"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_ammi_anova_report"), "Send this table to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("ammi_anova")),
            type = 6, color = "#2c7a51"
          )
        )
      ),

      # Tab 2: AMMI2 Biplot (IPCA1 vs IPCA2)
      bslib::nav_panel(
        title = "AMMI2",
        style = "min-height: 500px;",
        bslib::card(
          bslib::card_header("AMMI2 Biplot: IPCA1 vs IPCA2"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_ammi2_report"), "Send this plot to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("plot_ammi2"), height = "520px"),
            type = 6, color = "#2c7a51"
          )
        ),
        bslib::card(
          bslib::card_header("GxE Variance Explained by IPCA Axis"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_ammi_variance_report"), "Send this plot to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            shiny::plotOutput(ns("plot_variance"), height = "320px"),
            type = 6, color = "#2c7a51"
          )
        )
      ),

      # Tab 3: GxE Interaction Heatmap
      bslib::nav_panel(
        title = "GxE Heatmap",
        style = "min-height: 500px;",
        bslib::card(
          bslib::card_header("GxE Interaction Residuals (from additive model)"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_gxe_heatmap_report"), "Send this plot to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("plot_heatmap"), height = "500px"),
            type = 6, color = "#2c7a51"
          )
        )
      ),

      # Tab 4: Stability Ranking (WAAS/ASV/SIPC)
      bslib::nav_panel(
        title = "Stability",
        style = "min-height: 400px;",
        bslib::layout_column_wrap(
          width = 1 / 2,
          fill  = FALSE,
          bslib::card(
            bslib::card_header("Mean vs Stability Plot"),
            shiny::div(class = "px-3 pt-2",
              shiny::actionButton(ns("send_stability_plot_report"), "Send this plot to Reports",
                icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              plotly::plotlyOutput(ns("plot_stability"), height = "420px"),
              type = 6, color = "#2c7a51"
            )
          ),
          bslib::card(
            bslib::card_header(
              shiny::tagList(
                "Stability Table (ASV, WAAS, SIPC)",
                shiny::actionButton(ns("send_stability_table_report"), "Send to Reports",
                  icon = shiny::icon("paper-plane"),
                  class = "btn-success btn-sm float-end ms-1"),
                shiny::downloadButton(ns("dl_stability_csv"), "CSV",
                  class = "btn-outline-primary btn-sm float-end ms-1"),
                shiny::downloadButton(ns("dl_stability_xlsx"), "Excel",
                  class = "btn-outline-primary btn-sm float-end")
              )
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("table_stability")),
              type = 6, color = "#2c7a51"
            )
          )
        )
      ),

      # Tab 5: GGE Biplot
      bslib::nav_panel(
        title = "GGE Biplot",
        style = "min-height: 500px;",
        bslib::card(
          bslib::card_header("GGE Biplot"),
          shiny::div(class = "px-3 pt-2",
            shiny::actionButton(ns("send_gge_report"), "Send this plot to Reports",
              icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            plotly::plotlyOutput(ns("gge_biplot"), height = "550px"),
            type = 6, color = "#2c7a51"
          )
        )
      ),

      # Tab 6: Eberhart-Russell
      bslib::nav_panel(
        title = "Eberhart-Russell",
        style = "min-height: 400px;",
        bslib::layout_column_wrap(
          width = 1 / 2,
          fill  = FALSE,
          bslib::card(
            bslib::card_header("Regression Parameters"),
            shiny::div(class = "px-3 pt-2",
              shiny::actionButton(ns("send_er_table_report"), "Send this table to Reports",
                icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("er_table")),
              type = 6, color = "#2c7a51"
            )
          ),
          bslib::card(
            bslib::card_header("bi vs Mean"),
            shiny::div(class = "px-3 pt-2",
              shiny::actionButton(ns("send_er_plot_report"), "Send this plot to Reports",
                icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              plotly::plotlyOutput(ns("er_plot"), height = "400px"),
              type = 6, color = "#2c7a51"
            )
          )
        )
      ),

      # Tab 7: Wricke & Shukla
      bslib::nav_panel(
        title = "Wricke & Shukla",
        style = "min-height: 400px;",
        bslib::layout_column_wrap(
          width = 1 / 2,
          fill  = FALSE,
          bslib::card(
            bslib::card_header("Wricke Ecovalence"),
            shiny::div(class = "px-3 pt-2",
              shiny::actionButton(ns("send_wricke_table_report"), "Send this table to Reports",
                icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("wricke_table")),
              type = 6, color = "#2c7a51"
            )
          ),
          bslib::card(
            bslib::card_header("Shukla Stability Variance"),
            shiny::div(class = "px-3 pt-2",
              shiny::actionButton(ns("send_shukla_table_report"), "Send this table to Reports",
                icon = shiny::icon("paper-plane"), class = "btn-success btn-sm w-100")
            ),
            full_screen = TRUE,
            shinycssloaders::withSpinner(
              DT::dataTableOutput(ns("shukla_table")),
              type = 6, color = "#2c7a51"
            )
          )
        )
      ),

      # Tab 8: Combined Rankings
      bslib::nav_panel(
        title = shiny::tagList(shiny::icon("trophy"), " Rankings"),
        style = "min-height: 400px;",
        bslib::card(
          bslib::card_header(
            shiny::tagList(
              "Combined Stability Indices (native fast kernel)",
              shiny::actionButton(ns("send_rankings_table_report"), "Send to Reports",
                icon = shiny::icon("paper-plane"),
                class = "btn-success btn-sm float-end ms-1"),
              shiny::downloadButton(ns("dl_rankings_csv"), "CSV",
                class = "btn-outline-primary btn-sm float-end ms-1"),
              shiny::downloadButton(ns("dl_rankings_xlsx"), "Excel",
                class = "btn-outline-primary btn-sm float-end")
            )
          ),
          full_screen = TRUE,
          shinycssloaders::withSpinner(
            DT::dataTableOutput(ns("rankings_table")),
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
mod_stability_server <- function(id, data_result, report_registry = NULL) {
  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns

    db <- shiny::reactive({
      require_valid_bundle(data_result$data_bundle())
    })

    shiny::observeEvent(db(), {
      traits <- db()$traits
      req(traits, length(traits) > 0)
      shiny::updateSelectInput(session, "trait",
        choices = traits, selected = keep_choice(input$trait, traits))
    })

    # ---- Run all stability analyses on button click ----
    stab_results <- analysis_event(input$run_stability, list(bundle_signature(db()), input$trait, input$ammi_n_axes), {
      req(db(), input$trait)
      shiny::withProgress(message = "Running Stability Analyses...", value = 0, {

        # ---- Prepare metan data ONCE (expensive: pruning, balancing) ----
        shiny::incProgress(0.05, detail = "Preparing balanced data...")
        df_prepared <- safe_analysis(
          prepare_metan_data(db()$data, db()$gen_col, db()$env_col,
                             db()$rep_col, input$trait),
          session
        )

        # AMMI and GGE use all observed levels, independently of the classical subset.
        ge_input <- safe_analysis(
          prepare_gge_data(db()$data, db()$gen_col, db()$env_col, input$trait), session
        )
        shiny::incProgress(0.20, detail = "AMMI analysis (native SVD)")
        ammi_res <- safe_analysis(
          if (!is.null(ge_input)) run_ammi(
            input = ge_input,
            data   = db()$data,
            gen    = db()$gen_col,
            env    = db()$env_col,
            rep    = db()$rep_col,
            trait  = input$trait,
            n_axis = input$ammi_n_axes, block_col = db()$block_col, design_type = db()$design$design, augmented_checks = db()$augmented_checks
          ),
          session
        )

        shiny::incProgress(0.15, detail = "GGE biplot")
        gge_res <- safe_analysis(
          if (!is.null(ge_input)) run_gge_fast(db()$data, db()$gen_col, db()$env_col, input$trait, ge_input),
          session
        )
        if (!is.null(gge_res$n_imputed) && gge_res$n_imputed > 0) {
          shiny::showNotification(
            paste0(
              "GGE: preserved all environments by imputing ",
              gge_res$n_imputed, " missing GxE mean cell(s)."
            ),
            type = "message",
            duration = 8
          )
        }

        # Native stability kernels share one precomputed GxE matrix
        shiny::incProgress(0.05, detail = "Precomputing GxE matrices")
        ge_cache <- safe_analysis(
          if (!is.null(df_prepared)) build_ge_matrices(df_prepared, db()$gen_col, db()$env_col, input$trait, db()$rep_col, db()$block_col),
          session
        )

        # Eberhart-Russell (native fast)
        shiny::incProgress(0.10, detail = "Eberhart-Russell")
        er_res <- safe_analysis(
          if (!is.null(ge_cache)) list(model = NULL, params = compute_er_table_fast(ge_cache)),
          session
        )

        # Wricke (native fast)
        shiny::incProgress(0.10, detail = "Wricke ecovalence")
        wricke_res <- safe_analysis(
          if (!is.null(ge_cache)) list(model = NULL, params = compute_wricke_table_fast(ge_cache)),
          session
        )

        # Shukla (native fast)
        shiny::incProgress(0.10, detail = "Shukla variance")
        shukla_res <- safe_analysis(
          if (!is.null(ge_cache)) list(model = NULL, params = compute_shukla_table_fast(ge_cache, wricke_res$params$Wi)),
          session
        )

        # Combined stability table (native fast)
        shiny::incProgress(0.15, detail = "Combined stability stats")
        all_res <- safe_analysis(
          if (!is.null(er_res) && !is.null(wricke_res) && !is.null(shukla_res))
            combine_stability_from_ge(ge_cache, er_res$params, wricke_res$params, shukla_res$params),
          session
        )

        shiny::incProgress(0.10, detail = "Done!")

        list(
          ammi   = ammi_res,
          gge    = gge_res,
          er     = er_res,
          wricke = wricke_res,
          shukla = shukla_res,
          all    = all_res,
          preprocessing = attr(df_prepared, "preprocessing"),
          trait  = input$trait
        )
      })
    })

    # ===========================================================================
    # AMMI Tabs (native, using ammi_plots.R)
    # ===========================================================================

    # ---- AMMI1 Biplot: Mean vs IPCA ----
    output$plot_ammi1 <- plotly::renderPlotly({
      req(stab_results(), stab_results()$ammi)
      tryCatch({
        axis_num <- as.integer(gsub("IPCA", "", input$ammi1_axis))
        plot_ammi1(stab_results()$ammi,
                   axis        = axis_num,
                   interactive = TRUE)
      }, error = function(e) {
        plotly::plotly_empty() |>
          plotly::layout(title = paste("AMMI1 error:", e$message))
      })
    })

    # ---- AMMI2 Biplot: IPCA x vs IPCA y ----
    output$plot_ammi2 <- plotly::renderPlotly({
      req(stab_results(), stab_results()$ammi)
      tryCatch({
        plot_ammi2(stab_results()$ammi,
                   axis_x      = as.integer(input$ammi2_x),
                   axis_y      = as.integer(input$ammi2_y),
                   interactive = TRUE)
      }, error = function(e) {
        plotly::plotly_empty() |>
          plotly::layout(title = paste("AMMI2 error:", e$message))
      })
    })

    # ---- Variance explained bar chart ----
    output$plot_variance <- shiny::renderPlot({
      req(stab_results(), stab_results()$ammi)
      tryCatch(
        plot_ammi_variance(stab_results()$ammi),
        error = function(e) {
          plot.new()
          text(0.5, 0.5, paste("Variance plot error:", e$message),
               cex = 1.2, col = meridian_nature_color("accent_red"))
        }
      )
    }, res = 96)

    # ---- GxE Interaction Heatmap ----
    output$plot_heatmap <- plotly::renderPlotly({
      req(stab_results(), stab_results()$ammi)
      tryCatch(
        plot_ge_heatmap_ammi(stab_results()$ammi, interactive = TRUE),
        error = function(e) {
          plotly::plotly_empty() |>
            plotly::layout(title = paste("Heatmap error:", e$message))
        }
      )
    })

    # ---- Stability Ranking Plot (WAAS/ASV/SIPC) ----
    output$plot_stability <- plotly::renderPlotly({
      req(stab_results(), stab_results()$ammi)
      tryCatch({
        metric <- input$stability_metric %||% "WAAS"
        plot_stability_ranking(stab_results()$ammi,
                               metric      = metric,
                               interactive = TRUE)
      }, error = function(e) {
        plotly::plotly_empty() |>
          plotly::layout(title = paste("Stability plot error:", e$message))
      })
    })

    # ---- Stability Table ----
    output$table_stability <- DT::renderDataTable({
      req(stab_results(), stab_results()$ammi)
      stab_df <- stab_results()$ammi$stability
      if (is.null(stab_df)) return(NULL)

      # Round numeric columns
      num_cols <- sapply(stab_df, is.numeric)
      stab_df[num_cols] <- lapply(stab_df[num_cols], round, 3)

      DT::datatable(
        stab_df,
        options  = list(pageLength = 25, scrollX = TRUE, dom = "lfrtip"),
        class    = "compact stripe hover",
        rownames = FALSE
      )
    })

    # ---- AMMI ANOVA table ----
    output$ammi_anova <- DT::renderDataTable({
      req(stab_results(), stab_results()$ammi)
      anova_df <- stab_results()$ammi$anova_table
      if (is.null(anova_df)) return(NULL)

      # Round numeric columns
      num_cols <- sapply(anova_df, is.numeric) & names(anova_df) != "P_value"
      anova_df[num_cols] <- lapply(anova_df[num_cols], round, 4)
      anova_df$P_value <- ifelse(is.na(anova_df$P_value), "", formatC(anova_df$P_value, format = "e", digits = 3))

      DT::datatable(
        anova_df,
        options  = list(dom = "t", scrollX = TRUE, pageLength = 20),
        class    = "compact stripe hover",
        rownames = FALSE
      )
    })

    # ===========================================================================
    # GGE / Eberhart-Russell / Wricke / Shukla
    # ===========================================================================

    # ---- GGE Biplot (custom plotly) ----
    output$gge_biplot <- plotly::renderPlotly({
      req(stab_results(), stab_results()$gge)
      tryCatch({
        gge_type <- as.integer(input$gge_type %||% 2L)
        plot_gge_custom(stab_results()$gge$model,
                        trait = stab_results()$trait,
                        biplot_type = gge_type)
      }, error = function(e) {
        plotly::plotly_empty() |>
          plotly::layout(title = paste("GGE Error:", e$message))
      })
    })

    # ---- Eberhart-Russell Table ----
    output$er_table <- DT::renderDataTable({
      req(stab_results(), stab_results()$er)
      params <- stab_results()$er$params
      if (is.null(params)) return(NULL)

      params_df <- as.data.frame(params)
      num_cols <- sapply(params_df, is.numeric)
      params_df[num_cols] <- lapply(params_df[num_cols], round, 3)

      DT::datatable(
        params_df,
        options  = list(dom = "lfrtip", scrollX = TRUE, pageLength = 25),
        class    = "compact stripe hover",
        rownames = FALSE
      )
    })

    # ---- Eberhart-Russell Plot ----
    output$er_plot <- plotly::renderPlotly({
      req(stab_results(), stab_results()$er)
      params <- as.data.frame(stab_results()$er$params)

      gen_col_name <- intersect(c("GEN", "gen", "Genotype"), names(params))
      mean_col <- intersect(c("Y", "Mean", "mean", "Overall"), names(params))
      bi_col   <- intersect(c("b1", "bi", "b", "slope"), names(params))

      if (length(gen_col_name) == 0 || length(mean_col) == 0 || length(bi_col) == 0) {
        return(
          plotly::plotly_empty() |>
            plotly::layout(title = paste("Column mismatch. Available:",
                                         paste(names(params), collapse = ", ")))
        )
      }

      plotly::plot_ly(
        data = params,
        x    = ~get(mean_col[1]),
        y    = ~get(bi_col[1]),
        text = ~get(gen_col_name[1]),
        type = "scatter", mode = "markers+text",
        marker   = list(color = meridian_nature_color("signal_blue"), size = 8),
        textposition = "top center",
        textfont = list(size = 9),
        hovertemplate = paste0(
          "%{text}<br>Mean = %{x:.2f}<br>bi = %{y:.3f}<extra></extra>"
        )
      ) |>
        meridian_plotly_layout(
          title = paste("Eberhart-Russell:", stab_results()$trait),
          xaxis = list(title = "Mean"),
          yaxis = list(title = "Regression Coefficient (bi)"),
          shapes = list(
            list(type = "line", y0 = 1, y1 = 1, x0 = 0, x1 = 1,
                 xref = "paper", line = list(dash = "dash", color = meridian_nature_color("accent_red")))
          )
        )
    })

    # ---- Wricke & Shukla Tables ----
    render_stability_dt <- function(res) {
      if (is.null(res)) return(NULL)
      params_df <- as.data.frame(res$params)
      num_cols <- sapply(params_df, is.numeric)
      params_df[num_cols] <- lapply(params_df[num_cols], round, 3)

      DT::datatable(
        params_df,
        options  = list(dom = "lfrtip", scrollX = TRUE, pageLength = 25),
        class    = "compact stripe hover",
        rownames = FALSE
      )
    }

    output$wricke_table <- DT::renderDataTable({
      req(stab_results(), stab_results()$wricke)
      render_stability_dt(stab_results()$wricke)
    })

    output$shukla_table <- DT::renderDataTable({
      req(stab_results(), stab_results()$shukla)
      render_stability_dt(stab_results()$shukla)
    })

    # ---- Combined Rankings ----
    rankings_data <- shiny::reactive({
      req(stab_results(), stab_results()$all)
      stability_ranking(stab_results()$all$stats_table)
    })

    output$rankings_table <- DT::renderDataTable({
      req(rankings_data())
      DT::datatable(
        rankings_data(),
        options  = list(dom = "lfrtip", scrollX = TRUE, pageLength = 25),
        class    = "compact stripe hover",
        rownames = FALSE
      )
    })

    # ===========================================================================
    # Downloads
    # ===========================================================================
    output$dl_stability_csv <- shiny::downloadHandler(
      filename = function() paste0("ammi_stability_", input$trait, ".csv"),
      content  = function(file) readr::write_csv(stab_results()$ammi$stability, file)
    )
    output$dl_stability_xlsx <- shiny::downloadHandler(
      filename = function() paste0("ammi_stability_", input$trait, ".xlsx"),
      content  = function(file) openxlsx::write.xlsx(stab_results()$ammi$stability, file)
    )
    output$dl_rankings_csv <- shiny::downloadHandler(
      filename = function() paste0("stability_rankings_", input$trait, ".csv"),
      content  = function(file) readr::write_csv(rankings_data(), file)
    )
    output$dl_rankings_xlsx <- shiny::downloadHandler(
      filename = function() paste0("stability_rankings_", input$trait, ".xlsx"),
      content  = function(file) openxlsx::write.xlsx(rankings_data(), file)
    )

    register_stability_plot <- function(name, label, builder, metadata = list()) {
      req(report_registry, stab_results())
      res_snapshot <- shiny::isolate(stab_results())
      trait <- res_snapshot$trait
      sig <- bundle_signature(db())
      register_report_plot(
        registry = report_registry,
        id = make_report_item_id("Stability", "plot", trait, name),
        label = paste(label, "-", trait),
        module = "Stability Analysis",
        trait = trait,
        plot_builder = function() {
          builder(res_snapshot)
        },
        metadata = c(metadata, list(dataset_signature = sig))
      )
      shiny::showNotification(paste(label, "sent to Reports."), type = "message")
    }

    register_stability_table <- function(name, label, builder, metadata = list()) {
      req(report_registry, stab_results())
      res_snapshot <- shiny::isolate(stab_results())
      trait <- res_snapshot$trait
      sig <- bundle_signature(db())
      register_report_table(
        registry = report_registry,
        id = make_report_item_id("Stability", "table", trait, name),
        label = paste(label, "-", trait),
        module = "Stability Analysis",
        trait = trait,
        table_builder = function() {
          as.data.frame(builder(res_snapshot))
        },
        metadata = c(metadata, list(dataset_signature = sig))
      )
      shiny::showNotification(paste(label, "sent to Reports."), type = "message")
    }

    build_er_plot_gg <- function(res) {
      params <- as.data.frame(res$er$params)
      gen_col_name <- intersect(c("GEN", "gen", "Genotype"), names(params))[1]
      mean_col <- intersect(c("Y", "Mean", "mean", "Overall"), names(params))[1]
      bi_col <- intersect(c("b1", "bi", "b", "slope"), names(params))[1]
      if (any(is.na(c(gen_col_name, mean_col, bi_col)))) {
        stop("Could not identify Eberhart-Russell plotting columns.")
      }
      ggplot2::ggplot(params, ggplot2::aes(x = .data[[mean_col]], y = .data[[bi_col]], label = .data[[gen_col_name]])) +
        ggplot2::geom_point(color = meridian_nature_color("signal_blue"), size = 1.8) +
        ggrepel::geom_text_repel(size = 2.1, max.overlaps = 20) +
        ggplot2::geom_hline(yintercept = 1, linetype = "dashed", color = meridian_nature_color("accent_red"), linewidth = 0.35) +
        ggplot2::labs(title = paste("Eberhart-Russell:", res$trait), x = "Mean", y = "Regression Coefficient (bi)") +
        theme_meridian_nature()
    }

    shiny::observeEvent(input$send_ammi1_report, {
      axis_num <- as.integer(gsub("IPCA", "", shiny::isolate(input$ammi1_axis %||% "IPCA1")))
      register_stability_plot("ammi1", "AMMI1 biplot",
        function(res) plot_ammi1(res$ammi, axis = axis_num, interactive = FALSE),
        list(plot_family = "ammi1", axis = axis_num)
      )
    })
    shiny::observeEvent(input$send_ammi2_report, {
      axis_x <- as.integer(shiny::isolate(input$ammi2_x %||% 1))
      axis_y <- as.integer(shiny::isolate(input$ammi2_y %||% 2))
      register_stability_plot("ammi2", "AMMI2 biplot",
        function(res) plot_ammi2(res$ammi, axis_x = axis_x, axis_y = axis_y, interactive = FALSE),
        list(plot_family = "ammi2", axis_x = axis_x, axis_y = axis_y)
      )
    })
    shiny::observeEvent(input$send_ammi_variance_report, {
      register_stability_plot("ammi_variance", "AMMI variance plot",
        function(res) plot_ammi_variance(res$ammi),
        list(plot_family = "ammi_variance")
      )
    })
    shiny::observeEvent(input$send_gxe_heatmap_report, {
      register_stability_plot("gxe_heatmap", "GxE interaction heatmap",
        function(res) plot_ge_heatmap_ammi(res$ammi, interactive = FALSE),
        list(plot_family = "gxe_heatmap")
      )
    })
    shiny::observeEvent(input$send_stability_plot_report, {
      metric <- shiny::isolate(input$stability_metric %||% "WAAS")
      register_stability_plot(paste0("stability_", metric), paste("Mean vs stability", metric),
        function(res) plot_stability_ranking(res$ammi, metric = metric, interactive = FALSE),
        list(plot_family = "stability_ranking", metric = metric)
      )
    })
    shiny::observeEvent(input$send_gge_report, {
      register_stability_plot("gge", "GGE biplot",
        function(res) make_gge_static_plot(res$gge$model, res$trait, default_plot_cfg()),
        list(plot_family = "gge")
      )
    })
    shiny::observeEvent(input$send_er_plot_report, {
      register_stability_plot("eberhart_russell", "Eberhart-Russell plot",
        build_er_plot_gg,
        list(plot_family = "eberhart_russell")
      )
    })

    shiny::observeEvent(input$send_ammi_anova_report, {
      register_stability_table("ammi_anova", "AMMI ANOVA table", function(res) res$ammi$anova_table)
    })
    shiny::observeEvent(input$send_stability_table_report, {
      register_stability_table("stability_metrics", "Stability metrics table", function(res) res$ammi$stability)
    })
    shiny::observeEvent(input$send_er_table_report, {
      register_stability_table("eberhart_russell", "Eberhart-Russell table", function(res) res$er$params)
    })
    shiny::observeEvent(input$send_wricke_table_report, {
      register_stability_table("wricke", "Wricke ecovalence table", function(res) res$wricke$params)
    })
    shiny::observeEvent(input$send_shukla_table_report, {
      register_stability_table("shukla", "Shukla stability table", function(res) res$shukla$params)
    })
    shiny::observeEvent(input$send_rankings_table_report, {
      register_stability_table("combined_rankings", "Combined stability rankings table",
        function(res) stability_ranking(res$all$stats_table)
      )
    })

    output$preprocessing_status <- shiny::renderUI({
      res <- stab_results()
      if (is.null(res)) return(shiny::tags$p("Run Analysis for the current data and settings."))
      info <- res$preprocessing
      shiny::tags$p(sprintf("Classical indices retain %s/%s observed rows; AMMI/GGE predict %s missing cells by least-squares additive imputation. Export processing details before comparing indices.", info$retained_rows, info$observed_rows, res$gge$n_imputed))
    })
    shiny::observeEvent(input$send_processing_report, {
      res <- stab_results(); req(res, report_registry)
      info <- res$preprocessing
      summary <- data.frame(Type = c("Observed rows", "Retained rows", "Missing trait rows", "Imputed GE cells"),
        Level = as.character(c(info$observed_rows, info$retained_rows, info$missing_trait_rows, res$gge$n_imputed)))
      register_report_table(report_registry, make_report_item_id("Stability", "table", res$trait, "processing"),
        paste("Stability processing -", res$trait), "Stability Analysis", res$trait, frozen_builder(rbind(summary, info$excluded)),
        list(dataset_signature = bundle_signature(db()), imputation = res$gge$method))
      if (res$gge$n_imputed > 0) register_report_table(report_registry,
        make_report_item_id("Stability", "table", res$trait, "imputed_cells"), paste("Imputed cells -", res$trait),
        "Stability Analysis", res$trait, frozen_builder(res$gge$imputed_cells), list(dataset_signature = bundle_signature(db())))
    })
    # ---- Return ----
    return(list(
      stab_results = stab_results
    ))
  })
}
