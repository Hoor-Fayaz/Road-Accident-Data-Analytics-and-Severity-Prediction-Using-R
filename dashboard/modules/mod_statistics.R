# ==============================================================================
# Module 3: Statistical Analysis (Hypothesis Tests, Effect Sizes & CIs)
# ==============================================================================

mod_statistics_ui <- function(id) {
  ns <- NS(id)
  max_v <- max(TBL_STAT_CRAMERS$cramers_v_substantive, na.rm = TRUE)
  n_tests <- nrow(TBL_STAT_MASTER)
  n_fams <- length(unique(TBL_STAT_MASTER$hypothesis_family))

  tagList(
    div(
      class = "callout-banner callout-caution",
      div(class = "callout-icon", icon("scale-balanced")),
      div(
        tags$strong("How to read these stats: "),
        "With 306,710 crashes, even tiny differences look \"significant\" (p < 0.001). ",
        "That's why we check ", tags$strong("effect size (Cramér's V)"), " too: ",
        "every single factor alone has a ", tags$strong("small link (V ≤ 0.10)"),
        " — meaning crashes are caused by a ", tags$strong("combination"), " of factors, not just one! ",
        "We also applied false-alarm correction (BH-FDR) across 5 groups of tests."
      )
    ),

    div(
      class = "mini-kpi-strip",
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Sample Size"),
          div(class = "mini-pill-val", "306,710"),
          div(class = "mini-pill-sub", "No missing severity labels")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Strongest Single Link"),
          div(class = "mini-pill-val", sprintf("V = %.3f", max_v)),
          div(class = "mini-pill-sub", "Small on its own (0 to 1 scale)")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Tests Run"),
          div(class = "mini-pill-val", comma(n_tests)),
          div(class = "mini-pill-sub", "Checking real vs. chance")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Test Groups"),
          div(class = "mini-pill-val", as.character(n_fams)),
          div(class = "mini-pill-sub", "False-alarm adjusted (BH-FDR)"))
    ),

    fluidRow(
      box(
        title = tagList(icon("chart-bar"), "Which Single Factors Link Most to Severity? (Cramér's V)"),
        status = "primary", width = 6,
        p(class = "section-helper", "Longer bar = stronger link (0 = none, 1 = perfect). Diamonds include 'Unknown' rows."),
        plotlyOutput(ns("plot_cramers"), height = "345px")
      ),
      box(
        title = tagList(icon("table-cells"), "How Numeric Factors Move Together (Spearman)"),
        status = "info", width = 6,
        p(class = "section-helper", "Red = go up together, Blue = move opposite, White = weak link."),
        plotlyOutput(ns("plot_spearman"), height = "345px")
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("arrows-left-right"), "Gap in Serious/Fatal Rate Between Groups (95% CI)"),
        status = "warning", width = 12,
        p(class = "section-helper", "Easy way to read: dots far from 0 mean a bigger jump in Serious/Fatal share when a crash happens."),
        plotlyOutput(ns("plot_diff_ci"), height = "330px")
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("list-check"), "Full Statistical Test Table (Searchable)"),
        status = "primary", width = 12,
        p(class = "section-helper", "Pick a group to view each test's plain-language conclusion."),
        fluidRow(
          column(4, selectInput(ns("fam_filter"), "Filter by Test Group:",
                                choices = c("All Families", sort(unique(TBL_STAT_MASTER$hypothesis_family))),
                                selected = "All Families"))
        ),
        DTOutput(ns("tbl_stat_master"))
      )
    )
  )
}

mod_statistics_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    output$plot_cramers <- renderPlotly({
      df_c <- TBL_STAT_CRAMERS %>%
        mutate(var_lbl = str_replace_all(predictor_variable, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title()) %>%
        arrange(cramers_v_substantive)
      df_c$var_lbl <- factor(df_c$var_lbl, levels = df_c$var_lbl)

      plot_ly(df_c) %>%
        add_bars(
          y = ~var_lbl, x = ~cramers_v_substantive, orientation = "h",
          name = "Substantive Records Only", marker = list(color = "#2563EB"),
          hovertemplate = "<b>%{y}</b><br>Cramér's V (Substantive): %{x:.4f}<extra></extra>"
        ) %>%
        add_markers(
          y = ~var_lbl, x = ~cramers_v_including_unknown,
          name = "Including 'Unknown' Codes", marker = list(color = "#EF4444", size = 9.5, symbol = "diamond"),
          hovertemplate = "<b>%{y}</b><br>Cramér's V (All Records): %{x:.4f}<extra></extra>"
        ) %>%
        style_plotly(
          xaxis = list(title = "Cramér's V (Dashed = 0.10 benchmark)", gridcolor = "#E2E8F0", zeroline = FALSE),
          yaxis = list(title = "", showgrid = FALSE),
          shapes = list(list(type = "line", x0 = 0.10, x1 = 0.10, y0 = -0.5, y1 = nrow(df_c) - 0.5,
                             line = list(dash = "dash", color = "#64748B", width = 1.5))),
          legend = list(orientation = "h", x = 0.05, y = -0.22),
          margin = list(l = 155, r = 18, t = 8, b = 55)
        )
    })

    output$plot_spearman <- renderPlotly({
      sp_df <- TBL_STAT_SPEARMAN %>%
        mutate(
          v1 = str_replace_all(var1, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title(),
          v2 = str_replace_all(var2, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title()
        )
      plot_ly(
        sp_df, x = ~v1, y = ~v2, z = ~spearman_rho,
        type = "heatmap",
        zmin = -0.5, zmax = 0.5,
        text = ~sprintf("%.2f", spearman_rho),
        texttemplate = "%{text}",
        colorscale = list(c(0, "#2563EB"), c(0.5, "#F8FAFC"), c(1, "#EF4444")),
        hovertemplate = "<b>%{x} vs %{y}</b><br>Spearman ρ: %{z:.4f}<extra></extra>"
      ) %>%
        style_plotly(
          xaxis = list(title = "", tickangle = -25, showgrid = FALSE),
          yaxis = list(title = "", showgrid = FALSE),
          margin = list(l = 125, b = 85, t = 8, r = 18)
        )
    })

    output$plot_diff_ci <- renderPlotly({
      dc <- TBL_STAT_DIFF_CI %>%
        arrange(ksi_prop_diff_pp)
      dc$contrast_label <- factor(dc$contrast_label, levels = dc$contrast_label)

      plot_ly(
        dc, y = ~contrast_label, x = ~ksi_prop_diff_pp,
        type = "scatter", mode = "markers",
        marker = list(color = "#DC2626", size = 10.5, line = list(color = "#FFFFFF", width = 1.5)),
        error_x = list(
          type = "data",
          symmetric = FALSE,
          array = ~(ksi_diff_ci_high_pp - ksi_prop_diff_pp),
          arrayminus = ~(ksi_prop_diff_pp - ksi_diff_ci_low_pp),
          color = "#475569",
          thickness = 2
        ),
        hovertemplate = paste0(
          "<b>%{y}</b><br>Conditional KSI Diff: %{x:+.2f} pp<br>",
          "95% CI: [%{customdata}]<extra></extra>"
        ),
        customdata = ~sprintf("%+.2f, %+.2f pp | Prop Ratio: %.2fx", ksi_diff_ci_low_pp, ksi_diff_ci_high_pp, ksi_cond_prop_ratio)
      ) %>%
        style_plotly(
          xaxis = list(title = "Conditional KSI Proportion Difference (pp, Group 1 − Group 2)", gridcolor = "#E2E8F0", zeroline = FALSE),
          yaxis = list(title = "", gridcolor = "#F1F5F9"),
          shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = -0.5, y1 = nrow(dc) - 0.5,
                             line = list(dash = "dash", color = "#64748B", width = 1.5))),
          margin = list(l = 245, r = 20, t = 10, b = 45)
        )
    })

    output$tbl_stat_master <- renderDT({
      d <- TBL_STAT_MASTER
      if (!is.null(input$fam_filter) && input$fam_filter != "All Families") {
        d <- d %>% filter(hypothesis_family == input$fam_filter)
      }
      d_show <- d %>%
        select(
          ID = test_id,
          Family = hypothesis_family,
          `Research Question` = research_question,
          Test = test_selected,
          Statistic = test_statistic,
          `BH-FDR p` = p_bh_family_formatted,
          `Effect Size` = effect_size_name,
          Value = effect_size_value,
          Magnitude = effect_size_magnitude,
          Interpretation = plain_language_interpretation
        ) %>%
        mutate(
          Statistic = round(Statistic, 2),
          Value = round(Value, 4)
        )
      datatable(d_show, rownames = FALSE, options = list(pageLength = 8, scrollX = TRUE))
    })
  })
}
