# ==============================================================================
# Module 3: Statistical Analysis (Hypothesis Tests, Effect Sizes & CIs)
# ==============================================================================

mod_statistics_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-caution",
      tags$strong("Statistical Interpretation Guardrails: "),
      "Statistical significance in large datasets (n = 306,710) does not imply large practical effect size or causation. ",
      "All Cramér's V values are modest (V <= 0.101), proportion contrasts represent ",
      tags$strong("conditional severity proportions among recorded collisions"),
      " (not exposure-adjusted risk), and Benjamini–Hochberg FDR correction is applied within 5 predefined hypothesis families."
    ),
    fluidRow(
      box(
        title = "Cramér's V Effect Sizes (Substantive Records vs. Including 'Unknown')",
        status = "primary", width = 6,
        plotlyOutput(ns("plot_cramers"), height = "350px")
      ),
      box(
        title = "Spearman Rank Correlation (Numeric & Genuinely Ordinal Predictors Only)",
        status = "info", width = 6,
        plotlyOutput(ns("plot_spearman"), height = "350px")
      )
    ),
    fluidRow(
      box(
        title = "Conditional KSI Proportion Differences (Percentage Points, 95% Wald/Newcombe CIs)",
        status = "warning", width = 12,
        plotlyOutput(ns("plot_diff_ci"), height = "320px")
      )
    ),
    fluidRow(
      box(
        title = "Master Hypothesis Testing Table (Family-Wise BH-FDR Adjusted)",
        status = "primary", width = 12,
        fluidRow(
          column(4, selectInput(ns("fam_filter"), "Filter by Hypothesis Family:",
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
          name = "Substantive Records Only", marker = list(color = "#1D4ED8"),
          hovertemplate = "<b>%{y}</b><br>Cramér's V (Substantive): %{x:.4f}<extra></extra>"
        ) %>%
        add_markers(
          y = ~var_lbl, x = ~cramers_v_including_unknown,
          name = "Including 'Unknown' Codes", marker = list(color = "#DC2626", size = 9, symbol = "diamond"),
          hovertemplate = "<b>%{y}</b><br>Cramér's V (All Records): %{x:.4f}<extra></extra>"
        ) %>%
        layout(
          xaxis = list(title = "Cramér's V (Modest Absolute Magnitude; Dashed = 0.10)"),
          yaxis = list(title = ""),
          shapes = list(list(type = "line", x0 = 0.10, x1 = 0.10, y0 = -0.5, y1 = nrow(df_c) - 0.5,
                             line = list(dash = "dash", color = "#64748B", width = 1.5))),
          legend = list(orientation = "h", x = 0.05, y = -0.22),
          margin = list(l = 150, t = 10, b = 55)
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
        colorscale = list(c(0, "#1D4ED8"), c(0.5, "#F8FAFC"), c(1, "#DC2626")),
        hovertemplate = "<b>%{x} vs %{y}</b><br>Spearman rho: %{z:.4f}<extra></extra>"
      ) %>%
        layout(
          xaxis = list(title = "", tickangle = -25),
          yaxis = list(title = ""),
          margin = list(l = 120, b = 85, t = 10)
        )
    })

    output$plot_diff_ci <- renderPlotly({
      dc <- TBL_STAT_DIFF_CI %>%
        arrange(ksi_prop_diff_pp)
      dc$contrast_label <- factor(dc$contrast_label, levels = dc$contrast_label)

      plot_ly(
        dc, y = ~contrast_label, x = ~ksi_prop_diff_pp,
        type = "scatter", mode = "markers",
        marker = list(color = "#B91C1C", size = 10),
        error_x = list(
          type = "data",
          symmetric = FALSE,
          array = ~(ksi_diff_ci_high_pp - ksi_prop_diff_pp),
          arrayminus = ~(ksi_prop_diff_pp - ksi_diff_ci_low_pp),
          color = "#475569"
        ),
        hovertemplate = paste0(
          "<b>%{y}</b><br>Conditional KSI Diff: %{x:+.2f} pp<br>",
          "95% CI: [%{customdata}]<extra></extra>"
        ),
        customdata = ~sprintf("%+.2f, %+.2f pp | Prop Ratio: %.2fx", ksi_diff_ci_low_pp, ksi_diff_ci_high_pp, ksi_cond_prop_ratio)
      ) %>%
        layout(
          xaxis = list(title = "Conditional KSI Proportion Difference (Percentage Points, Group 1 - Group 2)"),
          yaxis = list(title = ""),
          shapes = list(list(type = "line", x0 = 0, x1 = 0, y0 = -0.5, y1 = nrow(dc) - 0.5,
                             line = list(dash = "dash", color = "#64748B"))),
          margin = list(l = 240, t = 10, b = 45)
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
