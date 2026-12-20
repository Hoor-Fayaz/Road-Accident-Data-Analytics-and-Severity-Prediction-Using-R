# ==============================================================================
# Module 5: Machine Learning (Model Comparison, Confusion Matrices, PR/ROC & SHAP)
# ==============================================================================

mod_ml_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-banner callout-scope",
      div(class = "callout-icon", icon("trophy")),
      div(
        tags$strong("How we tested (no peeking!): "),
        "All models trained on ", tags$strong("2023–2024"), " (205,185 crashes) and tested once on unseen ",
        tags$strong("2025"), " data (101,525 crashes). Different models win different goals — pick the one that fits your need below."
      )
    ),

    div(
      class = "mini-kpi-strip",
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Best Overall Balance"),
          div(class = "mini-pill-val", "0.432"),
          div(class = "mini-pill-sub", "Macro-F1 · XGBoost + Threshold")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Catches Most Fatal"),
          div(class = "mini-pill-val", "0.473"),
          div(class = "mini-pill-sub", "Balanced Acc · Weighted XGBoost")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Fewest False Alarms"),
          div(class = "mini-pill-val", "13.0%"),
          div(class = "mini-pill-sub", "Fatal Precision · Downsampled XGB")),
      div(class = "mini-kpi-pill",
          div(class = "mini-pill-tag", "Most Reliable Odds"),
          div(class = "mini-pill-val", "0.589"),
          div(class = "mini-pill-sub", "Log-Loss (lower = better)"))
    ),

    fluidRow(
      box(
        title = tagList(icon("ranking-star"), "Model Leaderboard (Unseen 2025 Crashes)"),
        status = "primary", width = 7,
        p(class = "section-helper", "Pick a score to see which model performs best (with 95% error bars)."),
        selectInput(ns("metric_sel"), "Score to compare:",
                    choices = c(
                      "Macro-F1 (Balance across all 3 severities)" = "macro_f1",
                      "Balanced Accuracy (Fair to rare Fatal)"     = "balanced_accuracy",
                      "Fatal PR-AUC (Finding rare Fatal crashes)"  = "fatal_pr_auc",
                      "Serious PR-AUC (Finding Serious crashes)"   = "serious_pr_auc",
                      "Macro ROC-AUC (Overall ranking quality)"    = "macro_roc_auc",
                      "Log-Loss (Lower = better odds)"             = "log_loss"
                    ), selected = "macro_f1"),
        plotlyOutput(ns("plot_ml_comp"), height = "340px")
      ),
      box(
        title = tagList(icon("border-all"), "What Did the Model Guess? (Confusion Matrix)"),
        status = "danger", width = 5,
        p(class = "section-helper", "Left-to-right diagonal = correct guesses (% of each true severity)."),
        selectInput(ns("cm_model"), "Pick a model:",
                    choices = unique(ML_BUNDLE$cm_2025$model),
                    selected = "XGBoost (Unweighted + OOF Threshold)"),
        plotlyOutput(ns("plot_cm"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("wand-magic-sparkles"), "Which Factors Matter Most?"),
        status = "success", width = 6,
        p(class = "section-helper", "Longer bar = stronger push on the model's prediction (not direct cause)."),
        radioButtons(ns("imp_type"), "View by:",
                     choices = c("XGBoost SHAP (Fatal vs Serious)" = "shap",
                                 "Random Forest Importance"        = "ranger"),
                     selected = "shap", inline = TRUE),
        plotlyOutput(ns("plot_imp"), height = "340px")
      ),
      box(
        title = tagList(icon("chart-line"), "Can We Trust the Percentages? (Calibration)"),
        status = "warning", width = 6,
        p(class = "section-helper", "Closer to the dashed diagonal line = more trustworthy predicted chances."),
        radioButtons(ns("cal_class"), "Severity:",
                     choices = c("Fatal", "Serious", "Slight"), selected = "Fatal", inline = TRUE),
        plotlyOutput(ns("plot_cal"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = tagList(icon("table"), "All 10 Models & Baselines (Full 2025 Scores)"),
        status = "info", width = 12,
        DTOutput(ns("tbl_ml_summary"))
      )
    )
  )
}

mod_ml_server <- function(id) {
  moduleServer(id, function(input, output, session) {
    sum_df <- ML_BUNDLE$summary_2025
    cm_df  <- ML_BUNDLE$cm_2025
    imp_df <- ML_BUNDLE$feat_importance
    cal_df <- ML_BUNDLE$cal_curves_2025

    output$plot_ml_comp <- renderPlotly({
      mcol <- input$metric_sel
      df_p <- sum_df %>% filter(model != "Stratified Prior Random Baseline")
      df_p$val <- df_p[[mcol]]
      df_p <- if (mcol == "log_loss") df_p %>% arrange(desc(val)) else df_p %>% arrange(val)
      df_p$model <- factor(df_p$model, levels = df_p$model)

      ci_map <- list(
        macro_f1          = c("macro_f1_ci_low", "macro_f1_ci_high"),
        balanced_accuracy = c("bal_acc_ci_low", "bal_acc_ci_high"),
        fatal_pr_auc      = c("fatal_pr_auc_ci_low", "fatal_pr_auc_ci_high"),
        serious_pr_auc    = c("serious_pr_auc_ci_low", "serious_pr_auc_ci_high"),
        macro_roc_auc     = c("macro_roc_auc_ci_low", "macro_roc_auc_ci_high")
      )

      if (mcol %in% names(ci_map)) {
        lo <- df_p[[ci_map[[mcol]][1]]]
        hi <- df_p[[ci_map[[mcol]][2]]]
        plot_ly(
          df_p, y = ~model, x = ~val, type = "scatter", mode = "markers",
          marker = list(color = "#2563EB", size = 10.5, line = list(color = "#FFFFFF", width = 1.5)),
          error_x = list(type = "data", symmetric = FALSE, array = hi - df_p$val, arrayminus = df_p$val - lo,
                         color = "#475569", thickness = 2),
          hovertemplate = "<b>%{y}</b><br>Estimate: %{x:.4f}<extra></extra>"
        ) %>%
          style_plotly(
            xaxis = list(title = mcol, gridcolor = "#E2E8F0", zeroline = FALSE),
            yaxis = list(title = "", gridcolor = "#F1F5F9"),
            margin = list(l = 225, r = 20, t = 8, b = 45)
          )
      } else {
        df_p_ll <- df_p %>% filter(val < 5)
        plot_ly(
          df_p_ll, y = ~model, x = ~val, type = "bar", orientation = "h",
          marker = list(color = "#0D9488"),
          hovertemplate = "<b>%{y}</b><br>Log-Loss: %{x:.4f}<extra></extra>"
        ) %>%
          style_plotly(
            xaxis = list(title = "Multiclass Log-Loss (Lower = Better; Majority Baseline = 9.064 omitted)", gridcolor = "#E2E8F0", zeroline = FALSE),
            yaxis = list(title = "", showgrid = FALSE),
            margin = list(l = 225, r = 20, t = 8, b = 45)
          )
      }
    })

    output$plot_cm <- renderPlotly({
      sub_cm <- cm_df %>%
        filter(model == input$cm_model) %>%
        mutate(
          actual = factor(actual, levels = c("Fatal", "Serious", "Slight")),
          predicted = factor(predicted, levels = c("Slight", "Serious", "Fatal")),
          txt = sprintf("%.1f%%\n(%s)", row_pct, comma(n))
        )
      plot_ly(
        sub_cm, x = ~predicted, y = ~actual, z = ~row_pct,
        type = "heatmap", zmin = 0, zmax = 100,
        colorscale = list(c(0, "#EFF6FF"), c(0.5, "#60A5FA"), c(1, "#1E3A8A")),
        text = ~txt, texttemplate = "%{text}",
        hovertemplate = "<b>Actual %{y} → Predicted %{x}</b><br>Row Share: %{z:.2f}%<extra></extra>"
      ) %>%
        style_plotly(
          xaxis = list(title = "Predicted Severity", showgrid = FALSE),
          yaxis = list(title = "Observed STATS19 Severity", showgrid = FALSE),
          margin = list(t = 14, b = 45, l = 75, r = 15)
        )
    })

    output$plot_imp <- renderPlotly({
      if (input$imp_type == "shap") {
        top12 <- imp_df %>%
          arrange(desc(shap_fatal + shap_serious)) %>%
          slice_head(n = 12) %>%
          mutate(lbl = str_replace_all(feature, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title())
        top12$lbl <- factor(top12$lbl, levels = rev(top12$lbl))
        plot_ly(top12) %>%
          add_bars(y = ~lbl, x = ~shap_fatal, name = "Fatal Mean |SHAP|", orientation = "h", marker = list(color = "#EF4444")) %>%
          add_bars(y = ~lbl, x = ~shap_serious, name = "Serious Mean |SHAP|", orientation = "h", marker = list(color = "#F59E0B")) %>%
          style_plotly(
            barmode = "group",
            xaxis = list(title = "Mean |TreeSHAP| (Conditional Log-Odds Scale)", gridcolor = "#E2E8F0", zeroline = FALSE),
            yaxis = list(title = "", showgrid = FALSE),
            legend = list(orientation = "h", x = 0.14, y = -0.22),
            margin = list(l = 165, r = 18, t = 8, b = 55)
          )
      } else {
        top12 <- imp_df %>%
          arrange(desc(ranger_perm_importance)) %>%
          slice_head(n = 12) %>%
          mutate(lbl = str_replace_all(feature, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title())
        top12$lbl <- factor(top12$lbl, levels = rev(top12$lbl))
        plot_ly(
          top12, y = ~lbl, x = ~ranger_perm_importance, type = "bar", orientation = "h",
          marker = list(color = "#0D9488"),
          hovertemplate = "<b>%{y}</b><br>Permutation Importance: %{x:.5f}<extra></extra>"
        ) %>%
          style_plotly(
            xaxis = list(title = "Random Forest (ranger) Permutation Importance", gridcolor = "#E2E8F0", zeroline = FALSE),
            yaxis = list(title = "", showgrid = FALSE),
            margin = list(l = 165, r = 18, t = 8, b = 45)
          )
      }
    })

    output$plot_cal <- renderPlotly({
      sub_cal <- cal_df %>% filter(class == input$cal_class)
      max_xy <- max(c(sub_cal$mean_pred, sub_cal$obs_rate), na.rm = TRUE) * 1.05
      plot_ly(
        sub_cal, x = ~mean_pred, y = ~obs_rate, color = ~model,
        type = "scatter", mode = "lines+markers",
        line = list(width = 2.4),
        marker = list(size = 6.5),
        hovertemplate = "<b>%{fullData.name}</b><br>Mean Pred Prob: %{x:.4f}<br>Observed Freq: %{y:.4f}<extra></extra>"
      ) %>%
        style_plotly(
          xaxis = list(title = "Mean Predicted Probability (10 Quantile Bins)", range = c(0, max_xy), gridcolor = "#E2E8F0"),
          yaxis = list(title = "Observed Empirical Frequency", range = c(0, max_xy), gridcolor = "#E2E8F0"),
          shapes = list(list(type = "line", x0 = 0, x1 = max_xy, y0 = 0, y1 = max_xy,
                             line = list(dash = "dash", color = "#334155", width = 1.5))),
          legend = list(orientation = "h", x = 0, y = -0.25),
          margin = list(t = 8, b = 75, l = 55, r = 15)
        )
    })

    output$tbl_ml_summary <- renderDT({
      d_show <- sum_df %>%
        transmute(
          Model = model,
          `Macro-F1` = round(macro_f1, 4),
          `Balanced Acc` = round(balanced_accuracy, 4),
          `Fatal Prec` = round(fatal_precision, 4),
          `Fatal Recall` = round(fatal_recall, 4),
          `Fatal PR-AUC` = round(fatal_pr_auc, 4),
          `Serious PR-AUC` = round(serious_pr_auc, 4),
          `Macro ROC-AUC` = round(macro_roc_auc, 4),
          `Log-Loss` = round(log_loss, 4),
          `Brier` = round(brier_score, 4),
          `Fatal ECE` = round(fatal_ece, 5),
          Accuracy = round(accuracy, 4)
        )
      datatable(d_show, rownames = FALSE, options = list(pageLength = 10, scrollX = TRUE))
    })
  })
}
