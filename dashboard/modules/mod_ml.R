# ==============================================================================
# Module 5: Machine Learning (Model Comparison, Confusion Matrices, PR/ROC & SHAP)
# ==============================================================================

mod_ml_ui <- function(id) {
  ns <- NS(id)
  tagList(
    div(
      class = "callout-scope",
      tags$strong("Multi-Objective Model Evaluation (Untouched 2025 Holdout, n = 101,525; B = 2,000 Bootstrap CIs): "),
      "No single model is universally best across all criteria: ",
      tags$strong("XGBoost (Unweighted + OOF Threshold)"), " leads overall Macro-F1 (0.432); ",
      tags$strong("XGBoost (Weighted, γ=0.75)"), " leads Balanced Accuracy (0.473, 30.2% Fatal Recall); ",
      tags$strong("XGBoost (Inside-Fold Downsampled)"), " leads non-trivial Fatal Precision (13.0%); and ",
      tags$strong("XGBoost (Unweighted)"), " leads probability calibration (Log-Loss = 0.589, Fatal ECE = 0.00078) and ranking (Fatal PR-AUC = 0.0722, Macro ROC-AUC = 0.712)."
    ),
    fluidRow(
      box(
        title = "2025 Holdout Model Performance Comparison (95% Bootstrap CIs, B = 2,000)",
        status = "primary", width = 7,
        selectInput(ns("metric_sel"), "Select Evaluation Metric:",
                    choices = c(
                      "Macro-F1 (3-Class)"                = "macro_f1",
                      "Balanced Accuracy"                 = "balanced_accuracy",
                      "Fatal PR-AUC (Prev = 0.0143)"      = "fatal_pr_auc",
                      "Serious PR-AUC (Prev = 0.2481)"    = "serious_pr_auc",
                      "Macro OvR ROC-AUC"                 = "macro_roc_auc",
                      "Multiclass Log-Loss (Lower=Better)"= "log_loss"
                    ), selected = "macro_f1"),
        plotlyOutput(ns("plot_ml_comp"), height = "340px")
      ),
      box(
        title = "Row-Normalized Confusion Matrix (Untouched 2025 Test Set)",
        status = "danger", width = 5,
        selectInput(ns("cm_model"), "Select Model:",
                    choices = unique(ML_BUNDLE$cm_2025$model),
                    selected = "XGBoost (Unweighted + OOF Threshold)"),
        plotlyOutput(ns("plot_cm"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = "Feature Importance (Predictive Associations — Not Causal Effects)",
        status = "success", width = 6,
        radioButtons(ns("imp_type"), "Importance Method:",
                     choices = c("XGBoost Exact TreeSHAP (Fatal vs Serious)" = "shap",
                                 "Random Forest (ranger) Permutation"        = "ranger"),
                     selected = "shap", inline = TRUE),
        plotlyOutput(ns("plot_imp"), height = "340px")
      ),
      box(
        title = "Probability Calibration Curves on Untouched 2025 Test Set",
        status = "warning", width = 6,
        radioButtons(ns("cal_class"), "Severity Class:",
                     choices = c("Fatal", "Serious", "Slight"), selected = "Fatal", inline = TRUE),
        plotlyOutput(ns("plot_cal"), height = "340px")
      )
    ),
    fluidRow(
      box(
        title = "Complete 2025 Holdout Evaluation Table (All 10 Models & Baselines)",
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
          marker = list(color = "#1D4ED8", size = 10),
          error_x = list(type = "data", symmetric = FALSE, array = hi - df_p$val, arrayminus = df_p$val - lo, color = "#475569"),
          hovertemplate = "<b>%{y}</b><br>Estimate: %{x:.4f}<extra></extra>"
        ) %>%
          layout(xaxis = list(title = mcol), yaxis = list(title = ""), margin = list(l = 220, t = 10))
      } else {
        df_p_ll <- df_p %>% filter(val < 5) # Exclude clipped 9.06 majority log-loss so trained models are readable
        plot_ly(
          df_p_ll, y = ~model, x = ~val, type = "bar", orientation = "h",
          marker = list(color = "#0F766E"),
          hovertemplate = "<b>%{y}</b><br>Log-Loss: %{x:.4f}<extra></extra>"
        ) %>%
          layout(xaxis = list(title = "Multiclass Log-Loss (Lower = Better; Majority Baseline = 9.064 omitted for scale)"),
                 yaxis = list(title = ""), margin = list(l = 220, t = 10))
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
        colorscale = list(c(0, "#F1F5F9"), c(1, "#1E3A8A")),
        text = ~txt, texttemplate = "%{text}",
        hovertemplate = "<b>Actual %{y} -> Predicted %{x}</b><br>Row Share: %{z:.2f}%<extra></extra>"
      ) %>%
        layout(
          xaxis = list(title = "Predicted Severity"),
          yaxis = list(title = "Observed STATS19 Severity"),
          margin = list(t = 15, b = 45, l = 70)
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
          add_bars(y = ~lbl, x = ~shap_fatal, name = "Fatal Mean |SHAP|", orientation = "h", marker = list(color = "#DC2626")) %>%
          add_bars(y = ~lbl, x = ~shap_serious, name = "Serious Mean |SHAP|", orientation = "h", marker = list(color = "#D97706")) %>%
          layout(
            barmode = "group",
            xaxis = list(title = "Mean |TreeSHAP| (Conditional Log-Odds Scale)"),
            yaxis = list(title = ""),
            legend = list(orientation = "h", x = 0.15, y = -0.22),
            margin = list(l = 160, t = 10, b = 55)
          )
      } else {
        top12 <- imp_df %>%
          arrange(desc(ranger_perm_importance)) %>%
          slice_head(n = 12) %>%
          mutate(lbl = str_replace_all(feature, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title())
        top12$lbl <- factor(top12$lbl, levels = rev(top12$lbl))
        plot_ly(
          top12, y = ~lbl, x = ~ranger_perm_importance, type = "bar", orientation = "h",
          marker = list(color = "#0F766E"),
          hovertemplate = "<b>%{y}</b><br>Permutation Importance: %{x:.5f}<extra></extra>"
        ) %>%
          layout(
            xaxis = list(title = "Random Forest (ranger) Permutation Importance"),
            yaxis = list(title = ""),
            margin = list(l = 160, t = 10, b = 40)
          )
      }
    })

    output$plot_cal <- renderPlotly({
      sub_cal <- cal_df %>% filter(class == input$cal_class)
      max_xy <- max(c(sub_cal$mean_pred, sub_cal$obs_rate), na.rm = TRUE) * 1.05
      plot_ly(
        sub_cal, x = ~mean_pred, y = ~obs_rate, color = ~model,
        type = "scatter", mode = "lines+markers",
        hovertemplate = "<b>%{fullData.name}</b><br>Mean Pred Prob: %{x:.4f}<br>Observed Freq: %{y:.4f}<extra></extra>"
      ) %>%
        layout(
          xaxis = list(title = "Mean Predicted Probability (10 Quantile Bins)", range = c(0, max_xy)),
          yaxis = list(title = "Observed Empirical Frequency", range = c(0, max_xy)),
          shapes = list(list(type = "line", x0 = 0, x1 = max_xy, y0 = 0, y1 = max_xy,
                             line = list(dash = "dash", color = "#334155"))),
          legend = list(orientation = "h", x = 0, y = -0.25),
          margin = list(t = 10, b = 75)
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
