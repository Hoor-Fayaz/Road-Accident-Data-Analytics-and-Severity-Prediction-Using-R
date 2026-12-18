# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: R/model_evaluation.R
# Phase 7: Untouched 2025 Test Evaluation, Calibration, Sensitivity, SHAP & Plots
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(readr)
  library(stringr)
  library(forcats)
  library(ggplot2)
  library(cowplot)
  library(scales)
  library(recipes)
  library(rpart)
  library(rpart.plot)
  library(ranger)
  library(xgboost)
  library(Matrix)
  library(yardstick)
  library(pROC)
  library(parallel)
})

t_start <- proc.time()
set.seed(2026)

dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/figures", showWarnings = FALSE, recursive = TRUE)

CLASSES <- c("Slight", "Serious", "Fatal")
RAW_MD5_EXPECTED     <- "c76b8e8001631355369365a41d703994"
CLEANED_MD5_EXPECTED <- "9e523a3f08fee5d011894862e35a2893"

message("[Phase 7 Eval] Loading saved models and untouched 2025 predictions...")
pred_bundle <- readRDS("models/test_2025_predictions.rds")
rec_bundle  <- readRDS("models/ml_recipe_preproc.rds")
mlg_bundle  <- readRDS("models/model_multinom.rds")
rpt_bundle  <- readRDS("models/model_rpart.rds")
ran_bundle  <- readRDS("models/model_ranger.rds")
xgb_bundle  <- readRDS("models/model_xgboost.rds")
cv_tuning   <- read_csv("outputs/tables/ml_cv_tuning_results.csv", show_col_types = FALSE)

test_meta    <- pred_bundle$test_meta
prob_mats    <- pred_bundle$prob_mats
custom_preds <- pred_bundle$custom_preds
y_true       <- test_meta$target_severity
y_true_chr   <- as.character(y_true)
n_test       <- nrow(test_meta)

stopifnot(n_test == 101525L, all(test_meta$year == 2025L))

# ==============================================================================
# 1. EXACT METRIC, ECE, CONFUSION MATRIX & BOOTSTRAP HELPERS
# ==============================================================================
compute_ece_binary <- function(y_bin_int, probs, n_bins = 10L) {
  breaks <- seq(0, 1, length.out = n_bins + 1L)
  bins <- cut(probs, breaks = breaks, include.lowest = TRUE, labels = FALSE)
  n <- length(probs)
  ece <- 0
  for (b in seq_len(n_bins)) {
    idx <- which(bins == b)
    if (length(idx) > 0L) {
      ece <- ece + (length(idx) / n) * abs(mean(y_bin_int[idx]) - mean(probs[idx]))
    }
  }
  ece
}

get_pred_class <- function(mname, pm) {
  if (!is.null(custom_preds[[mname]])) {
    return(as.character(custom_preds[[mname]]))
  }
  CLASSES[max.col(pm[, CLASSES, drop = FALSE], ties.method = "first")]
}

compute_full_eval <- function(y_chr, pm, pred_chr, model_name) {
  n <- length(y_chr)
  pm <- as.matrix(pm[, CLASSES, drop = FALSE])

  per_cls <- lapply(CLASSES, function(cl) {
    tp <- sum(y_chr == cl & pred_chr == cl)
    fp <- sum(y_chr != cl & pred_chr == cl)
    fn <- sum(y_chr == cl & pred_chr != cl)
    tn <- sum(y_chr != cl & pred_chr != cl)
    prec <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
    rec  <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
    spec <- ifelse(tn + fp == 0, 0, tn / (tn + fp))
    f1   <- ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))

    y_bin_fac <- factor(ifelse(y_chr == cl, "pos", "neg"), levels = c("pos", "neg"))
    y_bin_int <- as.integer(y_chr == cl)

    # Constant-probability edge case (Majority / Stratified Random)
    if (length(unique(pm[, cl])) <= 1L) {
      pr_val  <- mean(y_bin_int)
      roc_val <- 0.5
    } else {
      pr_val  <- yardstick::pr_auc_vec(truth = y_bin_fac, estimate = pm[, cl], event_level = "first")
      roc_val <- yardstick::roc_auc_vec(truth = y_bin_fac, estimate = pm[, cl], event_level = "first")
    }
    ece_val <- compute_ece_binary(y_bin_int, pm[, cl], n_bins = 10L)

    tibble(
      model = model_name, class = cl,
      support = sum(y_bin_int), prevalence = mean(y_bin_int),
      tp = tp, fp = fp, fn = fn, tn = tn,
      precision = prec, recall = rec, specificity = spec, f1 = f1,
      pr_auc = pr_val, roc_auc = roc_val, ece = ece_val
    )
  }) %>% bind_rows()

  # Cohen's Kappa
  cm_tbl <- table(factor(y_chr, levels = CLASSES), factor(pred_chr, levels = CLASSES))
  po <- sum(diag(cm_tbl)) / n
  pe <- sum(rowSums(cm_tbl) * colSums(cm_tbl)) / (n^2)
  kappa_val <- ifelse(abs(1 - pe) < 1e-12, 0, (po - pe) / (1 - pe))

  # Log-Loss & Brier
  eps <- 1e-15
  p_clip <- pmin(pmax(pm, eps), 1 - eps)
  idx_mat <- cbind(seq_len(n), match(y_chr, CLASSES))
  log_loss <- -mean(log(p_clip[idx_mat]))
  y_onehot <- matrix(0, nrow = n, ncol = 3L)
  y_onehot[idx_mat] <- 1
  brier <- mean(rowSums((pm - y_onehot)^2))

  summary_row <- tibble(
    model             = model_name,
    accuracy          = po,
    balanced_accuracy = mean(per_cls$recall),
    macro_f1          = mean(per_cls$f1),
    cohen_kappa       = kappa_val,
    macro_roc_auc     = mean(per_cls$roc_auc),
    macro_pr_auc      = mean(per_cls$pr_auc),
    fatal_precision   = per_cls$precision[per_cls$class == "Fatal"],
    fatal_recall      = per_cls$recall[per_cls$class == "Fatal"],
    fatal_f1          = per_cls$f1[per_cls$class == "Fatal"],
    fatal_pr_auc      = per_cls$pr_auc[per_cls$class == "Fatal"],
    fatal_roc_auc     = per_cls$roc_auc[per_cls$class == "Fatal"],
    fatal_ece         = per_cls$ece[per_cls$class == "Fatal"],
    serious_precision = per_cls$precision[per_cls$class == "Serious"],
    serious_recall    = per_cls$recall[per_cls$class == "Serious"],
    serious_f1        = per_cls$f1[per_cls$class == "Serious"],
    serious_pr_auc    = per_cls$pr_auc[per_cls$class == "Serious"],
    slight_f1         = per_cls$f1[per_cls$class == "Slight"],
    log_loss          = log_loss,
    brier_score       = brier,
    mean_ece          = mean(per_cls$ece)
  )

  # Tidy confusion matrix
  cm_df <- as_tibble(cm_tbl, .name_repair = "minimal")
  names(cm_df) <- c("actual", "predicted", "n")
  cm_df <- cm_df %>%
    group_by(actual) %>%
    mutate(row_total = sum(n), row_pct = 100 * n / row_total) %>%
    ungroup() %>%
    mutate(model = model_name) %>%
    select(model, actual, predicted, n, row_total, row_pct)

  list(summary = summary_row, per_class = per_cls, cm = cm_df)
}

# ==============================================================================
# 2. COMPUTE POINT ESTIMATES FOR ALL 10 MODELS ON UNTOUCHED 2025 TEST SET
# ==============================================================================
message("[Phase 7 Eval] Evaluating all 10 models on untouched 2025 test set (n = 101,525)...")
eval_objs <- lapply(names(prob_mats), function(mname) {
  pm <- prob_mats[[mname]]
  pc <- get_pred_class(mname, pm)
  compute_full_eval(y_true_chr, pm, pc, mname)
})
names(eval_objs) <- names(prob_mats)

summary_2025   <- bind_rows(lapply(eval_objs, `[[`, "summary"))
per_class_2025 <- bind_rows(lapply(eval_objs, `[[`, "per_class"))
cm_2025        <- bind_rows(lapply(eval_objs, `[[`, "cm"))

# ==============================================================================
# 3. STRATIFIED BOOTSTRAP 95% CIs (B = 2,000, PARALLEL VECTORIZED EXACT)
# ==============================================================================
message("[Phase 7 Eval] Running stratified nonparametric bootstrap (B = 2,000) for 95% CIs...")
B <- 2000L
N_CORES <- max(1L, min(6L, parallel::detectCores(logical = TRUE)))

fast_roc_auc <- function(y_bin, score) {
  n1 <- sum(y_bin == 1L)
  n0 <- length(y_bin) - n1
  if (n1 == 0L || n0 == 0L || length(unique(score)) <= 1L) return(0.5)
  r <- rank(score, ties.method = "average")
  (sum(r[y_bin == 1L]) - n1 * (n1 + 1) / 2) / (as.numeric(n1) * as.numeric(n0))
}

fast_pr_auc <- function(y_bin, score) {
  n_pos <- sum(y_bin == 1L)
  if (n_pos == 0L) return(0)
  if (length(unique(score)) <= 1L) return(n_pos / length(y_bin))
  ord <- order(score, decreasing = TRUE)
  y_ord <- y_bin[ord]
  s_ord <- score[ord]
  change <- c(which(diff(s_ord) != 0), length(s_ord))
  tp <- cumsum(y_ord)[change]
  rec <- tp / n_pos
  prec <- tp / change
  rec_full  <- c(0, rec)
  prec_full <- c(1, prec)
  sum(diff(rec_full) * (prec_full[-length(prec_full)] + prec_full[-1]) / 2)
}

y_int_true <- match(y_true_chr, CLASSES)
idx_1 <- which(y_int_true == 1L)
idx_2 <- which(y_int_true == 2L)
idx_3 <- which(y_int_true == 3L)

model_names <- names(prob_mats)
pred_int_list <- lapply(model_names, function(mname) {
  match(get_pred_class(mname, prob_mats[[mname]]), CLASSES)
})
names(pred_int_list) <- model_names

chunk_size <- ceiling(B / N_CORES)
chunks <- split(seq_len(B), ceiling(seq_len(B) / chunk_size))
cl_boot <- parallel::makeCluster(N_CORES)
parallel::clusterExport(
  cl_boot,
  varlist = c("y_int_true", "idx_1", "idx_2", "idx_3", "prob_mats",
              "pred_int_list", "model_names", "fast_roc_auc", "fast_pr_auc"),
  envir = environment()
)
chunk_res <- parallel::parLapply(cl_boot, chunks, function(b_ids) {
  n_b <- length(b_ids)
  out_list <- lapply(model_names, function(m) {
    matrix(NA_real_, nrow = n_b, ncol = 5L,
           dimnames = list(NULL, c("macro_f1", "bal_acc", "fatal_pr_auc", "serious_pr_auc", "macro_roc_auc")))
  })
  names(out_list) <- model_names
  for (j in seq_len(n_b)) {
    b <- b_ids[j]
    set.seed(202600L + b)
    ii <- c(
      sample(idx_1, length(idx_1), replace = TRUE),
      sample(idx_2, length(idx_2), replace = TRUE),
      sample(idx_3, length(idx_3), replace = TRUE)
    )
    yb <- y_int_true[ii]
    yb1 <- as.integer(yb == 1L); yb2 <- as.integer(yb == 2L); yb3 <- as.integer(yb == 3L)
    for (mname in model_names) {
      pb <- pred_int_list[[mname]][ii]
      pm <- prob_mats[[mname]]
      f1s <- numeric(3L); recs <- numeric(3L)
      for (c_id in 1:3) {
        tp <- sum(yb == c_id & pb == c_id)
        fp <- sum(yb != c_id & pb == c_id)
        fn <- sum(yb == c_id & pb != c_id)
        recs[c_id] <- ifelse(tp + fn == 0L, 0, tp / (tp + fn))
        f1s[c_id]  <- ifelse(2L * tp + fp + fn == 0L, 0, 2 * tp / (2 * tp + fp + fn))
      }
      if (mname %in% c("Majority Baseline (All-Slight)", "Stratified Prior Random Baseline")) {
        fat_pr <- mean(yb3); ser_pr <- mean(yb2); m_roc <- 0.5
      } else {
        fat_pr <- fast_pr_auc(yb3, pm[ii, 3])
        ser_pr <- fast_pr_auc(yb2, pm[ii, 2])
        m_roc  <- (fast_roc_auc(yb1, pm[ii, 1]) + fast_roc_auc(yb2, pm[ii, 2]) + fast_roc_auc(yb3, pm[ii, 3])) / 3
      }
      out_list[[mname]][j, ] <- c(mean(f1s), mean(recs), fat_pr, ser_pr, m_roc)
    }
  }
  out_list
})
parallel::stopCluster(cl_boot)

boot_raw_store <- lapply(model_names, function(mname) {
  do.call(rbind, lapply(chunk_res, `[[`, mname))
})
names(boot_raw_store) <- model_names

boot_ci_list <- lapply(model_names, function(mname) {
  mat_b <- boot_raw_store[[mname]]
  tibble(
    model = mname,
    macro_f1_ci_low        = unname(quantile(mat_b[, "macro_f1"], 0.025)),
    macro_f1_ci_high       = unname(quantile(mat_b[, "macro_f1"], 0.975)),
    bal_acc_ci_low         = unname(quantile(mat_b[, "bal_acc"], 0.025)),
    bal_acc_ci_high        = unname(quantile(mat_b[, "bal_acc"], 0.975)),
    fatal_pr_auc_ci_low    = unname(quantile(mat_b[, "fatal_pr_auc"], 0.025)),
    fatal_pr_auc_ci_high   = unname(quantile(mat_b[, "fatal_pr_auc"], 0.975)),
    serious_pr_auc_ci_low  = unname(quantile(mat_b[, "serious_pr_auc"], 0.025)),
    serious_pr_auc_ci_high = unname(quantile(mat_b[, "serious_pr_auc"], 0.975)),
    macro_roc_auc_ci_low   = unname(quantile(mat_b[, "macro_roc_auc"], 0.025)),
    macro_roc_auc_ci_high  = unname(quantile(mat_b[, "macro_roc_auc"], 0.975))
  )
})
names(boot_ci_list) <- model_names

summary_2025 <- summary_2025 %>%
  left_join(bind_rows(boot_ci_list), by = "model")

write_csv(summary_2025, "outputs/tables/ml_model_comparison_2025.csv")
write_csv(per_class_2025, "outputs/tables/ml_per_class_metrics_2025.csv")
write_csv(cm_2025, "outputs/tables/ml_confusion_matrices_2025.csv")

# Paired bootstrap difference tests among key models
paired_pairs <- list(
  c("XGBoost (Weighted)", "Random Forest (Weighted)"),
  c("XGBoost (Weighted)", "Multinomial Logistic (Weighted)"),
  c("XGBoost (Unweighted + OOF Threshold)", "XGBoost (Weighted)"),
  c("XGBoost (Weighted)", "XGBoost (Inside-Fold Downsampled)"),
  c("XGBoost (Unweighted)", "Multinomial Logistic (Unweighted)")
)
paired_tests <- lapply(paired_pairs, function(pr) {
  m1 <- boot_raw_store[[pr[1]]]
  m2 <- boot_raw_store[[pr[2]]]
  lapply(colnames(m1), function(met) {
    d <- m1[, met] - m2[, met]
    tibble(
      model_a = pr[1], model_b = pr[2], metric = met,
      mean_diff = mean(d),
      ci_low = unname(quantile(d, 0.025)),
      ci_high = unname(quantile(d, 0.975)),
      prop_a_gt_b = mean(d > 0)
    )
  }) %>% bind_rows()
}) %>% bind_rows()
write_csv(paired_tests, "outputs/tables/ml_paired_bootstrap_tests_2025.csv")

# ==============================================================================
# 4. PROBABILITY CALIBRATION CURVES (EVALUATION ONLY - ZERO REFIT ON 2025)
# ==============================================================================
message("[Phase 7 Eval] Computing 2025 probability calibration curves...")
cal_models <- c(
  "Multinomial Logistic (Unweighted)",
  "XGBoost (Unweighted)",
  "XGBoost (Weighted)",
  "Random Forest (Weighted)",
  "XGBoost (Inside-Fold Downsampled)"
)

cal_curve_df <- lapply(cal_models, function(mname) {
  pm <- prob_mats[[mname]]
  lapply(CLASSES, function(cl) {
    p <- pm[, cl]
    y_bin <- as.integer(y_true_chr == cl)
    # 10 quantile bins for informative calibration across skewed probabilities
    qs <- unique(quantile(p, probs = seq(0, 1, length.out = 11L)))
    if (length(qs) < 3L) return(NULL)
    b <- cut(p, breaks = qs, include.lowest = TRUE, labels = FALSE)
    tibble(prob = p, y = y_bin, bin = b) %>%
      group_by(bin) %>%
      summarise(n = n(), mean_pred = mean(prob), obs_rate = mean(y), .groups = "drop") %>%
      mutate(model = mname, class = cl)
  }) %>% bind_rows()
}) %>% bind_rows()
write_csv(cal_curve_df, "outputs/tables/ml_calibration_curves_2025.csv")

# ==============================================================================
# 5. COMPLETE-SUBSTANTIVE-RECORD SENSITIVITY AUDIT ("Unknown" REPORTING PROXY)
# ==============================================================================
message("[Phase 7 Eval] Running Complete-Substantive-Record sensitivity audit on 2025...")
unk_check_cols <- c(
  "weather_clean", "road_surface_clean", "light_conditions_clean",
  "road_type_clean", "junction_detail_clean", "junction_control_clean",
  "pedestrian_crossing_clean", "special_conditions_clean", "carriageway_hazards_clean"
)
has_any_unknown <- apply(
  test_meta[, unk_check_cols], 1,
  function(row_vals) any(grepl("Unknown|Unallocated", as.character(row_vals), ignore.case = TRUE))
)
idx_substantive <- which(!has_any_unknown)
idx_with_unk    <- which(has_any_unknown)
message(sprintf("  2025 Complete-Substantive records: %d (%.2f%%) | Records with >=1 Unknown: %d (%.2f%%)",
                length(idx_substantive), 100 * length(idx_substantive) / n_test,
                length(idx_with_unk), 100 * length(idx_with_unk) / n_test))

sens_models <- c(
  "Majority Baseline (All-Slight)",
  "Multinomial Logistic (Unweighted)",
  "Multinomial Logistic (Weighted)",
  "Decision Tree (Weighted)",
  "Random Forest (Weighted)",
  "XGBoost (Unweighted)",
  "XGBoost (Weighted)",
  "XGBoost (Inside-Fold Downsampled)",
  "XGBoost (Unweighted + OOF Threshold)"
)

sens_df <- lapply(sens_models, function(mname) {
  pm <- prob_mats[[mname]]
  pc <- get_pred_class(mname, pm)
  bind_rows(
    compute_full_eval(y_true_chr, pm, pc, mname)$summary %>%
      mutate(subset = "Full_2025_Test", n_rows = n_test),
    compute_full_eval(y_true_chr[idx_substantive], pm[idx_substantive, , drop = FALSE], pc[idx_substantive], mname)$summary %>%
      mutate(subset = "Complete_Substantive_2025", n_rows = length(idx_substantive)),
    compute_full_eval(y_true_chr[idx_with_unk], pm[idx_with_unk, , drop = FALSE], pc[idx_with_unk], mname)$summary %>%
      mutate(subset = "Has_Unknown_Code_2025", n_rows = length(idx_with_unk))
  )
}) %>% bind_rows() %>%
  select(model, subset, n_rows, macro_f1, balanced_accuracy, fatal_precision, fatal_recall,
         fatal_pr_auc, serious_pr_auc, macro_roc_auc, log_loss, accuracy)
write_csv(sens_df, "outputs/tables/ml_unknown_proxy_sensitivity_2025.csv")

# ==============================================================================
# 6. INTERPRETABILITY: RANGER PERMUTATION, XGBOOST EXACT TREESHAP, MULTINOM ORs
# ==============================================================================
message("[Phase 7 Eval] Extracting Ranger permutation importance, XGBoost exact TreeSHAP & Multinomial ORs...")

# 6.1 Ranger permutation importance (21 parent features)
ran_imp <- tibble(
  feature = names(ran_bundle$weighted$variable.importance),
  ranger_perm_importance = as.numeric(ran_bundle$weighted$variable.importance)
) %>% arrange(desc(ranger_perm_importance))

# 6.2 XGBoost exact TreeSHAP on stratified 2025 sample (n = 10,000: all 1,453 Fatal + 3,547 Serious + 5,000 Slight)
bst_u <- xgb.load.raw(xgb_bundle$unweighted_raw)
bst_w <- xgb.load.raw(xgb_bundle$weighted_raw)

set.seed(2026)
idx_f_te <- which(y_true_chr == "Fatal")
idx_s_te <- sample(which(y_true_chr == "Serious"), 3547L, replace = FALSE)
idx_l_te <- sample(which(y_true_chr == "Slight"), 5000L, replace = FALSE)
shap_idx <- sort(c(idx_f_te, idx_s_te, idx_l_te))

te_xgb_df <- bake(rec_bundle$xgb, new_data = test_meta[shap_idx, ])
xgb_cols <- xgb_bundle$xgb_feat_names
X_shap <- Matrix::Matrix(as.matrix(te_xgb_df[, xgb_cols]), sparse = TRUE)

# In xgboost 3.2.1.1, predcontrib returns [n, 3, p+1] array (dim 2 = Slight/Serious/Fatal, dim 3 = features + BIAS)
shap_arr <- predict(bst_u, newdata = X_shap, predcontrib = TRUE)
stopifnot(length(dim(shap_arr)) == 3L, dim(shap_arr)[1] == length(shap_idx), dim(shap_arr)[2] == 3L)

# Map each one-hot dummy column back to its parent feature (from the 21 selected predictors)
parent_feats <- names(ran_bundle$weighted$variable.importance)
map_to_parent <- function(col_nm) {
  # Exact match first
  if (col_nm %in% parent_feats) return(col_nm)
  # Longest prefix match (parent_feature + "_")
  matches <- parent_feats[startsWith(col_nm, paste0(parent_feats, "_"))]
  if (length(matches) > 0L) return(matches[which.max(nchar(matches))])
  return(col_nm)
}
parent_map <- vapply(xgb_cols, map_to_parent, character(1))

# Sum SHAP values within each parent feature per observation (additivity of SHAP!), then take mean(|SHAP|)
shap_parent_summary <- lapply(parent_feats, function(pf) {
  cols_idx <- which(parent_map == pf)
  if (length(cols_idx) == 0L) {
    return(tibble(feature = pf, shap_slight = 0, shap_serious = 0, shap_fatal = 0, shap_overall = 0))
  }
  s_slight  <- if (length(cols_idx) == 1L) shap_arr[, 1, cols_idx] else rowSums(shap_arr[, 1, cols_idx, drop = FALSE])
  s_serious <- if (length(cols_idx) == 1L) shap_arr[, 2, cols_idx] else rowSums(shap_arr[, 2, cols_idx, drop = FALSE])
  s_fatal   <- if (length(cols_idx) == 1L) shap_arr[, 3, cols_idx] else rowSums(shap_arr[, 3, cols_idx, drop = FALSE])
  tibble(
    feature      = pf,
    shap_slight  = mean(abs(s_slight)),
    shap_serious = mean(abs(s_serious)),
    shap_fatal   = mean(abs(s_fatal)),
    shap_overall = mean(abs(s_slight) + abs(s_serious) + abs(s_fatal)) / 3
  )
}) %>% bind_rows()

# Also audit how much Fatal SHAP comes specifically from "Unknown" dummy columns vs substantive columns
is_unk_dummy <- grepl("Unknown|Unallocated", xgb_cols, ignore.case = TRUE)
unk_shap_fatal_share <- sum(colMeans(abs(shap_arr[, 3, which(is_unk_dummy), drop = FALSE]))) /
                        sum(colMeans(abs(shap_arr[, 3, seq_along(xgb_cols), drop = FALSE])))
unk_shap_serious_share <- sum(colMeans(abs(shap_arr[, 2, which(is_unk_dummy), drop = FALSE]))) /
                          sum(colMeans(abs(shap_arr[, 2, seq_along(xgb_cols), drop = FALSE])))
message(sprintf("  TreeSHAP share attributable to 'Unknown' dummy levels: Fatal=%.2f%% | Serious=%.2f%%",
                100 * unk_shap_fatal_share, 100 * unk_shap_serious_share))

feat_imp_summary <- ran_imp %>%
  left_join(shap_parent_summary, by = "feature") %>%
  mutate(
    ranger_rank = rank(-ranger_perm_importance),
    shap_fatal_rank = rank(-shap_fatal),
    shap_overall_rank = rank(-shap_overall)
  ) %>%
  arrange(shap_overall_rank)
write_csv(feat_imp_summary, "outputs/tables/ml_feature_importance_summary.csv")

# 6.3 Multinomial Logistic Regression Odds Ratios (Unweighted, conditional log-odds vs Slight)
coefs <- coef(mlg_bundle$unweighted)
or_df <- lapply(rownames(coefs), function(cl) {
  b <- coefs[cl, ]
  tibble(
    contrast = paste0(cl, " vs Slight"),
    term = names(b),
    log_odds = as.numeric(b),
    odds_ratio = exp(as.numeric(b))
  )
}) %>% bind_rows() %>%
  filter(term != "(Intercept)") %>%
  arrange(contrast, desc(abs(log_odds)))
write_csv(or_df, "outputs/tables/ml_multinom_odds_ratios.csv")

# ==============================================================================
# 7. PUBLICATION-QUALITY FIGURES (300 DPI, FIGURES 26-31)
# ==============================================================================
message("[Phase 7 Eval] Generating 6 publication-quality Phase 7 figures (300 DPI)...")

theme_pub <- theme_minimal(base_size = 11) +
  theme(
    plot.title = element_text(face = "bold", size = 12.5, color = "#1B2A4A"),
    plot.subtitle = element_text(size = 9.5, color = "#4A5568"),
    plot.caption = element_text(size = 8.2, color = "#64748B", hjust = 0),
    panel.grid.minor = element_blank(),
    legend.position = "bottom",
    strip.text = element_text(face = "bold", size = 10)
  )

# --- FIGURE 26: Multi-Metric Model Comparison with 95% Bootstrap CIs ---
plot26_df <- summary_2025 %>%
  filter(model != "Stratified Prior Random Baseline") %>%
  mutate(
    model_short = recode(model,
      "Majority Baseline (All-Slight)"       = "Majority Baseline\n(All-Slight)",
      "Multinomial Logistic (Unweighted)"    = "Multinom Logistic\n(Unweighted)",
      "Multinomial Logistic (Weighted)"      = "Multinom Logistic\n(Weighted)",
      "Decision Tree (Weighted)"             = "Decision Tree\n(Weighted)",
      "Random Forest (Weighted)"             = "Random Forest\n(Weighted)",
      "XGBoost (Unweighted)"                 = "XGBoost\n(Unweighted)",
      "XGBoost (Weighted)"                   = "XGBoost\n(Weighted)",
      "XGBoost (Inside-Fold Downsampled)"    = "XGBoost\n(Downsampled)",
      "XGBoost (Unweighted + OOF Threshold)" = "XGBoost (Unwt +\nOOF Threshold)"
    ),
    model_short = factor(model_short, levels = rev(unique(model_short)))
  )

mk_ci_panel <- function(df_in, val_col, lo_col, hi_col, title_txt, col_hex, ref_line = NULL) {
  p <- ggplot(df_in, aes(x = .data[[val_col]], y = model_short)) +
    geom_errorbar(aes(xmin = .data[[lo_col]], xmax = .data[[hi_col]]), orientation = "y", width = 0.25, color = "#475569", linewidth = 0.6) +
    geom_point(size = 2.8, color = col_hex) +
    geom_text(aes(x = .data[[hi_col]], label = sprintf("%.3f", .data[[val_col]])), hjust = -0.22, size = 2.9, color = "#1E293B") +
    scale_x_continuous(expand = expansion(mult = c(0.05, 0.24))) +
    labs(title = title_txt, x = NULL, y = NULL) +
    theme_pub +
    theme(plot.title = element_text(size = 10.5))
  if (!is.null(ref_line)) p <- p + geom_vline(xintercept = ref_line, linetype = "dashed", color = "#DC2626", linewidth = 0.5)
  p
}

p26_a <- mk_ci_panel(plot26_df, "macro_f1", "macro_f1_ci_low", "macro_f1_ci_high", "A. Macro-F1 (3-Class)", "#1D4ED8")
p26_b <- mk_ci_panel(plot26_df, "balanced_accuracy", "bal_acc_ci_low", "bal_acc_ci_high", "B. Balanced Accuracy", "#0F766E", ref_line = 1/3)
p26_c <- mk_ci_panel(plot26_df, "fatal_pr_auc", "fatal_pr_auc_ci_low", "fatal_pr_auc_ci_high", "C. Fatal PR-AUC (Prev = 0.0143)", "#B91C1C", ref_line = 0.0143)
p26_d <- mk_ci_panel(plot26_df, "macro_roc_auc", "macro_roc_auc_ci_low", "macro_roc_auc_ci_high", "D. Macro OvR ROC-AUC", "#7C3AED", ref_line = 0.50)

fig26_grid <- plot_grid(p26_a, p26_b, p26_c, p26_d, ncol = 2, align = "hv")
fig26_title <- ggdraw() + draw_label(
  "Phase 7 Model Comparison on Untouched 2025 Holdout Test Set (n = 101,525)",
  fontface = "bold", size = 13.5, x = 0.02, hjust = 0, color = "#1B2A4A"
)
fig26_cap <- ggdraw() + draw_label(
  "Error bars show 95% stratified nonparametric bootstrap CIs (B = 2,000). Dashed lines indicate no-skill baselines (Balanced Acc = 0.333, Fatal Prev = 0.0143, ROC-AUC = 0.50).\nConditional severity prediction given a police-reported UK STATS19 collision; not exposure-adjusted road risk.",
  size = 8.3, x = 0.02, hjust = 0, color = "#64748B"
)
fig26 <- plot_grid(fig26_title, fig26_grid, fig26_cap, ncol = 1, rel_heights = c(0.06, 0.87, 0.07))
ggsave("outputs/figures/26_ml_model_comparison_2025.png", fig26, width = 12.5, height = 8.8, dpi = 300, bg = "white")

# --- FIGURE 27: Row-Normalized Confusion Matrices (4 Core Families) ---
cm_4 <- cm_2025 %>%
  filter(model %in% c(
    "Multinomial Logistic (Weighted)",
    "Decision Tree (Weighted)",
    "Random Forest (Weighted)",
    "XGBoost (Weighted)"
  )) %>%
  mutate(
    actual = factor(actual, levels = rev(CLASSES)),
    predicted = factor(predicted, levels = CLASSES),
    lbl = sprintf("%.1f%%\n(%s)", row_pct, comma(n))
  )

fig27 <- ggplot(cm_4, aes(x = predicted, y = actual, fill = row_pct)) +
  geom_tile(color = "white", linewidth = 0.9) +
  geom_text(aes(label = lbl, color = row_pct > 55), size = 3.2, fontface = "bold") +
  scale_color_manual(values = c("FALSE" = "#1E293B", "TRUE" = "white"), guide = "none") +
  scale_fill_gradient(low = "#F1F5F9", high = "#1E3A8A", limits = c(0, 100), name = "Row Recall (%)") +
  facet_wrap(~ model, ncol = 2) +
  labs(
    title = "Row-Normalized Confusion Matrices on Untouched 2025 Test Set (n = 101,525)",
    subtitle = "Each row sums to 100% (cell percentages = per-class recall / misclassification rates; counts in parentheses)",
    x = "Predicted Collision Severity", y = "Observed STATS19 Collision Severity",
    caption = "Models trained strictly on 2023-2024 (n = 205,185) with CV-selected tempered class weights. Evaluated once on 2025 holdout."
  ) +
  theme_pub +
  theme(panel.grid = element_blank())
ggsave("outputs/figures/27_ml_confusion_matrices_2025.png", fig27, width = 11.2, height = 8.2, dpi = 300, bg = "white")

# --- FIGURE 28: One-vs-Rest PR and ROC Curves (Fatal & Serious) ---
curve_models <- c(
  "Multinomial Logistic (Unweighted)",
  "Decision Tree (Weighted)",
  "Random Forest (Weighted)",
  "XGBoost (Unweighted)",
  "XGBoost (Weighted)"
)

pr_curve_df <- lapply(curve_models, function(mname) {
  pm <- prob_mats[[mname]]
  lapply(c("Fatal", "Serious"), function(cl) {
    y_bin <- factor(ifelse(y_true_chr == cl, "pos", "neg"), levels = c("pos", "neg"))
    cd <- yardstick::pr_curve(tibble(truth = y_bin, prob = pm[, cl]), truth, prob, event_level = "first")
    # Subsample curve points evenly for clean plotting (max 250 pts)
    keep <- unique(round(seq(1, nrow(cd), length.out = min(250L, nrow(cd)))))
    cd[keep, ] %>% mutate(model = mname, class = cl)
  }) %>% bind_rows()
}) %>% bind_rows()

roc_curve_df <- lapply(curve_models, function(mname) {
  pm <- prob_mats[[mname]]
  lapply(c("Fatal", "Serious"), function(cl) {
    y_bin <- factor(ifelse(y_true_chr == cl, "pos", "neg"), levels = c("pos", "neg"))
    cd <- yardstick::roc_curve(tibble(truth = y_bin, prob = pm[, cl]), truth, prob, event_level = "first")
    keep <- unique(round(seq(1, nrow(cd), length.out = min(250L, nrow(cd)))))
    cd[keep, ] %>% mutate(model = mname, class = cl)
  }) %>% bind_rows()
}) %>% bind_rows()

pal_models <- c(
  "Multinomial Logistic (Unweighted)" = "#64748B",
  "Decision Tree (Weighted)"          = "#D97706",
  "Random Forest (Weighted)"          = "#0F766E",
  "XGBoost (Unweighted)"              = "#1D4ED8",
  "XGBoost (Weighted)"                = "#DC2626"
)

prev_df <- tibble(class = c("Fatal", "Serious"), prev = c(mean(y_true_chr == "Fatal"), mean(y_true_chr == "Serious")))

p28_pr <- ggplot(pr_curve_df, aes(x = recall, y = precision, color = model)) +
  geom_line(linewidth = 0.85, alpha = 0.9) +
  geom_hline(data = prev_df, aes(yintercept = prev), linetype = "dashed", color = "#475569", linewidth = 0.5) +
  facet_wrap(~ class, scales = "free_y") +
  scale_color_manual(values = pal_models, name = NULL) +
  labs(title = "A. One-vs-Rest Precision-Recall Curves (Dashed = Class Prevalence)",
       x = "Recall (Sensitivity)", y = "Precision (PPV)") +
  theme_pub

p28_roc <- ggplot(roc_curve_df, aes(x = 1 - specificity, y = sensitivity, color = model)) +
  geom_line(linewidth = 0.85, alpha = 0.9) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#475569", linewidth = 0.5) +
  facet_wrap(~ class) +
  scale_color_manual(values = pal_models, name = NULL) +
  labs(title = "B. One-vs-Rest ROC Curves (Dashed = Random Classifier)",
       x = "False Positive Rate (1 - Specificity)", y = "True Positive Rate (Sensitivity)") +
  theme_pub

leg28 <- cowplot::get_legend(p28_pr + theme(legend.position = "bottom"))
fig28_body <- plot_grid(
  p28_pr + theme(legend.position = "none"),
  p28_roc + theme(legend.position = "none"),
  ncol = 1, align = "v"
)
fig28_title <- ggdraw() + draw_label(
  "One-vs-Rest Discrimination Curves for Fatal & Serious Severity (2025 Holdout Test)",
  fontface = "bold", size = 13, x = 0.02, hjust = 0, color = "#1B2A4A"
)
fig28 <- plot_grid(fig28_title, fig28_body, leg28, ncol = 1, rel_heights = c(0.06, 0.85, 0.09))
ggsave("outputs/figures/28_ml_pr_and_roc_curves_2025.png", fig28, width = 11.5, height = 8.6, dpi = 300, bg = "white")

# --- FIGURE 29: Feature Importance (Ranger Permutation + XGBoost Exact TreeSHAP) ---
top15_ran <- feat_imp_summary %>%
  arrange(desc(ranger_perm_importance)) %>%
  slice_head(n = 15) %>%
  mutate(feature_lbl = str_replace_all(feature, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title(),
         feature_lbl = factor(feature_lbl, levels = rev(feature_lbl)))

p29_a <- ggplot(top15_ran, aes(x = ranger_perm_importance, y = feature_lbl)) +
  geom_col(fill = "#0F766E", width = 0.72) +
  labs(title = "A. Random Forest (ranger) Permutation Importance",
       subtitle = "Top 15 pre-outcome parent features (2023-2024 training forest)",
       x = "Permutation Importance (Gini / Probability Drop)", y = NULL) +
  theme_pub

top15_shap <- feat_imp_summary %>%
  arrange(desc(shap_fatal + shap_serious)) %>%
  slice_head(n = 15) %>%
  mutate(feature_lbl = str_replace_all(feature, "_clean$", "") %>% str_replace_all("_", " ") %>% str_to_title(),
         feature_lbl = factor(feature_lbl, levels = rev(feature_lbl))) %>%
  select(feature_lbl, Fatal = shap_fatal, Serious = shap_serious) %>%
  pivot_longer(cols = c(Fatal, Serious), names_to = "severity_class", values_to = "mean_abs_shap")

p29_b <- ggplot(top15_shap, aes(x = mean_abs_shap, y = feature_lbl, fill = severity_class)) +
  geom_col(position = "dodge", width = 0.72) +
  scale_fill_manual(values = c("Fatal" = "#B91C1C", "Serious" = "#D97706"), name = "Target Class") +
  labs(title = "B. XGBoost Exact TreeSHAP (Mean |SHAP| Log-Odds)",
       subtitle = "Grouped parent-feature impact on 2025 stratified sample (n = 10,000)",
       x = "Mean |SHAP Value| (Conditional Log-Odds Scale)", y = NULL) +
  theme_pub

fig29_body <- plot_grid(p29_a, p29_b, ncol = 2, align = "h")
fig29_cap <- ggdraw() + draw_label(
  sprintf("Note: Predictive associations within police-reported STATS19 collisions (NOT causal effects). 'Unknown' reporting-proxy levels account for %.1f%% (Fatal) and %.1f%% (Serious) of total TreeSHAP.",
          100 * unk_shap_fatal_share, 100 * unk_shap_serious_share),
  size = 8.4, x = 0.02, hjust = 0, color = "#64748B"
)
fig29 <- plot_grid(fig29_body, fig29_cap, ncol = 1, rel_heights = c(0.93, 0.07))
ggsave("outputs/figures/29_ml_feature_importance_and_shap.png", fig29, width = 13.0, height = 6.8, dpi = 300, bg = "white")

# --- FIGURE 30: Calibration Curves & Class-Weight Tempering Trade-off ---
cal_plot_df <- cal_curve_df %>% filter(class %in% c("Fatal", "Serious"))
p30_a <- ggplot(cal_plot_df, aes(x = mean_pred, y = obs_rate, color = model)) +
  geom_abline(slope = 1, intercept = 0, linetype = "dashed", color = "#334155") +
  geom_line(linewidth = 0.85) +
  geom_point(size = 1.8) +
  facet_wrap(~ class, scales = "free") +
  scale_color_manual(values = c(
    "Multinomial Logistic (Unweighted)" = "#64748B",
    "XGBoost (Unweighted)"              = "#1D4ED8",
    "XGBoost (Weighted)"                = "#DC2626",
    "Random Forest (Weighted)"          = "#0F766E",
    "XGBoost (Inside-Fold Downsampled)" = "#9333EA"
  ), name = NULL) +
  labs(title = "A. Probability Calibration Curves on Untouched 2025 Test Set (10 Quantile Bins)",
       subtitle = "Unweighted models hug the diagonal; class weighting & downsampling systematically inflate minority predicted probabilities",
       x = "Mean Predicted Probability", y = "Observed Empirical Frequency") +
  theme_pub

# Panel B: CV tempering gamma trade-off for XGBoost (depth=6, mcw=20)
xgb_gamma_df <- cv_tuning %>%
  filter(model_family == "XGBoost", param1 == 6, param2 == 20) %>%
  select(gamma, `Macro-F1` = macro_f1, `Fatal Recall` = fatal_recall,
         `Fatal Precision` = fatal_precision, `Multiclass Log-Loss` = log_loss) %>%
  pivot_longer(-gamma, names_to = "metric", values_to = "value")

p30_b <- ggplot(xgb_gamma_df, aes(x = gamma, y = value, color = metric)) +
  geom_line(linewidth = 1.0) +
  geom_point(size = 2.6) +
  scale_x_continuous(breaks = c(0.0, 0.5, 0.75, 1.0)) +
  scale_color_manual(values = c(
    "Macro-F1" = "#1D4ED8", "Fatal Recall" = "#DC2626",
    "Fatal Precision" = "#0F766E", "Multiclass Log-Loss" = "#D97706"
  ), name = NULL) +
  labs(title = "B. Class-Weight Tempering (gamma) Trade-Off in 2023-2024 5-Fold CV (XGBoost depth=6)",
       subtitle = "Higher gamma boosts Fatal Recall at the cost of Fatal Precision and probability calibration (Log-Loss)",
       x = "Tempering Exponent (gamma: 0 = Unweighted, 1 = Full Inverse Frequency)", y = "CV Metric Value") +
  theme_pub

fig30 <- plot_grid(p30_a, p30_b, ncol = 1, rel_heights = c(0.55, 0.45))
ggsave("outputs/figures/30_ml_calibration_and_weight_tradeoff.png", fig30, width = 11.8, height = 9.0, dpi = 300, bg = "white")

# --- FIGURE 31: Pruned Decision Tree Diagram (rpart.plot) ---
png("outputs/figures/31_ml_decision_tree_rules.png", width = 12.5, height = 7.5, units = "in", res = 300)
# Prune slightly for clean visual readability (top rules)
rpt_vis <- rpart::prune(rpt_bundle$weighted, cp = max(rpt_bundle$best$param1, 0.0025))
rpart.plot::rpart.plot(
  rpt_vis,
  type = 2, extra = 104, under = TRUE, faclen = 16, varlen = 22,
  fallen.leaves = TRUE, box.palette = list("#DCFCE7", "#FEF3C7", "#FEE2E2"),
  main = "Interpretable Pruned Decision Tree Rules (Trained on 2023-2024, Weighted rpart)"
)
dev.off()

# ==============================================================================
# 8. COMPACT PHASE 8 SHINY DASHBOARD BUNDLE & METADATA AUDIT
# ==============================================================================
predictor_levels <- lapply(names(ran_bundle$weighted$variable.importance), function(col) {
  v <- test_meta[[col]]
  if (is.factor(v)) levels(v) else range(v, na.rm = TRUE)
})
names(predictor_levels) <- names(ran_bundle$weighted$variable.importance)

saveRDS(list(
  summary_2025     = summary_2025,
  per_class_2025   = per_class_2025,
  cm_2025          = cm_2025,
  val_2023_vs_2024 = read_csv("outputs/tables/ml_validation_2023_vs_2024.csv", show_col_types = FALSE),
  feat_importance  = feat_imp_summary,
  sensitivity_2025 = sens_df,
  cal_curves_2025  = cal_curve_df,
  multinom_or      = or_df,
  predictor_levels = predictor_levels,
  oof_multipliers  = pred_bundle$oof_multipliers,
  selected_configs = pred_bundle$selected_configs
), "models/phase7_dashboard_bundle.rds")

# Verify dataset immutability checksums
raw_md5_now     <- unname(tools::md5sum("data/raw/uk_stats19_collisions_2023_2025_enriched.csv"))
cleaned_md5_now <- unname(tools::md5sum("data/processed/cleaned_accidents.csv"))
stopifnot(raw_md5_now == RAW_MD5_EXPECTED, cleaned_md5_now == CLEANED_MD5_EXPECTED)

run_meta <- tibble(
  item = c(
    "r_version", "seed", "train_rows_2023_2024", "test_rows_2025",
    "n_predictors_selected", "n_features_excluded", "bootstrap_replicates",
    "complete_substantive_2025_n", "has_unknown_2025_n",
    "unk_shap_fatal_share_pct", "unk_shap_serious_share_pct",
    "raw_csv_md5", "raw_csv_md5_match",
    "cleaned_csv_md5", "cleaned_csv_md5_match",
    "train_runtime_sec", "eval_runtime_sec"
  ),
  value = c(
    R.version.string, "2026", "205185", "101525",
    "21", "58", as.character(B),
    as.character(length(idx_substantive)), as.character(length(idx_with_unk)),
    sprintf("%.2f", 100 * unk_shap_fatal_share), sprintf("%.2f", 100 * unk_shap_serious_share),
    raw_md5_now, as.character(raw_md5_now == RAW_MD5_EXPECTED),
    cleaned_md5_now, as.character(cleaned_md5_now == CLEANED_MD5_EXPECTED),
    sprintf("%.1f", pred_bundle$train_runtime_sec),
    sprintf("%.1f", as.numeric((proc.time() - t_start)["elapsed"]))
  )
)
write_csv(run_meta, "outputs/tables/ml_run_metadata.csv")

message("\n=== PHASE 7 SUMMARY (UNTOUCHED 2025 HOLDOUT TEST, n = 101,525) ===")
print(summary_2025 %>% select(model, macro_f1, balanced_accuracy, fatal_precision, fatal_recall,
                              fatal_pr_auc, macro_roc_auc, log_loss, brier_score, accuracy), n = Inf, width = Inf)
message(sprintf("\n[Phase 7 Eval] Completed cleanly in %.1f seconds. Both dataset MD5 checksums VERIFIED.",
                as.numeric((proc.time() - t_start)["elapsed"])))
