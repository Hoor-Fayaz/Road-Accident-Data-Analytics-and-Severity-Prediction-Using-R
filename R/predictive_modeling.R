# ==============================================================================
# Road Accident Data Analytics, Statistical Risk Assessment & Predictive Modeling
# File: R/predictive_modeling.R
# Phase 7: Machine Learning & Predictive Modeling (Training, CV & Prediction)
#
# Methodological Guarantees:
#   1. 100% Pure R; never modifies raw or cleaned datasets.
#   2. Strict 21-feature pre-outcome predictor set with automated leakage audit.
#   3. Strict temporal split: 2023-2024 Train/CV (205,185 rows) vs. 2025
#      untouched final holdout test set (101,525 rows).
#   4. All preprocessing (recipes), scaling, class weighting, resampling, and
#      threshold optimization are fitted strictly inside training folds.
#   5. Compares Majority Baseline, Unweighted Models, Tempered-Weighted Models,
#      Inside-Fold Downsampling, and OOF Threshold-Tuned Unweighted XGBoost.
# ==============================================================================

suppressPackageStartupMessages({
  library(dplyr)
  library(tidyr)
  library(tibble)
  library(readr)
  library(stringr)
  library(forcats)
  library(recipes)
  library(caret)
  library(nnet)
  library(rpart)
  library(ranger)
  library(xgboost)
  library(Matrix)
  library(yardstick)
  library(pROC)
})

t_start <- proc.time()
set.seed(2026)

dir.create("models", showWarnings = FALSE, recursive = TRUE)
dir.create("outputs/tables", showWarnings = FALSE, recursive = TRUE)

N_THREADS <- max(1L, parallel::detectCores(logical = TRUE))
CLASSES <- c("Slight", "Serious", "Fatal")
message(sprintf("[Phase 7] Starting predictive_modeling.R | Threads: %d | Seed: 2026", N_THREADS))

# ==============================================================================
# 1. LOAD CLEANED DATASET & RUN AUTOMATED 79-COLUMN LEAKAGE AUDIT
# ==============================================================================
cleaned_rds_path <- "data/processed/cleaned_accidents.rds"
raw_csv_path     <- "data/raw/uk_stats19_collisions_2023_2025_enriched.csv"
cleaned_csv_path <- "data/processed/cleaned_accidents.csv"
manifest_path    <- "outputs/tables/ml_feature_role_manifest.csv"

stopifnot(file.exists(cleaned_rds_path), file.exists(manifest_path))
df <- readRDS(cleaned_rds_path)
manifest <- read_csv(manifest_path, show_col_types = FALSE)

stopifnot(nrow(df) == 306710L, ncol(df) == 79L)

selected_predictors <- c(
  # Road & Site Geometry (9)
  "speed_limit_clean",
  "urban_rural_clean",
  "first_road_class_clean",
  "road_type_clean",
  "junction_detail_clean",
  "junction_control_clean",
  "pedestrian_crossing_clean",
  "special_conditions_clean",
  "carriageway_hazards_clean",
  # Environment & Lighting (3)
  "light_conditions_clean",
  "weather_clean",
  "road_surface_clean",
  # Vehicle Composition (6)
  "number_of_vehicles",
  "primary_vehicle_type_clean",
  "involves_motorcycle",
  "involves_hgv",
  "involves_pedal_cycle",
  "vehicle_age_band",
  # Temporal Context (3)
  "hour",
  "day_of_week_ordered",
  "month_name"
)

forbidden_post_outcome <- c(
  "number_of_casualties", "post_outcome_casualties",
  "did_police_officer_attend_scene_of_accident", "post_outcome_police_attended"
)
target_cols <- c("target_severity", "collision_severity", "target_ksi_binary")
full_dataset_scaled_cols <- c(
  "number_of_vehicles_zscore", "number_of_vehicles_minmax",
  "speed_limit_zscore", "speed_limit_minmax"
)
temporal_split_cols <- c("year")
collinear_rollup_cols <- c(
  "month", "season", "weekend_weekday", "time_of_day", "is_rush_hour",
  "speed_zone_category", "vehicle_count_group", "is_at_junction",
  "is_adverse_weather", "is_wet_or_icy_surface", "is_darkness"
)
jurisdiction_cols <- c(
  "police_force", "police_force_name",
  "local_authority_ons_district", "local_authority_district_name"
)
spatial_coord_cols <- c(
  "longitude", "latitude", "location_easting_osgr", "location_northing_osgr",
  "has_valid_coordinates"
)
id_timestamp_cols <- c(
  "collision_index", "collision_year", "date", "time", "day_of_week",
  "accident_date", "collision_time", "accident_datetime"
)

# Programmatic Leakage & Completeness Assertions
stopifnot(length(selected_predictors) == 21L)
stopifnot(all(selected_predictors %in% names(df)))
stopifnot(length(intersect(selected_predictors, forbidden_post_outcome)) == 0L)
stopifnot(length(intersect(selected_predictors, target_cols)) == 0L)
stopifnot(length(intersect(selected_predictors, full_dataset_scaled_cols)) == 0L)
stopifnot(length(intersect(selected_predictors, temporal_split_cols)) == 0L)
stopifnot(length(intersect(selected_predictors, jurisdiction_cols)) == 0L)
stopifnot(length(intersect(selected_predictors, spatial_coord_cols)) == 0L)
stopifnot(length(intersect(selected_predictors, id_timestamp_cols)) == 0L)
stopifnot(sum(is.na(df[, selected_predictors])) == 0L)
stopifnot(sum(is.na(df$target_severity)) == 0L)

# Export complete 79-column feature selection audit table
feature_audit <- manifest %>%
  mutate(
    phase7_status = ifelse(column_name %in% selected_predictors, "INCLUDED", "EXCLUDED"),
    phase7_category = case_when(
      column_name %in% selected_predictors ~ "Selected Pre-Outcome Predictor (21)",
      column_name %in% target_cols ~ "Target Variable (Never Predictor)",
      column_name %in% forbidden_post_outcome ~ "Forbidden Post-Outcome Leakage",
      column_name %in% full_dataset_scaled_cols ~ "Full-Dataset Scaled Duplicate (Prevent Test-Stat Leakage)",
      column_name %in% temporal_split_cols ~ "Temporal Split Variable (Prevent Year Leakage)",
      column_name %in% collinear_rollup_cols ~ "Deterministic Coarse Rollup (Prevent Collinearity)",
      column_name %in% jurisdiction_cols ~ "Jurisdictional Reporting Metadata (Prevent Reporting Bias)",
      column_name %in% spatial_coord_cols ~ "Spatial Coordinate / Validity Metadata",
      column_name %in% id_timestamp_cols ~ "Record Identifier / Raw Timestamp",
      TRUE ~ "Raw Uncleaned Copy or Cleaning Audit Flag"
    ),
    n_missing = vapply(column_name, function(cn) sum(is.na(df[[cn]])), integer(1))
  )
stopifnot(nrow(feature_audit) == 79L, sum(feature_audit$phase7_status == "INCLUDED") == 21L)
write_csv(feature_audit, "outputs/tables/ml_feature_selection_audit.csv")
message("[Phase 7] Passed 79-column leakage audit (21 pre-outcome features selected, 0 NAs).")

# Standardize predictor types cleanly (no data-dependent stats computed here)
prepare_base_df <- function(data_in) {
  out <- data_in %>%
    select(collision_index, year, target_severity, all_of(selected_predictors)) %>%
    mutate(
      target_severity = factor(as.character(target_severity), levels = CLASSES, ordered = FALSE),
      speed_limit_clean = as.numeric(speed_limit_clean),
      number_of_vehicles = as.numeric(number_of_vehicles),
      hour = as.numeric(hour),
      involves_motorcycle = as.integer(involves_motorcycle),
      involves_hgv = as.integer(involves_hgv),
      involves_pedal_cycle = as.integer(involves_pedal_cycle)
    ) %>%
    mutate(across(where(is.character), as.factor)) %>%
    mutate(across(where(is.ordered), ~ factor(as.character(.x), ordered = FALSE)))
  out
}

model_df <- prepare_base_df(df)

# ==============================================================================
# 2. STRICT TEMPORAL SPLIT: 2023-2024 TRAIN/CV vs. 2025 UNTOUCHED TEST
# ==============================================================================
train_df <- model_df %>% filter(year %in% c(2023L, 2024L))
test_df  <- model_df %>% filter(year == 2025L)

stopifnot(
  nrow(train_df) == 205185L,
  nrow(test_df) == 101525L,
  max(train_df$year) == 2024L,
  min(test_df$year) == 2025L,
  length(intersect(train_df$collision_index, test_df$collision_index)) == 0L
)

split_dist <- bind_rows(
  train_df %>% mutate(partition = "TrainVal_2023_2024"),
  train_df %>% filter(year == 2023L) %>% mutate(partition = "TrainVal_2023_Only"),
  train_df %>% filter(year == 2024L) %>% mutate(partition = "TrainVal_2024_Only"),
  test_df %>% mutate(partition = "Holdout_Test_2025")
) %>%
  count(partition, target_severity) %>%
  group_by(partition) %>%
  mutate(total = sum(n), pct = round(100 * n / total, 4)) %>%
  ungroup()
write_csv(split_dist, "outputs/tables/ml_split_class_distribution.csv")

# Stratified 5-Fold CV inside 2023-2024 (stratified jointly on year x severity)
set.seed(2026)
strata_vec <- interaction(train_df$year, train_df$target_severity, drop = TRUE)
cv_folds <- caret::createFolds(strata_vec, k = 5L, list = TRUE, returnTrain = FALSE)

# ==============================================================================
# 3. HELPER FUNCTIONS: WEIGHTS, RECIPES, METRICS, THRESHOLD OPTIMIZATION
# ==============================================================================
compute_class_weights <- function(y_factor, gamma = 0.0) {
  if (gamma == 0.0) return(rep(1.0, length(y_factor)))
  tbl <- table(y_factor)[CLASSES]
  inv_freq <- (length(y_factor) / (length(CLASSES) * as.numeric(tbl)))^gamma
  names(inv_freq) <- CLASSES
  w <- unname(inv_freq[as.character(y_factor)])
  w / mean(w)
}

# Linear-model recipe (cyclical hour + dummy non-full-rank + standardize numerics)
build_linear_recipe <- function(tr_data) {
  recipe(target_severity ~ ., data = tr_data %>% select(target_severity, all_of(selected_predictors))) %>%
    step_mutate(
      hour_sin = sin(2 * pi * hour / 24),
      hour_cos = cos(2 * pi * hour / 24)
    ) %>%
    step_rm(hour) %>%
    step_novel(all_nominal_predictors()) %>%
    step_other(all_nominal_predictors(), threshold = 0.01, other = "Other_Rare") %>%
    step_dummy(all_nominal_predictors(), one_hot = FALSE) %>%
    step_zv(all_predictors()) %>%
    step_normalize(all_numeric_predictors()) %>%
    prep(training = tr_data %>% select(target_severity, all_of(selected_predictors)), retain = FALSE)
}

# Factor-tree recipe (rpart & ranger: native factors, rare-level lumping strictly inside train fold)
build_factor_recipe <- function(tr_data) {
  recipe(target_severity ~ ., data = tr_data %>% select(target_severity, all_of(selected_predictors))) %>%
    step_novel(all_nominal_predictors()) %>%
    step_other(all_nominal_predictors(), threshold = 0.002, other = "Other_Rare") %>%
    step_zv(all_predictors()) %>%
    prep(training = tr_data %>% select(target_severity, all_of(selected_predictors)), retain = FALSE)
}

# XGBoost one-hot recipe (strictly inside train fold)
build_xgb_recipe <- function(tr_data) {
  recipe(target_severity ~ ., data = tr_data %>% select(target_severity, all_of(selected_predictors))) %>%
    step_novel(all_nominal_predictors()) %>%
    step_other(all_nominal_predictors(), threshold = 0.002, other = "Other_Rare") %>%
    step_dummy(all_nominal_predictors(), one_hot = TRUE) %>%
    step_zv(all_predictors()) %>%
    prep(training = tr_data %>% select(target_severity, all_of(selected_predictors)), retain = FALSE)
}

# Fast, exact multi-class metric suite
compute_multiclass_metrics <- function(y_true, prob_mat, pred_class = NULL) {
  y_chr <- as.character(y_true)
  prob_mat <- as.matrix(prob_mat[, CLASSES, drop = FALSE])
  if (is.null(pred_class)) {
    pred_class <- CLASSES[max.col(prob_mat, ties.method = "first")]
  }
  pred_chr <- as.character(pred_class)
  n <- length(y_chr)

  # Per-class precision, recall, F1
  per_cls <- lapply(CLASSES, function(cl) {
    tp <- sum(y_chr == cl & pred_chr == cl)
    fp <- sum(y_chr != cl & pred_chr == cl)
    fn <- sum(y_chr == cl & pred_chr != cl)
    prec <- ifelse(tp + fp == 0, 0, tp / (tp + fp))
    rec  <- ifelse(tp + fn == 0, 0, tp / (tp + fn))
    f1   <- ifelse(prec + rec == 0, 0, 2 * prec * rec / (prec + rec))
    # One-vs-Rest PR-AUC & ROC-AUC via yardstick
    y_bin <- factor(ifelse(y_chr == cl, "pos", "neg"), levels = c("pos", "neg"))
    pr_val <- tryCatch(
      yardstick::pr_auc_vec(truth = y_bin, estimate = prob_mat[, cl], event_level = "first"),
      error = function(e) NA_real_
    )
    roc_val <- tryCatch(
      yardstick::roc_auc_vec(truth = y_bin, estimate = prob_mat[, cl], event_level = "first"),
      error = function(e) NA_real_
    )
    tibble(class = cl, precision = prec, recall = rec, f1 = f1, pr_auc = pr_val, roc_auc = roc_val)
  }) %>% bind_rows()

  # Proper scoring rules: Multiclass Log-Loss & Multiclass Brier Score
  eps <- 1e-15
  p_clip <- pmin(pmax(prob_mat, eps), 1 - eps)
  idx_mat <- cbind(seq_len(n), match(y_chr, CLASSES))
  log_loss <- -mean(log(p_clip[idx_mat]))

  y_onehot <- matrix(0, nrow = n, ncol = length(CLASSES))
  y_onehot[idx_mat] <- 1
  brier <- mean(rowSums((prob_mat - y_onehot)^2))

  tibble(
    accuracy          = mean(y_chr == pred_chr),
    balanced_accuracy = mean(per_cls$recall),
    macro_f1          = mean(per_cls$f1),
    macro_roc_auc     = mean(per_cls$roc_auc, na.rm = TRUE),
    macro_pr_auc      = mean(per_cls$pr_auc, na.rm = TRUE),
    fatal_precision   = per_cls$precision[per_cls$class == "Fatal"],
    fatal_recall      = per_cls$recall[per_cls$class == "Fatal"],
    fatal_f1          = per_cls$f1[per_cls$class == "Fatal"],
    fatal_pr_auc      = per_cls$pr_auc[per_cls$class == "Fatal"],
    serious_f1        = per_cls$f1[per_cls$class == "Serious"],
    serious_pr_auc    = per_cls$pr_auc[per_cls$class == "Serious"],
    slight_f1         = per_cls$f1[per_cls$class == "Slight"],
    log_loss          = log_loss,
    brier_score       = brier
  )
}

# Inside-fold stratified downsampling helper (keeps 100% Fatal, caps Serious=4x, Slight=6x)
downsample_train_fold <- function(tr_data, seed = 2026L) {
  set.seed(seed)
  idx_f <- which(tr_data$target_severity == "Fatal")
  idx_s <- which(tr_data$target_severity == "Serious")
  idx_l <- which(tr_data$target_severity == "Slight")
  n_f <- length(idx_f)
  keep_s <- sample(idx_s, size = min(length(idx_s), 4L * n_f), replace = FALSE)
  keep_l <- sample(idx_l, size = min(length(idx_l), 6L * n_f), replace = FALSE)
  tr_data[sort(c(idx_f, keep_s, keep_l)), , drop = FALSE]
}

# ==============================================================================
# 4. 5-FOLD CV TUNING STRICTLY INSIDE 2023-2024
# ==============================================================================
cv_results_list <- list()
oof_store <- list()

# Pre-bake fold recipes ONCE per fold so all models share exact fold hygiene
message("[Phase 7] Pre-fitting fold-isolated preprocessing recipes across 5 CV folds...")
fold_linear_data <- vector("list", 5L)
fold_factor_data <- vector("list", 5L)
fold_xgb_data    <- vector("list", 5L)

for (k in 1:5) {
  val_idx <- cv_folds[[k]]
  tr_raw  <- train_df[-val_idx, ]
  va_raw  <- train_df[val_idx, ]

  # Factor recipe
  rec_f <- build_factor_recipe(tr_raw)
  fold_factor_data[[k]] <- list(
    tr = bake(rec_f, new_data = tr_raw),
    va = bake(rec_f, new_data = va_raw),
    val_idx = val_idx
  )

  # Linear recipe
  rec_l <- build_linear_recipe(tr_raw)
  fold_linear_data[[k]] <- list(
    tr = bake(rec_l, new_data = tr_raw),
    va = bake(rec_l, new_data = va_raw),
    val_idx = val_idx
  )

  # XGBoost recipe
  rec_x <- build_xgb_recipe(tr_raw)
  tr_x <- bake(rec_x, new_data = tr_raw)
  va_x <- bake(rec_x, new_data = va_raw)
  x_cols <- setdiff(names(tr_x), "target_severity")
  fold_xgb_data[[k]] <- list(
    X_tr = Matrix::Matrix(as.matrix(tr_x[, x_cols]), sparse = TRUE),
    y_tr = match(as.character(tr_x$target_severity), CLASSES) - 1L,
    y_tr_fac = tr_x$target_severity,
    X_va = Matrix::Matrix(as.matrix(va_x[, x_cols]), sparse = TRUE),
    y_va = match(as.character(va_x$target_severity), CLASSES) - 1L,
    y_va_fac = va_x$target_severity,
    val_idx = val_idx
  )
}
message("[Phase 7] Completed 5-fold isolated recipe preparation.")

# --- 4.1 Multinomial Logistic Regression (nnet::multinom) ---
# Tune gamma in {0.0, 0.5, 0.75} across 5-fold CV (sequential to avoid Windows PSOCK memory overhead)
message("[Phase 7] Tuning Multinomial Logistic Regression (5-fold CV)...")
flush.console()
multinom_grid <- tibble(
  gamma = c(0.0, 0.5, 0.75),
  decay = c(0.01, 0.01, 0.01)
)
for (i in seq_len(nrow(multinom_grid))) {
  g  <- multinom_grid$gamma[i]
  dc <- multinom_grid$decay[i]
  oof_probs <- matrix(NA_real_, nrow = nrow(train_df), ncol = 3L, dimnames = list(NULL, CLASSES))
  for (k in 1:5) {
    fd <- fold_linear_data[[k]]
    w_tr <- compute_class_weights(fd$tr$target_severity, gamma = g)
    fit <- suppressWarnings(nnet::multinom(
      target_severity ~ .,
      data = fd$tr,
      weights = w_tr,
      decay = dc,
      maxit = 60,
      MaxNWts = 5000,
      trace = FALSE
    ))
    p_va <- predict(fit, newdata = fd$va, type = "probs")
    oof_probs[fd$val_idx, ] <- p_va[, CLASSES, drop = FALSE]
  }
  m <- compute_multiclass_metrics(train_df$target_severity, oof_probs) %>%
    mutate(model_family = "Multinomial Logistic",
           config = sprintf("gamma=%.2f, decay=%.3f", g, dc),
           gamma = g, param1 = dc, param2 = NA_real_)
  cv_results_list[[length(cv_results_list) + 1L]] <- m
  if (g == 0.0 && dc == 0.01) oof_store[["multinom_unweighted"]] <- oof_probs
  oof_store[[sprintf("multinom_g%.2f_d%.3f", g, dc)]] <- oof_probs
  message(sprintf("  multinom [gamma=%.2f, decay=%.3f] -> Macro-F1=%.4f | Fatal PR-AUC=%.4f | LogLoss=%.4f",
                  g, dc, m$macro_f1, m$fatal_pr_auc, m$log_loss))
  flush.console()
}

# --- 4.2 Decision Tree (rpart) ---
message("[Phase 7] Tuning Decision Tree (rpart, 5-fold CV)...")
rpart_grid <- expand_grid(
  gamma = c(0.5, 0.75, 1.0),
  cp = c(0.0005, 0.001, 0.002),
  maxdepth = c(8L)
)
for (i in seq_len(nrow(rpart_grid))) {
  g <- rpart_grid$gamma[i]
  cp_val <- rpart_grid$cp[i]
  md <- rpart_grid$maxdepth[i]
  oof_probs <- matrix(NA_real_, nrow = nrow(train_df), ncol = 3L, dimnames = list(NULL, CLASSES))
  for (k in 1:5) {
    fd <- fold_factor_data[[k]]
    w_tr <- compute_class_weights(fd$tr$target_severity, gamma = g)
    fit <- rpart::rpart(
      target_severity ~ .,
      data = fd$tr,
      weights = w_tr,
      method = "class",
      control = rpart::rpart.control(cp = cp_val, maxdepth = md, minbucket = 50L, xval = 0L)
    )
    p_va <- predict(fit, newdata = fd$va, type = "prob")
    oof_probs[fd$val_idx, ] <- p_va[, CLASSES, drop = FALSE]
  }
  m <- compute_multiclass_metrics(train_df$target_severity, oof_probs) %>%
    mutate(model_family = "Decision Tree (rpart)",
           config = sprintf("gamma=%.2f, cp=%.4f, depth=%d", g, cp_val, md),
           gamma = g, param1 = cp_val, param2 = md)
  cv_results_list[[length(cv_results_list) + 1L]] <- m
  oof_store[[sprintf("rpart_g%.2f_cp%.4f", g, cp_val)]] <- oof_probs
  message(sprintf("  rpart [gamma=%.2f, cp=%.4f] -> Macro-F1=%.4f | Fatal PR-AUC=%.4f | LogLoss=%.4f",
                  g, cp_val, m$macro_f1, m$fatal_pr_auc, m$log_loss))
}

# --- 4.3 Random Forest (ranger) ---
message("[Phase 7] Tuning Random Forest (ranger, 5-fold CV)...")
flush.console()
ranger_grid <- expand_grid(
  gamma = c(0.0, 0.5, 0.75),
  mtry = c(4L, 6L),
  min_node = c(30L)
)
for (i in seq_len(nrow(ranger_grid))) {
  g <- ranger_grid$gamma[i]
  mt <- ranger_grid$mtry[i]
  mn <- ranger_grid$min_node[i]
  oof_probs <- matrix(NA_real_, nrow = nrow(train_df), ncol = 3L, dimnames = list(NULL, CLASSES))
  for (k in 1:5) {
    fd <- fold_factor_data[[k]]
    w_tr <- compute_class_weights(fd$tr$target_severity, gamma = g)
    fit <- ranger::ranger(
      formula = target_severity ~ .,
      data = fd$tr,
      num.trees = 200L,
      mtry = mt,
      min.node.size = mn,
      case.weights = w_tr,
      probability = TRUE,
      respect.unordered.factors = "order",
      num.threads = N_THREADS,
      seed = 2026L + k
    )
    p_va <- predict(fit, data = fd$va, num.threads = N_THREADS)$predictions
    oof_probs[fd$val_idx, ] <- p_va[, CLASSES, drop = FALSE]
  }
  m <- compute_multiclass_metrics(train_df$target_severity, oof_probs) %>%
    mutate(model_family = "Random Forest (ranger)",
           config = sprintf("gamma=%.2f, mtry=%d, min_node=%d", g, mt, mn),
           gamma = g, param1 = mt, param2 = mn)
  cv_results_list[[length(cv_results_list) + 1L]] <- m
  oof_store[[sprintf("ranger_g%.2f_m%d_n%d", g, mt, mn)]] <- oof_probs
  message(sprintf("  ranger [gamma=%.2f, mtry=%d, min_node=%d] -> Macro-F1=%.4f | Fatal PR-AUC=%.4f | LogLoss=%.4f",
                  g, mt, mn, m$macro_f1, m$fatal_pr_auc, m$log_loss))
  flush.console()
}

# --- 4.4 Gradient Boosted Trees (XGBoost) ---
message("[Phase 7] Tuning Gradient Boosted Trees (xgboost, 5-fold CV)...")
flush.console()
xgb_grid <- expand_grid(
  gamma = c(0.0, 0.5, 0.75, 1.0),
  max_depth = c(4L, 6L),
  min_child_weight = c(20)
)
xgb_best_rounds_map <- list()

for (i in seq_len(nrow(xgb_grid))) {
  g <- xgb_grid$gamma[i]
  md <- xgb_grid$max_depth[i]
  mcw <- xgb_grid$min_child_weight[i]
  oof_probs <- matrix(NA_real_, nrow = nrow(train_df), ncol = 3L, dimnames = list(NULL, CLASSES))
  fold_best_iters <- integer(5L)

  for (k in 1:5) {
    fd <- fold_xgb_data[[k]]
    w_tr <- compute_class_weights(fd$y_tr_fac, gamma = g)
    w_va <- compute_class_weights(fd$y_va_fac, gamma = g)
    dtr <- xgb.DMatrix(data = fd$X_tr, label = fd$y_tr, weight = w_tr)
    dva <- xgb.DMatrix(data = fd$X_va, label = fd$y_va, weight = w_va)

    params <- list(
      objective = "multi:softprob",
      num_class = 3L,
      eval_metric = "mlogloss",
      tree_method = "hist",
      eta = 0.05,
      max_depth = md,
      min_child_weight = mcw,
      subsample = 0.8,
      colsample_bytree = 0.8,
      nthread = N_THREADS
    )
    set.seed(2026L + k)
    bst <- xgb.train(
      params = params,
      data = dtr,
      nrounds = 450L,
      evals = list(val = dva),
      early_stopping_rounds = 25L,
      verbose = 0L
    )
    best_it <- as.integer(xgb.attr(bst, "best_iteration")) + 1L
    if (is.na(best_it) || best_it < 10L) best_it <- 150L
    fold_best_iters[k] <- best_it

    p_va <- predict(bst, newdata = dva)
    colnames(p_va) <- CLASSES
    oof_probs[fd$val_idx, ] <- p_va
  }
  key <- sprintf("xgb_g%.2f_d%d_mcw%d", g, md, mcw)
  xgb_best_rounds_map[[key]] <- as.integer(round(median(fold_best_iters)))
  oof_store[[key]] <- oof_probs

  m <- compute_multiclass_metrics(train_df$target_severity, oof_probs) %>%
    mutate(model_family = "XGBoost",
           config = sprintf("gamma=%.2f, depth=%d, mcw=%d, rounds=%d", g, md, mcw, xgb_best_rounds_map[[key]]),
           gamma = g, param1 = md, param2 = mcw)
  cv_results_list[[length(cv_results_list) + 1L]] <- m
  message(sprintf("  xgboost [gamma=%.2f, depth=%d, mcw=%d, med_rounds=%d] -> Macro-F1=%.4f | Fatal PR-AUC=%.4f | LogLoss=%.4f",
                  g, md, mcw, xgb_best_rounds_map[[key]], m$macro_f1, m$fatal_pr_auc, m$log_loss))
}

# --- 4.5 Inside-Fold Stratified Downsampled XGBoost (5-Fold CV) ---
message("[Phase 7] Evaluating Inside-Fold Stratified Downsampled XGBoost (5-fold CV)...")
oof_probs_ds <- matrix(NA_real_, nrow = nrow(train_df), ncol = 3L, dimnames = list(NULL, CLASSES))
ds_best_iters <- integer(5L)
for (k in 1:5) {
  val_idx <- cv_folds[[k]]
  tr_ds <- downsample_train_fold(train_df[-val_idx, ], seed = 2026L + k)
  va_raw <- train_df[val_idx, ]

  rec_ds <- build_xgb_recipe(tr_ds)
  tr_x <- bake(rec_ds, new_data = tr_ds)
  va_x <- bake(rec_ds, new_data = va_raw)
  x_cols <- setdiff(names(tr_x), "target_severity")

  dtr <- xgb.DMatrix(data = Matrix::Matrix(as.matrix(tr_x[, x_cols]), sparse = TRUE),
                     label = match(as.character(tr_x$target_severity), CLASSES) - 1L)
  dva <- xgb.DMatrix(data = Matrix::Matrix(as.matrix(va_x[, x_cols]), sparse = TRUE),
                     label = match(as.character(va_x$target_severity), CLASSES) - 1L)
  params <- list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", eta = 0.05, max_depth = 6L, min_child_weight = 15,
    subsample = 0.8, colsample_bytree = 0.8, nthread = N_THREADS
  )
  set.seed(2026L + k)
  bst <- xgb.train(params = params, data = dtr, nrounds = 400L,
                   evals = list(val = dva), early_stopping_rounds = 25L, verbose = 0L)
  best_it <- as.integer(xgb.attr(bst, "best_iteration")) + 1L
  if (is.na(best_it) || best_it < 10L) best_it <- 120L
  ds_best_iters[k] <- best_it
  p_va <- predict(bst, newdata = dva)
  colnames(p_va) <- CLASSES
  oof_probs_ds[val_idx, ] <- p_va
}
ds_med_rounds <- as.integer(round(median(ds_best_iters)))
oof_store[["xgb_downsampled"]] <- oof_probs_ds
m_ds <- compute_multiclass_metrics(train_df$target_severity, oof_probs_ds) %>%
  mutate(model_family = "XGBoost (Inside-Fold Downsampled)",
         config = sprintf("ratio=6:4:1, depth=6, mcw=15, rounds=%d", ds_med_rounds),
         gamma = NA_real_, param1 = 6, param2 = 15)
cv_results_list[[length(cv_results_list) + 1L]] <- m_ds
message(sprintf("  xgboost [Inside-Fold Downsampled 6:4:1, rounds=%d] -> Macro-F1=%.4f | Fatal PR-AUC=%.4f | LogLoss=%.4f",
                ds_med_rounds, m_ds$macro_f1, m_ds$fatal_pr_auc, m_ds$log_loss))

cv_results_df <- bind_rows(cv_results_list) %>%
  select(model_family, config, gamma, param1, param2, everything())
write_csv(cv_results_df, "outputs/tables/ml_cv_tuning_results.csv")

# ==============================================================================
# 5. SELECT BEST CONFIG PER FAMILY STRICTLY FROM 2023-2024 CV (ZERO TEST LEAKAGE)
# ==============================================================================
best_multinom_w <- cv_results_df %>%
  filter(model_family == "Multinomial Logistic", gamma > 0) %>%
  arrange(desc(macro_f1), desc(fatal_pr_auc)) %>% slice(1)

best_multinom_u <- cv_results_df %>%
  filter(model_family == "Multinomial Logistic", gamma == 0) %>%
  arrange(log_loss) %>% slice(1)

best_rpart <- cv_results_df %>%
  filter(model_family == "Decision Tree (rpart)") %>%
  arrange(desc(macro_f1), desc(fatal_pr_auc)) %>% slice(1)

best_ranger <- cv_results_df %>%
  filter(model_family == "Random Forest (ranger)", gamma > 0) %>%
  arrange(desc(macro_f1), desc(fatal_pr_auc)) %>% slice(1)

best_xgb_u <- cv_results_df %>%
  filter(model_family == "XGBoost", gamma == 0) %>%
  arrange(log_loss) %>% slice(1)

best_xgb_w <- cv_results_df %>%
  filter(model_family == "XGBoost", gamma > 0) %>%
  arrange(desc(macro_f1), desc(fatal_pr_auc)) %>% slice(1)

# Extract OOF probability matrices for selected champions
key_xgb_u <- sprintf("xgb_g%.2f_d%d_mcw%d", best_xgb_u$gamma, as.integer(best_xgb_u$param1), as.integer(best_xgb_u$param2))
key_xgb_w <- sprintf("xgb_g%.2f_d%d_mcw%d", best_xgb_w$gamma, as.integer(best_xgb_w$param1), as.integer(best_xgb_w$param2))
key_ran_w <- sprintf("ranger_g%.2f_m%d_n%d", best_ranger$gamma, as.integer(best_ranger$param1), as.integer(best_ranger$param2))
key_rpt_w <- sprintf("rpart_g%.2f_cp%.4f", best_rpart$gamma, best_rpart$param1)
key_mlg_u <- sprintf("multinom_g%.2f_d%.3f", best_multinom_u$gamma, best_multinom_u$param1)
key_mlg_w <- sprintf("multinom_g%.2f_d%.3f", best_multinom_w$gamma, best_multinom_w$param1)

# Optimize OOF probability multipliers (1, alpha_serious, alpha_fatal) strictly on 2023-2024 OOF
# of the calibrated Unweighted XGBoost model to maximize Macro-F1
message("[Phase 7] Optimizing OOF decision multipliers on 2023-2024 Unweighted XGBoost...")
oof_xgb_u <- oof_store[[key_xgb_u]]
mult_grid <- expand_grid(
  a_serious = seq(1.2, 2.8, by = 0.2),
  a_fatal   = seq(4.0, 20.0, by = 2.0)
)
best_mult <- list(a_serious = 1.0, a_fatal = 1.0, macro_f1 = -1)
y_tr_chr <- as.character(train_df$target_severity)
for (j in seq_len(nrow(mult_grid))) {
  as_v <- mult_grid$a_serious[j]
  af_v <- mult_grid$a_fatal[j]
  adj <- cbind(oof_xgb_u[, 1], oof_xgb_u[, 2] * as_v, oof_xgb_u[, 3] * af_v)
  pred_c <- CLASSES[max.col(adj, ties.method = "first")]
  f1s <- vapply(CLASSES, function(cl) {
    tp <- sum(y_tr_chr == cl & pred_c == cl)
    fp <- sum(y_tr_chr != cl & pred_c == cl)
    fn <- sum(y_tr_chr == cl & pred_c != cl)
    ifelse(2 * tp + fp + fn == 0, 0, 2 * tp / (2 * tp + fp + fn))
  }, numeric(1))
  mf1 <- mean(f1s)
  if (mf1 > best_mult$macro_f1) {
    best_mult <- list(a_serious = as_v, a_fatal = af_v, macro_f1 = mf1)
  }
}
message(sprintf("  Optimal OOF multipliers (2023-2024 only): Slight=1.0, Serious=%.2f, Fatal=%.2f -> OOF Macro-F1=%.4f",
                best_mult$a_serious, best_mult$a_fatal, best_mult$macro_f1))

# ==============================================================================
# 6. YEAR-SEPARATED VALIDATION DIAGNOSTICS (2023 OOF vs 2024 OOF + 2023 -> 2024)
# ==============================================================================
message("[Phase 7] Computing 2023 vs. 2024 validation breakdown (schema-shift check)...")
idx_2023 <- which(train_df$year == 2023L)
idx_2024 <- which(train_df$year == 2024L)

selected_oofs <- list(
  "Multinomial Logistic (Unweighted)"     = oof_store[[key_mlg_u]],
  "Multinomial Logistic (Weighted)"       = oof_store[[key_mlg_w]],
  "Decision Tree (Weighted)"              = oof_store[[key_rpt_w]],
  "Random Forest (Weighted)"              = oof_store[[key_ran_w]],
  "XGBoost (Unweighted)"                  = oof_store[[key_xgb_u]],
  "XGBoost (Weighted)"                    = oof_store[[key_xgb_w]],
  "XGBoost (Inside-Fold Downsampled)"     = oof_store[["xgb_downsampled"]]
)

val_by_year <- lapply(names(selected_oofs), function(mname) {
  pm <- selected_oofs[[mname]]
  bind_rows(
    compute_multiclass_metrics(train_df$target_severity[idx_2023], pm[idx_2023, ]) %>%
      mutate(model = mname, validation_slice = "CV_OOF_2023"),
    compute_multiclass_metrics(train_df$target_severity[idx_2024], pm[idx_2024, ]) %>%
      mutate(model = mname, validation_slice = "CV_OOF_2024")
  )
}) %>% bind_rows()

# Also add OOF Threshold-Tuned Unweighted XGBoost to 2023 vs 2024 OOF
adj_oof <- cbind(oof_xgb_u[, 1], oof_xgb_u[, 2] * best_mult$a_serious, oof_xgb_u[, 3] * best_mult$a_fatal)
pred_oof_tt <- CLASSES[max.col(adj_oof, ties.method = "first")]
val_by_year <- bind_rows(
  val_by_year,
  compute_multiclass_metrics(train_df$target_severity[idx_2023], oof_xgb_u[idx_2023, ], pred_oof_tt[idx_2023]) %>%
    mutate(model = "XGBoost (Unweighted + OOF Threshold-Tuned)", validation_slice = "CV_OOF_2023"),
  compute_multiclass_metrics(train_df$target_severity[idx_2024], oof_xgb_u[idx_2024, ], pred_oof_tt[idx_2024]) %>%
    mutate(model = "XGBoost (Unweighted + OOF Threshold-Tuned)", validation_slice = "CV_OOF_2024")
)

# Diagnostic strict temporal forward check: Train on 2023 ONLY -> Validate on 2024 ONLY (XGBoost Weighted & Unweighted)
tr_23 <- train_df %>% filter(year == 2023L)
va_24 <- train_df %>% filter(year == 2024L)
rec_23 <- build_xgb_recipe(tr_23)
tr_23_x <- bake(rec_23, new_data = tr_23)
va_24_x <- bake(rec_23, new_data = va_24)
x_cols_23 <- setdiff(names(tr_23_x), "target_severity")
X_23 <- Matrix::Matrix(as.matrix(tr_23_x[, x_cols_23]), sparse = TRUE)
X_24 <- Matrix::Matrix(as.matrix(va_24_x[, x_cols_23]), sparse = TRUE)
y_23 <- match(as.character(tr_23_x$target_severity), CLASSES) - 1L
y_24 <- match(as.character(va_24_x$target_severity), CLASSES) - 1L

for (tag in c("unweighted", "weighted")) {
  g_use <- ifelse(tag == "unweighted", 0.0, best_xgb_w$gamma)
  md_use <- as.integer(ifelse(tag == "unweighted", best_xgb_u$param1, best_xgb_w$param1))
  mcw_use <- ifelse(tag == "unweighted", best_xgb_u$param2, best_xgb_w$param2)
  nr_use <- ifelse(tag == "unweighted", xgb_best_rounds_map[[key_xgb_u]], xgb_best_rounds_map[[key_xgb_w]])
  w_23 <- compute_class_weights(tr_23_x$target_severity, gamma = g_use)
  dtr23 <- xgb.DMatrix(data = X_23, label = y_23, weight = w_23)
  dva24 <- xgb.DMatrix(data = X_24, label = y_24)
  set.seed(2026)
  bst23 <- xgb.train(
    params = list(objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
                  tree_method = "hist", eta = 0.05, max_depth = md_use,
                  min_child_weight = mcw_use, subsample = 0.8, colsample_bytree = 0.8, nthread = N_THREADS),
    data = dtr23, nrounds = nr_use, verbose = 0L
  )
  p24 <- predict(bst23, newdata = dva24)
  colnames(p24) <- CLASSES
  val_by_year <- bind_rows(
    val_by_year,
    compute_multiclass_metrics(va_24$target_severity, p24) %>%
      mutate(model = ifelse(tag == "unweighted", "XGBoost (Unweighted)", "XGBoost (Weighted)"),
             validation_slice = "Forward_Train2023_Val2024")
  )
}

val_by_year <- val_by_year %>% select(model, validation_slice, everything())
write_csv(val_by_year, "outputs/tables/ml_validation_2023_vs_2024.csv")

# ==============================================================================
# 7. FIT FINAL MODELS ON FULL 2023-2024 TRAINING POOL & PREDICT UNTOUCHED 2025
# ==============================================================================
message("[Phase 7] Fitting final production models on full 2023-2024 training pool (n = 205,185)...")

rec_linear_final <- build_linear_recipe(train_df)
rec_factor_final <- build_factor_recipe(train_df)
rec_xgb_final    <- build_xgb_recipe(train_df)

tr_lin <- bake(rec_linear_final, new_data = train_df)
te_lin <- bake(rec_linear_final, new_data = test_df)

tr_fac <- bake(rec_factor_final, new_data = train_df)
te_fac <- bake(rec_factor_final, new_data = test_df)

tr_xgb_df <- bake(rec_xgb_final, new_data = train_df)
te_xgb_df <- bake(rec_xgb_final, new_data = test_df)
xgb_feat_names <- setdiff(names(tr_xgb_df), "target_severity")

X_tr_xgb <- Matrix::Matrix(as.matrix(tr_xgb_df[, xgb_feat_names]), sparse = TRUE)
X_te_xgb <- Matrix::Matrix(as.matrix(te_xgb_df[, xgb_feat_names]), sparse = TRUE)
y_tr_int <- match(as.character(tr_xgb_df$target_severity), CLASSES) - 1L
y_te_int <- match(as.character(te_xgb_df$target_severity), CLASSES) - 1L

# 7.1 Multinomial Logistic (Unweighted & Weighted)
message("  [1/6] Fitting Multinomial Logistic (Unweighted & Weighted)...")
fit_multinom_u <- suppressWarnings(nnet::multinom(
  target_severity ~ ., data = tr_lin,
  decay = best_multinom_u$param1, maxit = 150, MaxNWts = 5000, trace = FALSE
))
fit_multinom_w <- suppressWarnings(nnet::multinom(
  target_severity ~ ., data = tr_lin,
  weights = compute_class_weights(tr_lin$target_severity, gamma = best_multinom_w$gamma),
  decay = best_multinom_w$param1, maxit = 150, MaxNWts = 5000, trace = FALSE
))

# 7.2 Decision Tree (rpart, Weighted)
message("  [2/6] Fitting Decision Tree (rpart, Weighted)...")
fit_rpart_w <- rpart::rpart(
  target_severity ~ ., data = tr_fac,
  weights = compute_class_weights(tr_fac$target_severity, gamma = best_rpart$gamma),
  method = "class",
  control = rpart::rpart.control(cp = best_rpart$param1, maxdepth = as.integer(best_rpart$param2),
                                 minbucket = 50L, xval = 0L)
)

# 7.3 Random Forest (ranger, Weighted, 500 trees + permutation importance)
message("  [3/6] Fitting Random Forest (ranger, 500 trees, permutation importance)...")
fit_ranger_w <- ranger::ranger(
  formula = target_severity ~ ., data = tr_fac,
  num.trees = 500L,
  mtry = as.integer(best_ranger$param1),
  min.node.size = as.integer(best_ranger$param2),
  case.weights = compute_class_weights(tr_fac$target_severity, gamma = best_ranger$gamma),
  probability = TRUE,
  respect.unordered.factors = "order",
  importance = "permutation",
  num.threads = N_THREADS,
  seed = 2026L
)

# 7.4 XGBoost (Unweighted)
message("  [4/6] Fitting XGBoost (Unweighted)...")
dtr_u <- xgb.DMatrix(data = X_tr_xgb, label = y_tr_int)
dte_x <- xgb.DMatrix(data = X_te_xgb, label = y_te_int)
set.seed(2026)
fit_xgb_u <- xgb.train(
  params = list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", eta = 0.05,
    max_depth = as.integer(best_xgb_u$param1),
    min_child_weight = best_xgb_u$param2,
    subsample = 0.8, colsample_bytree = 0.8, nthread = N_THREADS
  ),
  data = dtr_u,
  nrounds = xgb_best_rounds_map[[key_xgb_u]],
  verbose = 0L
)

# 7.5 XGBoost (Weighted)
message("  [5/6] Fitting XGBoost (Weighted)...")
w_xgb_w <- compute_class_weights(tr_xgb_df$target_severity, gamma = best_xgb_w$gamma)
dtr_w <- xgb.DMatrix(data = X_tr_xgb, label = y_tr_int, weight = w_xgb_w)
set.seed(2026)
fit_xgb_w <- xgb.train(
  params = list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", eta = 0.05,
    max_depth = as.integer(best_xgb_w$param1),
    min_child_weight = best_xgb_w$param2,
    subsample = 0.8, colsample_bytree = 0.8, nthread = N_THREADS
  ),
  data = dtr_w,
  nrounds = xgb_best_rounds_map[[key_xgb_w]],
  verbose = 0L
)

# 7.6 XGBoost (Inside-Fold Downsampled on full 2023-2024)
message("  [6/6] Fitting XGBoost (Downsampled 6:4:1 on 2023-2024)...")
tr_ds_full <- downsample_train_fold(train_df, seed = 2026L)
rec_xgb_ds <- build_xgb_recipe(tr_ds_full)
tr_ds_x <- bake(rec_xgb_ds, new_data = tr_ds_full)
te_ds_x <- bake(rec_xgb_ds, new_data = test_df)
ds_cols <- setdiff(names(tr_ds_x), "target_severity")
dtr_ds <- xgb.DMatrix(data = Matrix::Matrix(as.matrix(tr_ds_x[, ds_cols]), sparse = TRUE),
                      label = match(as.character(tr_ds_x$target_severity), CLASSES) - 1L)
dte_ds <- xgb.DMatrix(data = Matrix::Matrix(as.matrix(te_ds_x[, ds_cols]), sparse = TRUE),
                      label = y_te_int)
set.seed(2026)
fit_xgb_ds <- xgb.train(
  params = list(
    objective = "multi:softprob", num_class = 3L, eval_metric = "mlogloss",
    tree_method = "hist", eta = 0.05, max_depth = 6L, min_child_weight = 15,
    subsample = 0.8, colsample_bytree = 0.8, nthread = N_THREADS
  ),
  data = dtr_ds,
  nrounds = ds_med_rounds,
  verbose = 0L
)

# ==============================================================================
# 8. SINGLE FORWARD PREDICTION PASS ON UNTOUCHED 2025 TEST SET + ASSERTIONS
# ==============================================================================
message("[Phase 7] Generating untouched 2025 holdout predictions...")
n_test <- nrow(test_df)
train_priors <- as.numeric(table(train_df$target_severity)[CLASSES]) / nrow(train_df)

# Baselines
prob_majority <- matrix(rep(c(1, 0, 0), each = n_test), nrow = n_test, ncol = 3L, dimnames = list(NULL, CLASSES))
set.seed(2026)
prob_prior_rand <- matrix(rep(train_priors, each = n_test), nrow = n_test, ncol = 3L, dimnames = list(NULL, CLASSES))
pred_prior_rand <- sample(CLASSES, size = n_test, replace = TRUE, prob = train_priors)

# Trained model probabilities on 2025
prob_multinom_u <- predict(fit_multinom_u, newdata = te_lin, type = "probs")[, CLASSES, drop = FALSE]
prob_multinom_w <- predict(fit_multinom_w, newdata = te_lin, type = "probs")[, CLASSES, drop = FALSE]
prob_rpart_w    <- predict(fit_rpart_w, newdata = te_fac, type = "prob")[, CLASSES, drop = FALSE]
prob_ranger_w   <- predict(fit_ranger_w, data = te_fac, num.threads = N_THREADS)$predictions[, CLASSES, drop = FALSE]

prob_xgb_u <- predict(fit_xgb_u, newdata = dte_x)
colnames(prob_xgb_u) <- CLASSES

prob_xgb_w <- predict(fit_xgb_w, newdata = dte_x)
colnames(prob_xgb_w) <- CLASSES

prob_xgb_ds <- predict(fit_xgb_ds, newdata = dte_ds)
colnames(prob_xgb_ds) <- CLASSES

# OOF Threshold-Tuned Unweighted XGBoost hard predictions (using 2023-2024 OOF multipliers ONLY)
adj_test_xgb_u <- cbind(prob_xgb_u[, 1], prob_xgb_u[, 2] * best_mult$a_serious, prob_xgb_u[, 3] * best_mult$a_fatal)
pred_xgb_u_tt  <- CLASSES[max.col(adj_test_xgb_u, ties.method = "first")]

# Validate every probability matrix
all_prob_mats <- list(
  "Majority Baseline (All-Slight)"           = prob_majority,
  "Stratified Prior Random Baseline"         = prob_prior_rand,
  "Multinomial Logistic (Unweighted)"        = prob_multinom_u,
  "Multinomial Logistic (Weighted)"          = prob_multinom_w,
  "Decision Tree (Weighted)"                 = prob_rpart_w,
  "Random Forest (Weighted)"                 = prob_ranger_w,
  "XGBoost (Unweighted)"                     = prob_xgb_u,
  "XGBoost (Weighted)"                       = prob_xgb_w,
  "XGBoost (Inside-Fold Downsampled)"        = prob_xgb_ds,
  "XGBoost (Unweighted + OOF Threshold)"     = prob_xgb_u
)

for (nm in names(all_prob_mats)) {
  pm <- all_prob_mats[[nm]]
  stopifnot(
    nrow(pm) == n_test,
    ncol(pm) == 3L,
    all(!is.na(pm)),
    all(pm >= -1e-9 & pm <= 1 + 1e-9),
    all(abs(rowSums(pm) - 1) < 1e-5)
  )
}
message("[Phase 7] Passed all probability validity assertions on 2025 test set.")

# ==============================================================================
# 9. SAVE MODEL ARTIFACTS & PREDICTION BUNDLE
# ==============================================================================
saveRDS(list(linear = rec_linear_final, factor = rec_factor_final, xgb = rec_xgb_final),
        "models/ml_recipe_preproc.rds")
saveRDS(list(unweighted = fit_multinom_u, weighted = fit_multinom_w,
             best_u = best_multinom_u, best_w = best_multinom_w),
        "models/model_multinom.rds")
saveRDS(list(weighted = fit_rpart_w, best = best_rpart),
        "models/model_rpart.rds")
saveRDS(list(weighted = fit_ranger_w, best = best_ranger),
        "models/model_ranger.rds")
# Use xgb.save.raw for portable R serialization across sessions
saveRDS(list(
  unweighted_raw = xgb.save.raw(fit_xgb_u),
  weighted_raw   = xgb.save.raw(fit_xgb_w),
  downsampled_raw = xgb.save.raw(fit_xgb_ds),
  xgb_feat_names = xgb_feat_names,
  ds_feat_names  = ds_cols,
  rec_xgb_ds     = rec_xgb_ds,
  best_u = best_xgb_u,
  best_w = best_xgb_w,
  oof_multipliers = best_mult
), "models/model_xgboost.rds")

# Save 2025 predictions + metadata for R/model_evaluation.R
custom_preds <- list(
  "Stratified Prior Random Baseline"     = pred_prior_rand,
  "XGBoost (Unweighted + OOF Threshold)" = pred_xgb_u_tt
)
saveRDS(list(
  test_meta = test_df %>% select(collision_index, year, target_severity, all_of(selected_predictors)),
  prob_mats = all_prob_mats,
  custom_preds = custom_preds,
  oof_multipliers = best_mult,
  selected_configs = list(
    multinom_u = best_multinom_u, multinom_w = best_multinom_w,
    rpart_w = best_rpart, ranger_w = best_ranger,
    xgb_u = best_xgb_u, xgb_w = best_xgb_w,
    xgb_u_rounds = xgb_best_rounds_map[[key_xgb_u]],
    xgb_w_rounds = xgb_best_rounds_map[[key_xgb_w]],
    xgb_ds_rounds = ds_med_rounds
  ),
  train_runtime_sec = as.numeric((proc.time() - t_start)["elapsed"]),
  raw_md5 = unname(tools::md5sum(raw_csv_path)),
  cleaned_md5 = unname(tools::md5sum(cleaned_csv_path))
), "models/test_2025_predictions.rds")

elapsed <- as.numeric((proc.time() - t_start)["elapsed"])
message(sprintf("[Phase 7] predictive_modeling.R completed cleanly in %.1f seconds.", elapsed))
message(sprintf("[Phase 7] Raw MD5:     %s", unname(tools::md5sum(raw_csv_path))))
message(sprintf("[Phase 7] Cleaned MD5: %s", unname(tools::md5sum(cleaned_csv_path))))
