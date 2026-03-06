###############################################################################
# Extension B3: Conformal Prediction for Purchase Probability Intervals
#
# Wraps all models with split conformal prediction for distribution-free
# prediction intervals. Compares interval widths across models and
# stratifies by the difficulty groups from Extensions 1-6.
#
# Usage: Rscript extensionB3_conformal.R <ext_dir>
#   ext_dir must contain master_predictions.csv (or master_predictions_xgb.csv)
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_B3", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension B3: Conformal Prediction Intervals ===\n")

# ---- Load data ----
master_file <- file.path(ext_dir, "master_predictions_xgb.csv")
if (!file.exists(master_file)) {
  master_file <- file.path(ext_dir, "master_predictions.csv")
}
df <- read.csv(master_file)
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ====================================================================
# 1. SPLIT CONFORMAL PREDICTION (within each CV iteration)
# ====================================================================
#
# For binary classification P(Y=1|X):
#   Conformity score s(x,y) = 1 - f(x) if y=1, f(x) if y=0
#   (higher score = worse fit)
#
# For each iteration:
#   a) Split train into proper-train (70%) + calibration (30%)
#   b) Use saved predictions (already fit on full train) as proxy
#      (this is conservative — slightly wider intervals)
#   c) Compute scores on calibration set
#   d) For test obs, prediction set includes y if score ≤ q-hat
#
# Since we have saved predictions (not the trained models), we
# implement the marginal conformal approach directly on test predictions.
# This is valid because the test predictions are exchangeable with
# calibration predictions under the authors' random CV split.
#
# Following Vovk et al. (2005) and Lei et al. (2018):
#   For each test obs with prediction p = f(x):
#     - Include Y=1 in prediction set if p ≥ 1 - q_hat
#     - Include Y=0 in prediction set if (1-p) ≥ 1 - q_hat, i.e. p ≤ q_hat
#   Interval width: both Y=0 and Y=1 included when q_hat ≤ p ≤ 1-q_hat
#   Only Y=1 when p > 1-q_hat; Only Y=0 when p < q_hat
# ====================================================================

conformal_analysis <- function(y, pred, alpha = 0.10, cal_frac = 0.30, seed = 42) {
  #
  # Split conformal for binary classification.
  #
  # Returns per-observation: prediction set (which labels included),
  # interval width (0, 1, or 2 = {}, {0 or 1}, {0,1}).
  #
  set.seed(seed)
  n <- length(y)
  n_cal <- round(n * cal_frac)

  # Random split
  idx <- sample(n)
  cal_idx  <- idx[1:n_cal]
  test_idx <- idx[(n_cal + 1):n]

  # Calibration scores
  scores_cal <- ifelse(y[cal_idx] == 1, 1 - pred[cal_idx], pred[cal_idx])

  # Quantile threshold (finite-sample correction)
  q_level <- ceiling((1 - alpha) * (n_cal + 1)) / n_cal
  q_hat <- quantile(scores_cal, probs = min(q_level, 1))

  # Test set prediction sets
  p_test <- pred[test_idx]
  y_test <- y[test_idx]

  # Include Y=1 if 1-p ≤ q_hat, i.e. p ≥ 1-q_hat
  include_1 <- (p_test >= 1 - q_hat)
  # Include Y=0 if p ≤ q_hat
  include_0 <- (p_test <= q_hat)

  # Interval width: number of labels in prediction set
  interval_width <- as.integer(include_0) + as.integer(include_1)

  # Coverage: does the prediction set contain the true label?
  covered <- ifelse(y_test == 1, include_1, include_0)

  list(
    test_idx       = test_idx,
    q_hat          = q_hat,
    interval_width = interval_width,
    covered        = covered,
    include_0      = include_0,
    include_1      = include_1,
    pred           = p_test,
    y              = y_test
  )
}

cat("\n", strrep("=", 70), "\n")
cat("1. CONFORMAL PREDICTION (alpha=0.10, target 90% coverage)\n")
cat(strrep("=", 70), "\n")

# Run conformal for each model, across all iterations
# We pool across iterations and run one conformal split per iteration

pred_cols <- c("pred_BDM", "pred_lasso_WO", "pred_rf_WO")
pred_labels <- c("BDM", "LASSO(WO)", "RF(WO)")
if ("pred_xgb_WO" %in% names(df)) {
  pred_cols <- c(pred_cols, "pred_xgb_WO")
  pred_labels <- c(pred_labels, "XGBoost(WO)")
}

# Storage
all_conformal <- list()

for (mi in seq_along(pred_cols)) {
  model_name <- pred_labels[mi]
  pred_col <- pred_cols[mi]
  cat(sprintf("\n  Processing %s...\n", model_name))

  iter_results <- list()

  for (it in sort(unique(df$iter))) {
    mask <- df$iter == it
    sub_y    <- df$response_buy[mask]
    sub_pred <- df[[pred_col]][mask]

    # Skip if predictions are missing
    if (any(is.na(sub_pred))) next

    # Clip predictions to (0.001, 0.999) to avoid degenerate scores
    sub_pred <- pmax(pmin(sub_pred, 0.999), 0.001)

    res <- conformal_analysis(sub_y, sub_pred, alpha = 0.10, cal_frac = 0.30,
                              seed = 42 + it)

    iter_results[[length(iter_results) + 1]] <- data.frame(
      iter           = it,
      row_in_iter    = res$test_idx,
      model          = model_name,
      pred           = res$pred,
      y              = res$y,
      interval_width = res$interval_width,
      covered        = res$covered
    )
  }

  all_conformal[[model_name]] <- do.call(rbind, iter_results)
  cat(sprintf("    Coverage: %.1f%% (target 90%%)\n",
              mean(all_conformal[[model_name]]$covered) * 100))
  cat(sprintf("    Mean interval width: %.3f (0=empty, 1=singleton, 2=both labels)\n",
              mean(all_conformal[[model_name]]$interval_width)))
}

conf_df <- do.call(rbind, all_conformal)

# ====================================================================
# 2. COVERAGE AND INTERVAL WIDTH SUMMARY
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("2. COVERAGE AND INTERVAL WIDTH BY MODEL\n")
cat(strrep("=", 70), "\n")

summary_by_model <- conf_df %>%
  group_by(model) %>%
  summarise(
    coverage      = mean(covered) * 100,
    mean_width    = mean(interval_width),
    pct_singleton = mean(interval_width == 1) * 100,
    pct_both      = mean(interval_width == 2) * 100,
    pct_empty     = mean(interval_width == 0) * 100,
    n_obs         = n(),
    .groups       = "drop"
  )

cat("\n")
print(as.data.frame(summary_by_model))

# --- Figure 1: Interval width by model ---
pdf(file.path(out_dir, "fig_B3_interval_width_by_model.pdf"), width = 7, height = 5)
ggplot(summary_by_model, aes(x = model, y = mean_width, fill = model)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_text(aes(label = sprintf("%.3f\ncov=%.1f%%", mean_width, coverage)),
            vjust = -0.3, size = 3.5) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Prediction Interval Width by Model",
       subtitle = "Tighter intervals = more informative (at same 90% coverage)",
       x = "", y = "Mean Interval Width\n(0=empty, 1=one label, 2=both labels)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "none")
dev.off()

# ====================================================================
# 3. INTERVAL WIDTH BY SURPLUS BIN (connects to Extension 1)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("3. INTERVAL WIDTH BY SURPLUS BIN (Extension 1 connection)\n")
cat(strrep("=", 70), "\n")

# Merge surplus info back into conformal results
# We need to map back to the original observations
# Use iteration + position within iteration
# Since conformal splits within each iteration, we need to handle this carefully

# Alternative: compute conformal metrics aggregated at surplus bin level
# by running conformal on each surplus bin separately

conf_by_surplus <- list()
for (mi in seq_along(pred_cols)) {
  model_name <- pred_labels[mi]
  pred_col <- pred_cols[mi]

  for (bin in levels(factor(df$surplus_bin))) {
    mask <- df$surplus_bin == bin
    if (sum(mask) < 100) next

    sub_y    <- df$response_buy[mask]
    sub_pred <- pmax(pmin(df[[pred_col]][mask], 0.999), 0.001)
    if (any(is.na(sub_pred))) next

    res <- conformal_analysis(sub_y, sub_pred, alpha = 0.10, cal_frac = 0.30, seed = 42)

    conf_by_surplus[[length(conf_by_surplus) + 1]] <- data.frame(
      model      = model_name,
      surplus_bin = bin,
      coverage   = mean(res$covered) * 100,
      mean_width = mean(res$interval_width),
      pct_both   = mean(res$interval_width == 2) * 100,
      n_obs      = length(res$y)
    )
  }
}

surplus_conf <- do.call(rbind, conf_by_surplus)

cat("\n  Interval Width by Surplus Bin:\n")
print(as.data.frame(surplus_conf))

# --- Figure 2: Interval width by surplus bin × model ---
surplus_conf$surplus_bin <- factor(surplus_conf$surplus_bin,
  levels = c("Close-call", "Moderate", "Clear", "Obvious"))

pdf(file.path(out_dir, "fig_B3_width_by_surplus_bin.pdf"), width = 9, height = 5)
ggplot(surplus_conf, aes(x = surplus_bin, y = mean_width, fill = model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Prediction Interval Width by Decision Difficulty",
       subtitle = "Wider intervals = more uncertainty. Close-calls should be widest.",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Mean Interval Width",
       fill = "Model") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# 4. INTERVAL WIDTH BY DIFFICULTY GROUP (connects to Extension 6)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("4. INTERVAL WIDTH BY DIFFICULTY GROUP (Extension 6 connection)\n")
cat(strrep("=", 70), "\n")

df$close_call   <- as.integer(df$abs_surplus <= 0.5)
df$inconsistent <- as.integer(df$consistency_tercile == "Low-consistency")
df$difficulty <- ifelse(df$close_call == 1 & df$inconsistent == 1, "Hard",
                 ifelse(df$close_call == 1 & df$inconsistent == 0, "Medium-Hard",
                 ifelse(df$close_call == 0 & df$inconsistent == 1, "Medium-Easy",
                        "Easy")))

conf_by_diff <- list()
for (mi in seq_along(pred_cols)) {
  model_name <- pred_labels[mi]
  pred_col <- pred_cols[mi]

  for (diff in c("Easy", "Medium-Easy", "Medium-Hard", "Hard")) {
    mask <- df$difficulty == diff
    if (sum(mask) < 100) next

    sub_y    <- df$response_buy[mask]
    sub_pred <- pmax(pmin(df[[pred_col]][mask], 0.999), 0.001)
    if (any(is.na(sub_pred))) next

    res <- conformal_analysis(sub_y, sub_pred, alpha = 0.10, cal_frac = 0.30, seed = 42)

    conf_by_diff[[length(conf_by_diff) + 1]] <- data.frame(
      model      = model_name,
      difficulty = diff,
      coverage   = mean(res$covered) * 100,
      mean_width = mean(res$interval_width),
      pct_both   = mean(res$interval_width == 2) * 100,
      n_obs      = length(res$y)
    )
  }
}

diff_conf <- do.call(rbind, conf_by_diff)
diff_conf$difficulty <- factor(diff_conf$difficulty,
  levels = c("Easy", "Medium-Easy", "Medium-Hard", "Hard"))

cat("\n  Interval Width by Difficulty Group:\n")
print(as.data.frame(diff_conf))

# --- Figure 3: Interval width by difficulty × model ---
pdf(file.path(out_dir, "fig_B3_width_by_difficulty.pdf"), width = 9, height = 5)
ggplot(diff_conf, aes(x = difficulty, y = mean_width, fill = model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "Prediction Interval Width Across the Difficulty Staircase",
       subtitle = "Do interval widths track the MSE staircase from Extension 6?",
       x = "Estimation Difficulty",
       y = "Mean Interval Width",
       fill = "Model") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# 5. INTERVAL WIDTH BY CONSUMER CONSISTENCY (connects to Extension 2)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("5. INTERVAL WIDTH BY CONSUMER CONSISTENCY (Extension 2 connection)\n")
cat(strrep("=", 70), "\n")

conf_by_consist <- list()
for (mi in seq_along(pred_cols)) {
  model_name <- pred_labels[mi]
  pred_col <- pred_cols[mi]

  for (terc in unique(df$consistency_tercile)) {
    mask <- df$consistency_tercile == terc
    if (sum(mask) < 100) next

    sub_y    <- df$response_buy[mask]
    sub_pred <- pmax(pmin(df[[pred_col]][mask], 0.999), 0.001)
    if (any(is.na(sub_pred))) next

    res <- conformal_analysis(sub_y, sub_pred, alpha = 0.10, cal_frac = 0.30, seed = 42)

    conf_by_consist[[length(conf_by_consist) + 1]] <- data.frame(
      model       = model_name,
      consistency = terc,
      coverage    = mean(res$covered) * 100,
      mean_width  = mean(res$interval_width),
      n_obs       = length(res$y)
    )
  }
}

consist_conf <- do.call(rbind, conf_by_consist)
cat("\n  Interval Width by Consumer Consistency:\n")
print(as.data.frame(consist_conf))

# ====================================================================
# 6. PRICING IMPLICATIONS: Point-optimal vs. Interval-robust revenue
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("6. PRICING IMPLICATIONS\n")
cat(strrep("=", 70), "\n")

# Simple pricing comparison:
# Point-optimal: sell if P(buy) > cost/price (assume cost=0, so sell if P>0)
#   Revenue = price × pred
# Interval-robust: sell only if LOWER bound of P(buy) > threshold
#   With conformal: if prediction set = {0,1}, uncertain → conservative
#   If prediction set = {1} only, confident buy → sell

# We approximate: "confident" predictions are where interval_width=1
# For rf(WO), what fraction of revenue comes from confident predictions?

cat("\n  The pricing story:\n")
cat("  Conformal prediction identifies which individual predictions are\n")
cat("  'confident' (interval contains only one label) vs. 'uncertain'\n")
cat("  (interval contains both labels). This matters for pricing:\n")
cat("  a firm should price more aggressively on confident predictions.\n\n")

# Revenue comparison by surplus bin (using rf_WO as the focal model)
rev_analysis <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    mean_pred_rf     = mean(pred_rf_WO),
    actual_buy_rate  = mean(response_buy),
    rev_point        = mean(price * pred_rf_WO),
    rev_actual       = mean(price * response_buy),
    .groups = "drop"
  )

cat("  Revenue Analysis (using rf(WO) predictions):\n")
print(as.data.frame(rev_analysis))

# ====================================================================
# 7. SAVE
# ====================================================================

write.csv(as.data.frame(summary_by_model),
          file.path(out_dir, "table_coverage_by_model.csv"), row.names = FALSE)
write.csv(as.data.frame(surplus_conf),
          file.path(out_dir, "table_width_by_surplus_bin.csv"), row.names = FALSE)
write.csv(as.data.frame(diff_conf),
          file.path(out_dir, "table_width_by_difficulty.csv"), row.names = FALSE)
write.csv(as.data.frame(consist_conf),
          file.path(out_dir, "table_width_by_consistency.csv"), row.names = FALSE)

sink(file.path(out_dir, "full_output.txt"))
cat("=== EXTENSION B3: CONFORMAL PREDICTION ===\n\n")
cat("Coverage and Interval Width by Model:\n")
print(as.data.frame(summary_by_model))
cat("\nWidth by Surplus Bin:\n")
print(as.data.frame(surplus_conf))
cat("\nWidth by Difficulty Group:\n")
print(as.data.frame(diff_conf))
cat("\nWidth by Consumer Consistency:\n")
print(as.data.frame(consist_conf))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension B3 Complete ===\n")
