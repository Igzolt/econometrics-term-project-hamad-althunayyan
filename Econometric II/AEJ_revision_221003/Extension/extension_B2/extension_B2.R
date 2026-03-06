###############################################################################
# Extension B2: XGBoost + SHAP Feature Decomposition
#
# Analyzes SHAP values to explain WHY ML outperforms BDM. Connects to
# Part A by stratifying SHAP importance across the subgroups identified
# in Extensions 1-6.
#
# Usage: Rscript extensionB2_shap.R <ext_dir>
#   ext_dir must contain master_predictions_xgb.csv (from combine_xgb_predictions.R)
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_B2", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension B2: XGBoost + SHAP Feature Decomposition ===\n")

# ---- Load data ----
master_file <- file.path(ext_dir, "master_predictions_xgb.csv")
if (!file.exists(master_file)) {
  # Fall back to original master if XGBoost not yet merged
  cat("  master_predictions_xgb.csv not found, trying master_predictions.csv\n")
  master_file <- file.path(ext_dir, "master_predictions.csv")
}
df <- read.csv(master_file)
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# Check for required columns
has_xgb  <- "pred_xgb_WO" %in% names(df)
has_shap <- "shap_wtp" %in% names(df)

if (!has_xgb) {
  cat("  WARNING: No XGBoost predictions found.\n")
  cat("  Run extract_predictions_xgb.R + combine_xgb_predictions.R first.\n")
}
if (!has_shap) {
  stop("No SHAP columns found. Run the XGBoost extraction pipeline first.")
}

# ====================================================================
# 1. XGBoost PERFORMANCE COMPARISON
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("1. XGBOOST PERFORMANCE VS. OTHER MODELS\n")
cat(strrep("=", 70), "\n")

model_mse <- data.frame(
  Model = c("BDM", "BDM_GoS", "LASSO(WO)", "RF(WO)", "XGBoost(WO)"),
  MSE   = c(mean(df$se_BDM), mean(df$se_BDM_GoS),
            mean(df$se_lasso_WO), mean(df$se_rf_WO),
            if (has_xgb) mean(df$se_xgb_WO, na.rm = TRUE) else NA)
)
model_mse <- model_mse[!is.na(model_mse$MSE), ]
model_mse$Improvement_over_BDM <- (model_mse$MSE[1] - model_mse$MSE) / model_mse$MSE[1] * 100

cat("\n  Model Comparison:\n")
print(model_mse)

# XGBoost MSE by surplus bin
if (has_xgb) {
  xgb_by_bin <- df %>%
    group_by(surplus_bin) %>%
    summarise(
      MSE_BDM   = mean(se_BDM),
      MSE_lasso = mean(se_lasso_WO),
      MSE_rf    = mean(se_rf_WO),
      MSE_xgb   = mean(se_xgb_WO, na.rm = TRUE),
      n_obs     = n(),
      .groups   = "drop"
    )
  cat("\n  XGBoost MSE by Surplus Bin:\n")
  print(as.data.frame(xgb_by_bin))
}

# ====================================================================
# 2. GLOBAL SHAP ANALYSIS
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("2. GLOBAL SHAP FEATURE IMPORTANCE\n")
cat(strrep("=", 70), "\n")

# SHAP columns available
shap_cols <- grep("^shap_", names(df), value = TRUE)
shap_cols <- shap_cols[shap_cols != "shap_bias"]
cat(sprintf("  SHAP feature groups: %s\n", paste(shap_cols, collapse = ", ")))

# Mean |SHAP| for each feature group
mean_abs_shap <- sapply(shap_cols, function(col) mean(abs(df[[col]]), na.rm = TRUE))
shap_importance <- data.frame(
  Feature    = gsub("shap_", "", names(mean_abs_shap)),
  Mean_SHAP  = as.numeric(mean_abs_shap),
  stringsAsFactors = FALSE
) %>% arrange(desc(Mean_SHAP))

shap_importance$Pct <- shap_importance$Mean_SHAP / sum(shap_importance$Mean_SHAP) * 100

cat("\n  Global Feature Importance (mean |SHAP|):\n")
print(shap_importance)

# --- Figure 1: Global SHAP importance bar chart ---
shap_importance$Feature <- factor(shap_importance$Feature,
                                   levels = rev(shap_importance$Feature))

pdf(file.path(out_dir, "fig_B2_shap_global_importance.pdf"), width = 7, height = 4)
ggplot(shap_importance, aes(x = Feature, y = Mean_SHAP)) +
  geom_bar(stat = "identity", fill = "steelblue", width = 0.6) +
  geom_text(aes(label = sprintf("%.1f%%", Pct)), hjust = -0.2, size = 3.5) +
  coord_flip() +
  labs(title = "What Drives XGBoost's Predictions?",
       subtitle = "Mean |SHAP| by feature group (higher = more important)",
       x = "", y = "Mean |SHAP value|") +
  theme_minimal(base_size = 12)
dev.off()

# ====================================================================
# 3. SHAP BY SURPLUS BIN (connects to Extension 1)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("3. SHAP BY SURPLUS BIN (Extension 1 connection)\n")
cat(strrep("=", 70), "\n")

shap_by_bin <- df %>%
  group_by(surplus_bin) %>%
  summarise(across(all_of(shap_cols), ~ mean(abs(.), na.rm = TRUE)),
            n_obs = n(), .groups = "drop")

cat("\n  Mean |SHAP| by Surplus Bin:\n")
print(as.data.frame(shap_by_bin))

# Reshape for plotting
shap_bin_long <- melt(
  shap_by_bin[, c("surplus_bin", shap_cols)],
  id.vars = "surplus_bin", variable.name = "Feature", value.name = "Mean_SHAP"
)
shap_bin_long$Feature <- gsub("shap_", "", shap_bin_long$Feature)

# --- Figure 2: Stacked SHAP by surplus bin ---
pdf(file.path(out_dir, "fig_B2_shap_by_surplus_bin.pdf"), width = 8, height = 5)
ggplot(shap_bin_long, aes(x = surplus_bin, y = Mean_SHAP, fill = Feature)) +
  geom_bar(stat = "identity", position = "stack", width = 0.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "SHAP Decomposition by Decision Difficulty",
       subtitle = "Which features matter more for close-call vs. obvious decisions?",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Mean |SHAP value|") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right")
dev.off()

# Relative importance within each bin
shap_pct_bin <- df %>%
  group_by(surplus_bin) %>%
  summarise(across(all_of(shap_cols), ~ mean(abs(.), na.rm = TRUE)),
            .groups = "drop") %>%
  mutate(total = rowSums(across(all_of(shap_cols)))) %>%
  mutate(across(all_of(shap_cols), ~ . / total * 100))

cat("\n  Relative SHAP importance (%) by Surplus Bin:\n")
print(as.data.frame(shap_pct_bin[, c("surplus_bin", shap_cols)]))

# ====================================================================
# 4. SHAP BY CONSUMER CONSISTENCY (connects to Extension 2)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("4. SHAP BY CONSUMER CONSISTENCY (Extension 2 connection)\n")
cat(strrep("=", 70), "\n")

shap_by_consist <- df %>%
  group_by(consistency_tercile) %>%
  summarise(across(all_of(shap_cols), ~ mean(abs(.), na.rm = TRUE)),
            n_obs = n(), .groups = "drop")

cat("\n  Mean |SHAP| by Consumer Consistency:\n")
print(as.data.frame(shap_by_consist))

shap_consist_long <- melt(
  shap_by_consist[, c("consistency_tercile", shap_cols)],
  id.vars = "consistency_tercile", variable.name = "Feature", value.name = "Mean_SHAP"
)
shap_consist_long$Feature <- gsub("shap_", "", shap_consist_long$Feature)

# --- Figure 3: SHAP by consistency ---
pdf(file.path(out_dir, "fig_B2_shap_by_consistency.pdf"), width = 8, height = 5)
ggplot(shap_consist_long, aes(x = consistency_tercile, y = Mean_SHAP, fill = Feature)) +
  geom_bar(stat = "identity", position = "stack", width = 0.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "SHAP Decomposition by Consumer Type",
       subtitle = "Does ML rely on different features for consistent vs. inconsistent consumers?",
       x = "Consumer Consistency Tercile",
       y = "Mean |SHAP value|") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right")
dev.off()

# ====================================================================
# 5. SHAP BY SURPLUS SIGN (connects to Extension 4)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("5. SHAP BY SURPLUS SIGN × CLOSE-CALL (Extension 4 connection)\n")
cat(strrep("=", 70), "\n")

df$surplus_sign <- ifelse(df$surplus > 0, "Positive", 
                   ifelse(df$surplus < 0, "Negative", "Tie"))
df$close_call <- ifelse(df$abs_surplus <= 0.5, "Close-call", "Not close-call")

# Focus on close-calls only (where Extension 4 found the biggest effects)
close_df <- df[df$close_call == "Close-call" & df$surplus_sign != "Tie", ]

shap_by_sign <- close_df %>%
  group_by(surplus_sign) %>%
  summarise(across(all_of(shap_cols), ~ mean(abs(.), na.rm = TRUE)),
            n_obs = n(), .groups = "drop")

cat("\n  Mean |SHAP| for Close-Call Decisions by Surplus Sign:\n")
print(as.data.frame(shap_by_sign))

shap_sign_long <- melt(
  shap_by_sign[, c("surplus_sign", shap_cols)],
  id.vars = "surplus_sign", variable.name = "Feature", value.name = "Mean_SHAP"
)
shap_sign_long$Feature <- gsub("shap_", "", shap_sign_long$Feature)

# --- Figure 4: SHAP for close-calls by surplus sign ---
pdf(file.path(out_dir, "fig_B2_shap_closecall_by_sign.pdf"), width = 8, height = 5)
ggplot(shap_sign_long, aes(x = surplus_sign, y = Mean_SHAP, fill = Feature)) +
  geom_bar(stat = "identity", position = "dodge", width = 0.7) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "How Does XGBoost Correct BDM's Directional Bias?",
       subtitle = "SHAP for close-call decisions: negative surplus = BDM predicts 0%, actual ~33%",
       x = "Surplus Direction (close-call decisions only)",
       y = "Mean |SHAP value|") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right")
dev.off()

# ====================================================================
# 6. SHAP DEPENDENCE: WTP feature
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("6. SHAP DEPENDENCE PLOTS\n")
cat(strrep("=", 70), "\n")

# WTP SHAP vs. surplus (the key relationship)
pdf(file.path(out_dir, "fig_B2_shap_dependence_wtp.pdf"), width = 8, height = 5)
# Subsample for plotting (full data too dense)
set.seed(42)
plot_idx <- sample(nrow(df), min(5000, nrow(df)))
plot_df <- df[plot_idx, ]

ggplot(plot_df, aes(x = surplus, y = shap_wtp, color = abs_surplus)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_smooth(method = "loess", color = "black", linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_viridis_c(name = "|Surplus|", option = "plasma") +
  labs(title = "SHAP Dependence: WTP Feature Group",
       subtitle = "How does WTP's contribution to prediction vary with consumer surplus?",
       x = "Consumer Surplus (WTP - Price)",
       y = "SHAP value (WTP group)") +
  theme_minimal(base_size = 12)
dev.off()

# Price SHAP vs. surplus
pdf(file.path(out_dir, "fig_B2_shap_dependence_price.pdf"), width = 8, height = 5)
ggplot(plot_df, aes(x = surplus, y = shap_price, color = abs_surplus)) +
  geom_point(alpha = 0.3, size = 0.8) +
  geom_smooth(method = "loess", color = "black", linewidth = 1) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
  geom_vline(xintercept = 0, linetype = "dashed", color = "gray50") +
  scale_color_viridis_c(name = "|Surplus|", option = "plasma") +
  labs(title = "SHAP Dependence: Price Feature",
       subtitle = "Does price sensitivity vary across the surplus distribution?",
       x = "Consumer Surplus (WTP - Price)",
       y = "SHAP value (Price)") +
  theme_minimal(base_size = 12)
dev.off()

# 2AFC SHAP vs. consistency (if available)
if ("shap_2afc" %in% names(df)) {
  pdf(file.path(out_dir, "fig_B2_shap_dependence_2afc.pdf"), width = 8, height = 5)
  ggplot(plot_df, aes(x = subj_BDM_MSE, y = shap_2afc, color = surplus_bin)) +
    geom_point(alpha = 0.3, size = 0.8) +
    geom_smooth(method = "loess", color = "black", linewidth = 1) +
    geom_hline(yintercept = 0, linetype = "dashed", color = "gray50") +
    labs(title = "SHAP Dependence: 2AFC Feature Group",
         subtitle = "Do pairwise comparisons matter more for inconsistent consumers?",
         x = "Subject BDM MSE (higher = more inconsistent)",
         y = "SHAP value (2AFC group)") +
    theme_minimal(base_size = 12) +
    theme(legend.position = "top")
  dev.off()
}

# ====================================================================
# 7. SHAP BY DIFFICULTY GROUP (connects to Extension 6)
# ====================================================================

cat("\n", strrep("=", 70), "\n")
cat("7. SHAP BY DIFFICULTY GROUP (Extension 6 connection)\n")
cat(strrep("=", 70), "\n")

df$inconsistent <- as.integer(df$consistency_tercile == "Low-consistency")
df$difficulty <- ifelse(df$close_call == "Close-call" & df$inconsistent == 1, "Hard",
                 ifelse(df$close_call == "Close-call" & df$inconsistent == 0, "Medium-Hard",
                 ifelse(df$close_call != "Close-call" & df$inconsistent == 1, "Medium-Easy",
                        "Easy")))
df$difficulty <- factor(df$difficulty,
  levels = c("Easy", "Medium-Easy", "Medium-Hard", "Hard"))

shap_by_diff <- df %>%
  filter(!is.na(difficulty)) %>%
  group_by(difficulty) %>%
  summarise(across(all_of(shap_cols), ~ mean(abs(.), na.rm = TRUE)),
            n_obs = n(), .groups = "drop")

cat("\n  Mean |SHAP| by Difficulty Group:\n")
print(as.data.frame(shap_by_diff))

shap_diff_long <- melt(
  shap_by_diff[, c("difficulty", shap_cols)],
  id.vars = "difficulty", variable.name = "Feature", value.name = "Mean_SHAP"
)
shap_diff_long$Feature <- gsub("shap_", "", shap_diff_long$Feature)

# --- Figure 5: SHAP by difficulty ---
pdf(file.path(out_dir, "fig_B2_shap_by_difficulty.pdf"), width = 9, height = 5)
ggplot(shap_diff_long, aes(x = difficulty, y = Mean_SHAP, fill = Feature)) +
  geom_bar(stat = "identity", position = "stack", width = 0.6) +
  scale_fill_brewer(palette = "Set2") +
  labs(title = "SHAP Decomposition Across the Difficulty Staircase",
       subtitle = "Which features become more important as estimation difficulty increases?",
       x = "Estimation Difficulty (from Extension 6)",
       y = "Mean |SHAP value|") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "right",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# 8. SAVE
# ====================================================================

write.csv(model_mse, file.path(out_dir, "table_model_comparison.csv"), row.names = FALSE)
write.csv(shap_importance, file.path(out_dir, "table_shap_global_importance.csv"), row.names = FALSE)
write.csv(as.data.frame(shap_by_bin), file.path(out_dir, "table_shap_by_surplus_bin.csv"), row.names = FALSE)
write.csv(as.data.frame(shap_by_consist), file.path(out_dir, "table_shap_by_consistency.csv"), row.names = FALSE)
write.csv(as.data.frame(shap_by_diff), file.path(out_dir, "table_shap_by_difficulty.csv"), row.names = FALSE)

sink(file.path(out_dir, "full_output.txt"))
cat("=== EXTENSION B2: XGBOOST + SHAP ===\n\n")
cat("Model Comparison:\n")
print(model_mse)
cat("\nGlobal SHAP Importance:\n")
print(shap_importance)
cat("\nSHAP by Surplus Bin:\n")
print(as.data.frame(shap_by_bin))
cat("\nSHAP by Consumer Consistency:\n")
print(as.data.frame(shap_by_consist))
cat("\nSHAP by Difficulty Group:\n")
print(as.data.frame(shap_by_diff))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension B2 Complete ===\n")
