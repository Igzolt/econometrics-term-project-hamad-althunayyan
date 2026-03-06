###############################################################################
# Extension 2: Consistent vs. Inconsistent Consumers
#
# Tests whether ML's advantage concentrates among consumers whose stated WTP
# poorly predicts their actual purchase behavior ("inconsistent" consumers).
#
# Usage: Rscript extension2_consistency.R <ext_dir>
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_2", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension 2: Consistent vs. Inconsistent Consumers ===\n")

# ---- Load data ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
subj <- read.csv(file.path(ext_dir, "subject_consistency.csv"))
cat(sprintf("  Loaded %d observations, %d subjects\n", nrow(df), nrow(subj)))

# ====================================================================
# FIGURE 1: Distribution of Consumer Consistency
# ====================================================================

pdf(file.path(out_dir, "fig_ext2_consistency_distribution.pdf"), width = 7, height = 5)
ggplot(subj, aes(x = subj_BDM_MSE)) +
  geom_histogram(bins = 15, fill = "steelblue", color = "white", alpha = 0.8) +
  geom_vline(xintercept = quantile(subj$subj_BDM_MSE, c(1/3, 2/3)),
             linetype = "dashed", color = "red") +
  labs(title = "Distribution of Consumer Consistency",
       subtitle = "Higher BDM MSE = more inconsistent. Red lines = tercile boundaries.",
       x = "Per-Subject BDM MSE (averaged across all items and iterations)",
       y = "Count") +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# FIGURE 2: ML Improvement vs. Consumer Consistency (scatter)
# ====================================================================

subj_delta <- df %>%
  group_by(subj_idx) %>%
  summarise(
    delta_rf    = mean(delta_rf_WO),
    delta_lasso = mean(delta_lasso_WO),
    .groups = "drop"
  )
subj_delta <- merge(subj_delta, subj, by = "subj_idx")

pdf(file.path(out_dir, "fig_ext2_delta_vs_consistency.pdf"), width = 7, height = 5)
ggplot(subj_delta, aes(x = subj_BDM_MSE, y = delta_rf)) +
  geom_point(size = 3, alpha = 0.7, color = "steelblue") +
  geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray40") +
  labs(title = "ML Advantage vs. Consumer Consistency",
       subtitle = "Each dot = one subject. Positive = rf(WO) better than BDM.",
       x = "Per-Subject BDM MSE (higher = more inconsistent)",
       y = expression(Delta ~ MSE ~ (BDM^2 - rf(WO)^2))) +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# FIGURE 3: MSE by Consistency Tercile (grouped bar)
# ====================================================================

mse_by_consist <- df %>%
  group_by(consistency_tercile) %>%
  summarise(
    MSE_BDM   = mean(se_BDM),
    MSE_rf_WO = mean(se_rf_WO),
    MSE_lasso_WO = mean(se_lasso_WO),
    n_obs     = n(),
    .groups = "drop"
  )

cat("\n  MSE by Consistency Tercile:\n")
print(as.data.frame(mse_by_consist))

mse_long <- melt(mse_by_consist[, c("consistency_tercile", "MSE_BDM", "MSE_rf_WO", "MSE_lasso_WO")],
                 id.vars = "consistency_tercile", variable.name = "Model", value.name = "MSE")
mse_long$Model <- gsub("MSE_", "", mse_long$Model)

pdf(file.path(out_dir, "fig_ext2_mse_by_consistency.pdf"), width = 7, height = 5)
ggplot(mse_long, aes(x = consistency_tercile, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "black", "rf_WO" = "steelblue", "lasso_WO" = "coral")) +
  labs(title = "Out-of-Sample MSE by Consumer Consistency",
       subtitle = "Low-consistency = BDM predicts poorly for this subject",
       x = "Consumer Consistency Tercile",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 4: Heatmap - Consistency Tercile × Surplus Bin
# ====================================================================

interaction_df <- df %>%
  group_by(consistency_tercile, surplus_bin) %>%
  summarise(
    delta_rf = mean(delta_rf_WO),
    n_obs    = n(),
    .groups  = "drop"
  )

pdf(file.path(out_dir, "fig_ext2_heatmap_consistency_surplus.pdf"), width = 8, height = 5)
ggplot(interaction_df, aes(x = surplus_bin, y = consistency_tercile, fill = delta_rf)) +
  geom_tile(color = "white", size = 1) +
  geom_text(aes(label = sprintf("%.4f\n(n=%d)", delta_rf, n_obs)), size = 3.5) +
  scale_fill_gradient2(low = "red", mid = "white", high = "steelblue", midpoint = 0,
                       name = expression(Delta ~ MSE)) +
  labs(title = "ML Advantage: Interaction of Decision Difficulty × Consumer Consistency",
       subtitle = "Blue = ML helps more. Combines Extensions 1 and 2.",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Consumer Consistency Tercile") +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# TABLE: Meta-Regression
# ====================================================================

cat("\n  === Meta-Regression: Δ_MSE on Consumer Consistency ===\n")

# Model 1: Continuous
reg1 <- lm(delta_rf_WO ~ subj_BDM_MSE, data = df)
cat("\n  Model 1: Δ_MSE ~ subject BDM_MSE\n")
print(summary(reg1))

# Model 2: Interaction with surplus
reg2 <- lm(delta_rf_WO ~ abs_surplus + subj_BDM_MSE + abs_surplus:subj_BDM_MSE, data = df)
cat("\n  Model 2: Δ_MSE ~ |surplus| + BDM_MSE + interaction\n")
print(summary(reg2))

# Model 3: Terciles
df$consistency_tercile <- relevel(factor(df$consistency_tercile), ref = "High-consistency")
reg3 <- lm(delta_rf_WO ~ consistency_tercile, data = df)
cat("\n  Model 3: Δ_MSE ~ consistency terciles (High omitted)\n")
print(summary(reg3))

# ---- Save ----
write.csv(as.data.frame(mse_by_consist), file.path(out_dir, "table_mse_by_consistency.csv"), row.names = FALSE)
write.csv(as.data.frame(interaction_df), file.path(out_dir, "table_interaction_consistency_surplus.csv"), row.names = FALSE)
write.csv(subj_delta, file.path(out_dir, "table_subject_level_results.csv"), row.names = FALSE)

sink(file.path(out_dir, "regression_output.txt"))
cat("=== Model 1: Δ_MSE ~ subject BDM_MSE ===\n")
print(summary(reg1))
cat("\n=== Model 2: Δ_MSE ~ |surplus| + BDM_MSE + interaction ===\n")
print(summary(reg2))
cat("\n=== Model 3: Δ_MSE ~ consistency terciles ===\n")
print(summary(reg3))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 2 Complete ===\n")
