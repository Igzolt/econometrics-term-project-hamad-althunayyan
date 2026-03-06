###############################################################################
# Extension 5: Algorithm Selection by Subgroup
#
# Compares lasso(WO) vs. rf(WO) across subgroups. Tests whether random forest's
# additional complexity only pays off in "hard" estimation environments
# (inconsistent consumers, close-call decisions).
#
# Usage: Rscript extension5_algorithm.R <ext_dir>
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_5", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension 5: Algorithm Selection by Subgroup ===\n")

# ---- Load data ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ---- RF advantage over LASSO ----
df$rf_vs_lasso <- df$se_lasso_WO - df$se_rf_WO  # positive = RF better than LASSO

# ====================================================================
# FIGURE 1: Staircase — BDM vs. LASSO vs. RF by surplus bin
# ====================================================================

mse_by_bin <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    BDM      = mean(se_BDM),
    lasso_WO = mean(se_lasso_WO),
    rf_WO    = mean(se_rf_WO),
    n_obs    = n(),
    .groups  = "drop"
  )

cat("\n  MSE Staircase by Surplus Bin:\n")
print(as.data.frame(mse_by_bin))

mse_long <- melt(mse_by_bin[, c("surplus_bin", "BDM", "lasso_WO", "rf_WO")],
                 id.vars = "surplus_bin", variable.name = "Model", value.name = "MSE")
# Order models by complexity
mse_long$Model <- factor(mse_long$Model, levels = c("BDM", "lasso_WO", "rf_WO"))

pdf(file.path(out_dir, "fig_ext5_staircase_surplus.pdf"), width = 8, height = 5)
ggplot(mse_long, aes(x = surplus_bin, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "gray30", "lasso_WO" = "coral", "rf_WO" = "steelblue"),
                    labels = c("BDM (no ML)", "LASSO (linear ML)", "Random Forest (nonlinear ML)")) +
  labs(title = "Returns to Algorithmic Complexity by Decision Difficulty",
       subtitle = "The gap between models widens for close-call decisions",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 2: Staircase by consumer consistency
# ====================================================================

mse_by_consist <- df %>%
  group_by(consistency_tercile) %>%
  summarise(
    BDM      = mean(se_BDM),
    lasso_WO = mean(se_lasso_WO),
    rf_WO    = mean(se_rf_WO),
    n_obs    = n(),
    .groups  = "drop"
  )

cat("\n  MSE Staircase by Consumer Consistency:\n")
print(as.data.frame(mse_by_consist))

mse_long2 <- melt(mse_by_consist[, c("consistency_tercile", "BDM", "lasso_WO", "rf_WO")],
                  id.vars = "consistency_tercile", variable.name = "Model", value.name = "MSE")
mse_long2$Model <- factor(mse_long2$Model, levels = c("BDM", "lasso_WO", "rf_WO"))

pdf(file.path(out_dir, "fig_ext5_staircase_consistency.pdf"), width = 8, height = 5)
ggplot(mse_long2, aes(x = consistency_tercile, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "gray30", "lasso_WO" = "coral", "rf_WO" = "steelblue"),
                    labels = c("BDM (no ML)", "LASSO (linear ML)", "Random Forest (nonlinear ML)")) +
  labs(title = "Returns to Algorithmic Complexity by Consumer Type",
       subtitle = "Random forest's edge over LASSO grows for inconsistent consumers",
       x = "Consumer Consistency Tercile",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 3: RF's marginal advantage over LASSO by subgroup (heatmap)
# ====================================================================

rf_margin <- df %>%
  group_by(consistency_tercile, surplus_bin) %>%
  summarise(
    rf_vs_lasso = mean(rf_vs_lasso),
    n_obs       = n(),
    .groups     = "drop"
  )

cat("\n  RF Marginal Advantage over LASSO (se_lasso - se_rf):\n")
print(as.data.frame(rf_margin))

pdf(file.path(out_dir, "fig_ext5_rf_vs_lasso_heatmap.pdf"), width = 8, height = 5)
ggplot(rf_margin, aes(x = surplus_bin, y = consistency_tercile, fill = rf_vs_lasso)) +
  geom_tile(color = "white", linewidth = 1) +
  geom_text(aes(label = sprintf("%.4f\n(n=%d)", rf_vs_lasso, n_obs)), size = 3.5) +
  scale_fill_gradient2(low = "coral", mid = "white", high = "steelblue", midpoint = 0,
                       name = "RF − LASSO\nadvantage") +
  labs(title = "When Does Random Forest Beat LASSO?",
       subtitle = "Blue = RF adds value over LASSO. Positive = RF has lower MSE.",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Consumer Consistency Tercile") +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# FIGURE 4: Incremental gain decomposition
# ====================================================================

increments <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    gain_BDM_to_LASSO = mean(se_BDM) - mean(se_lasso_WO),
    gain_LASSO_to_RF  = mean(se_lasso_WO) - mean(se_rf_WO),
    gain_total        = mean(se_BDM) - mean(se_rf_WO),
    pct_from_LASSO    = (mean(se_BDM) - mean(se_lasso_WO)) / (mean(se_BDM) - mean(se_rf_WO)) * 100,
    pct_from_RF       = (mean(se_lasso_WO) - mean(se_rf_WO)) / (mean(se_BDM) - mean(se_rf_WO)) * 100,
    .groups = "drop"
  )

cat("\n  Incremental Gain Decomposition:\n")
print(as.data.frame(increments))

inc_long <- melt(increments[, c("surplus_bin", "gain_BDM_to_LASSO", "gain_LASSO_to_RF")],
                 id.vars = "surplus_bin", variable.name = "Step", value.name = "MSE_Reduction")
inc_long$Step <- factor(inc_long$Step, levels = c("gain_LASSO_to_RF", "gain_BDM_to_LASSO"),
                        labels = c("LASSO → RF (nonlinear gain)", "BDM → LASSO (linear ML gain)"))

pdf(file.path(out_dir, "fig_ext5_incremental_gains.pdf"), width = 8, height = 5)
ggplot(inc_long, aes(x = surplus_bin, y = MSE_Reduction, fill = Step)) +
  geom_bar(stat = "identity", position = "stack", width = 0.5) +
  scale_fill_manual(values = c("BDM → LASSO (linear ML gain)" = "coral",
                               "LASSO → RF (nonlinear gain)" = "steelblue")) +
  labs(title = "Decomposing ML's Advantage: Linear vs. Nonlinear Gains",
       subtitle = "How much of the BDM → RF improvement comes from each step?",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "MSE Reduction") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# TABLE: Meta-Regression — RF vs. LASSO
# ====================================================================

cat("\n  === Meta-Regression: RF advantage over LASSO ===\n")

reg1 <- lm(rf_vs_lasso ~ abs_surplus, data = df)
cat("\n  Model 1: RF_vs_LASSO ~ |surplus|\n")
print(summary(reg1))

reg2 <- lm(rf_vs_lasso ~ subj_BDM_MSE, data = df)
cat("\n  Model 2: RF_vs_LASSO ~ consumer consistency\n")
print(summary(reg2))

reg3 <- lm(rf_vs_lasso ~ abs_surplus + subj_BDM_MSE + abs_surplus:subj_BDM_MSE, data = df)
cat("\n  Model 3: RF_vs_LASSO ~ |surplus| + consistency + interaction\n")
print(summary(reg3))

# ---- Save ----
write.csv(as.data.frame(mse_by_bin), file.path(out_dir, "table_staircase_surplus.csv"), row.names = FALSE)
write.csv(as.data.frame(mse_by_consist), file.path(out_dir, "table_staircase_consistency.csv"), row.names = FALSE)
write.csv(as.data.frame(rf_margin), file.path(out_dir, "table_rf_vs_lasso_heatmap.csv"), row.names = FALSE)
write.csv(as.data.frame(increments), file.path(out_dir, "table_incremental_gains.csv"), row.names = FALSE)

sink(file.path(out_dir, "regression_output.txt"))
cat("=== Model 1: RF_vs_LASSO ~ |surplus| ===\n")
print(summary(reg1))
cat("\n=== Model 2: RF_vs_LASSO ~ consumer consistency ===\n")
print(summary(reg2))
cat("\n=== Model 3: RF_vs_LASSO ~ |surplus| + consistency + interaction ===\n")
print(summary(reg3))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 5 Complete ===\n")
