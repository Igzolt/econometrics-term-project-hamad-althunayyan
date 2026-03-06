###############################################################################
# Extension 1: Close-Call vs. Obvious Decisions
#
# Tests whether ML's advantage over BDM concentrates near the indifference
# zone (|WTP - Price| ≈ 0), where pricing decisions actually matter.
#
# Usage: Rscript extension1_surplus.R <ext_dir>
#   ext_dir: path to Extension/ folder (must contain master_predictions.csv)
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_1", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)

cat("=== Extension 1: Close-Call vs. Obvious Decisions ===\n")

# ---- Load master predictions ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ====================================================================
# FIGURE 1: MSE by Surplus Bin (BDM vs rf(WO) vs lasso(WO))
# ====================================================================

mse_by_bin <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    MSE_BDM      = mean(se_BDM),
    MSE_BDM_GoS  = mean(se_BDM_GoS),
    MSE_rf_WO    = mean(se_rf_WO),
    MSE_lasso_WO = mean(se_lasso_WO),
    n_obs        = n(),
    .groups = "drop"
  )

cat("\n  MSE by Surplus Bin:\n")
print(as.data.frame(mse_by_bin))

# Reshape for plotting
library(reshape2)
mse_long <- melt(mse_by_bin[, c("surplus_bin", "MSE_BDM", "MSE_rf_WO", "MSE_lasso_WO")],
                 id.vars = "surplus_bin", variable.name = "Model", value.name = "MSE")
mse_long$Model <- gsub("MSE_", "", mse_long$Model)

pdf(file.path(out_dir, "fig_ext1_mse_by_surplus_bin.pdf"), width = 8, height = 5)
ggplot(mse_long, aes(x = surplus_bin, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "black", "rf_WO" = "steelblue", "lasso_WO" = "coral")) +
  labs(title = "Out-of-Sample MSE by Decision Difficulty",
       subtitle = "Surplus = WTP - Price; close-call = |surplus| ≤ $0.50",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 2: ML Improvement (Δ_MSE) by Surplus Bin
# ====================================================================

delta_by_bin <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    delta_rf    = mean(delta_rf_WO),
    se_rf       = sd(delta_rf_WO) / sqrt(n()),
    delta_lasso = mean(delta_lasso_WO),
    se_lasso    = sd(delta_lasso_WO) / sqrt(n()),
    n_obs       = n(),
    .groups = "drop"
  )

cat("\n  ML Improvement (Δ_MSE = BDM² - ML²) by Surplus Bin:\n")
print(as.data.frame(delta_by_bin))

pdf(file.path(out_dir, "fig_ext1_delta_mse_by_bin.pdf"), width = 7, height = 5)
ggplot(delta_by_bin, aes(x = surplus_bin, y = delta_rf)) +
  geom_bar(stat = "identity", fill = "steelblue", width = 0.5) +
  geom_errorbar(aes(ymin = delta_rf - 1.96 * se_rf, ymax = delta_rf + 1.96 * se_rf),
                width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  labs(title = "ML Advantage Over BDM by Decision Difficulty",
       subtitle = "Positive = rf(WO) predicts better than BDM",
       x = "Decision Difficulty (|WTP - Price|)",
       y = expression(Delta ~ MSE ~ (BDM^2 - rf(WO)^2))) +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# FIGURE 3: Continuous version - MSE as function of |surplus|
# Extends authors' Figure 6 with formal comparison
# ====================================================================

# Bin by 0.25 increments for smooth curve
df$surplus_fine <- round(df$surplus * 4) / 4  # round to nearest 0.25

mse_fine <- df %>%
  group_by(surplus_fine) %>%
  summarise(
    MSE_BDM   = mean(se_BDM),
    MSE_rf_WO = mean(se_rf_WO),
    n_obs     = n(),
    .groups = "drop"
  ) %>%
  filter(n_obs >= 100)  # drop sparse bins

mse_fine_long <- melt(mse_fine[, c("surplus_fine", "MSE_BDM", "MSE_rf_WO")],
                      id.vars = "surplus_fine", variable.name = "Model", value.name = "MSE")
mse_fine_long$Model <- gsub("MSE_", "", mse_fine_long$Model)

pdf(file.path(out_dir, "fig_ext1_mse_by_surplus_continuous.pdf"), width = 8, height = 5)
ggplot(mse_fine_long, aes(x = surplus_fine, y = MSE, color = Model, linetype = Model)) +
  geom_line(size = 1.1) +
  geom_point(size = 2) +
  scale_color_manual(values = c("BDM" = "black", "rf_WO" = "steelblue")) +
  labs(title = "MSE as a Function of Consumer Surplus",
       subtitle = "Extending authors' Figure 6 with formal BDM vs rf(WO) comparison",
       x = "WTP - Price ($)",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# TABLE 1: Meta-Regression
# ====================================================================

cat("\n  === Meta-Regression: Δ_MSE on Surplus Bins ===\n")

# Categorical regression (Obvious = omitted)
df$surplus_bin <- relevel(factor(df$surplus_bin), ref = "Obvious")
reg1 <- lm(delta_rf_WO ~ surplus_bin, data = df)
cat("\n  Model 1: Δ_MSE ~ surplus bins (Obvious omitted)\n")
print(summary(reg1))

# Continuous regression
reg2 <- lm(delta_rf_WO ~ abs_surplus, data = df)
cat("\n  Model 2: Δ_MSE ~ |surplus| (continuous)\n")
print(summary(reg2))

# Clustered SEs at subject level
cat("\n  (Note: for final paper, cluster SEs at subject level using sandwich/lmtest)\n")

# ====================================================================
# REVENUE ANALYSIS: ML pricing advantage by surplus bin
# ====================================================================

# Expected revenue under BDM price vs rf(WO) optimal price
# BDM revenue: price × P(buy|BDM prediction)
# ML revenue:  price × P(buy|rf(WO) prediction)
revenue <- df %>%
  group_by(surplus_bin) %>%
  summarise(
    avg_price       = mean(price),
    rev_BDM         = mean(price * pred_BDM),
    rev_rf_WO       = mean(price * pred_rf_WO),
    rev_improvement = mean(price * pred_rf_WO) - mean(price * pred_BDM),
    pct_improvement = (mean(price * pred_rf_WO) - mean(price * pred_BDM)) / mean(price * pred_BDM) * 100,
    .groups = "drop"
  )

cat("\n  Revenue Analysis by Surplus Bin:\n")
print(as.data.frame(revenue))

# ---- Save tables ----
write.csv(as.data.frame(mse_by_bin), file.path(out_dir, "table_mse_by_surplus_bin.csv"), row.names = FALSE)
write.csv(as.data.frame(delta_by_bin), file.path(out_dir, "table_delta_mse_by_bin.csv"), row.names = FALSE)
write.csv(as.data.frame(revenue), file.path(out_dir, "table_revenue_by_surplus_bin.csv"), row.names = FALSE)

# Save regression output
sink(file.path(out_dir, "regression_output.txt"))
cat("=== Model 1: Δ_MSE ~ surplus bins ===\n")
print(summary(reg1))
cat("\n=== Model 2: Δ_MSE ~ |surplus| (continuous) ===\n")
print(summary(reg2))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 1 Complete ===\n")
