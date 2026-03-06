###############################################################################
# Extension 4: Asymmetric Surplus — Directional Bias in BDM
#
# Tests whether ML's advantage is larger when BDM incorrectly predicts
# "no buy" (negative surplus) vs. incorrectly predicts "buy" (positive surplus).
# If ML helps more on the negative side, it is correcting BDM's known
# understatement of WTP.
#
# Usage: Rscript extension4_asymmetric.R <ext_dir>
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_4", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension 4: Asymmetric Surplus ===\n")

# ---- Load data ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ---- Variable construction ----
# Surplus sign: positive = WTP > Price (BDM predicts buy), negative = WTP < Price (BDM predicts no-buy)
# Exclude exact ties (surplus == 0) — ambiguous for BDM
df$surplus_sign <- ifelse(df$surplus > 0, "Positive (BDM: buy)",
                   ifelse(df$surplus < 0, "Negative (BDM: no buy)", "Tie"))
df <- df[df$surplus_sign != "Tie", ]
cat(sprintf("  After excluding ties: %d observations\n", nrow(df)))

# Crossed: surplus sign × close-call
df$surplus_bin <- factor(df$surplus_bin)
df$sign_x_bin <- interaction(df$surplus_sign, df$surplus_bin, sep = " | ")

# ====================================================================
# FIGURE 1: Δ_MSE by surplus sign (overall)
# ====================================================================

delta_by_sign <- df %>%
  group_by(surplus_sign) %>%
  summarise(
    MSE_BDM   = mean(se_BDM),
    MSE_rf_WO = mean(se_rf_WO),
    delta_rf  = mean(delta_rf_WO),
    se_delta  = sd(delta_rf_WO) / sqrt(n()),
    n_obs     = n(),
    .groups   = "drop"
  )

cat("\n  ML Advantage by Surplus Sign:\n")
print(as.data.frame(delta_by_sign))

pdf(file.path(out_dir, "fig_ext4_delta_by_sign.pdf"), width = 7, height = 5)
ggplot(delta_by_sign, aes(x = surplus_sign, y = delta_rf, fill = surplus_sign)) +
  geom_bar(stat = "identity", width = 0.5) +
  geom_errorbar(aes(ymin = delta_rf - 1.96 * se_delta, ymax = delta_rf + 1.96 * se_delta),
                width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  scale_fill_manual(values = c("Negative (BDM: no buy)" = "coral", "Positive (BDM: buy)" = "steelblue")) +
  labs(title = "ML Advantage by Direction of BDM Prediction",
       subtitle = "Positive Δ_MSE = rf(WO) predicts better than BDM",
       x = "Surplus Direction",
       y = expression(Delta ~ MSE)) +
  theme_minimal(base_size = 13) +
  theme(legend.position = "none")
dev.off()

# ====================================================================
# FIGURE 2: Δ_MSE by surplus sign × close-call bin
# ====================================================================

delta_cross <- df %>%
  group_by(surplus_sign, surplus_bin) %>%
  summarise(
    delta_rf = mean(delta_rf_WO),
    se_delta = sd(delta_rf_WO) / sqrt(n()),
    n_obs    = n(),
    .groups  = "drop"
  )

cat("\n  ML Advantage by Sign × Decision Difficulty:\n")
print(as.data.frame(delta_cross))

pdf(file.path(out_dir, "fig_ext4_sign_x_surplus_bin.pdf"), width = 9, height = 5)
ggplot(delta_cross, aes(x = surplus_bin, y = delta_rf, fill = surplus_sign)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  geom_errorbar(aes(ymin = delta_rf - 1.96 * se_delta, ymax = delta_rf + 1.96 * se_delta),
                position = position_dodge(width = 0.7), width = 0.2) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  scale_fill_manual(values = c("Negative (BDM: no buy)" = "coral", "Positive (BDM: buy)" = "steelblue")) +
  labs(title = "ML Advantage by Surplus Direction × Decision Difficulty",
       subtitle = "Does ML specifically correct BDM's understatement of WTP?",
       x = "Decision Difficulty (|WTP - Price|)",
       y = expression(Delta ~ MSE),
       fill = "Surplus Direction") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 3: Actual purchase rate vs. BDM prediction by surplus sign
# Shows the bias directly
# ====================================================================

bias_by_bin <- df %>%
  group_by(surplus_sign, surplus_bin) %>%
  summarise(
    actual_buy_rate = mean(response_buy),
    BDM_pred_rate   = mean(pred_BDM),
    rf_pred_rate    = mean(pred_rf_WO),
    bias_BDM        = mean(pred_BDM) - mean(response_buy),
    bias_rf         = mean(pred_rf_WO) - mean(response_buy),
    n_obs           = n(),
    .groups = "drop"
  )

cat("\n  Prediction Bias by Sign × Bin:\n")
print(as.data.frame(bias_by_bin))

pdf(file.path(out_dir, "fig_ext4_bias_comparison.pdf"), width = 9, height = 5)
bias_long <- bias_by_bin %>%
  select(surplus_sign, surplus_bin, bias_BDM, bias_rf) %>%
  melt(id.vars = c("surplus_sign", "surplus_bin"), variable.name = "Model", value.name = "Bias")
bias_long$Model <- gsub("bias_", "", bias_long$Model)

ggplot(bias_long, aes(x = surplus_bin, y = Bias, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  geom_hline(yintercept = 0, linetype = "dashed", color = "gray40") +
  facet_wrap(~ surplus_sign) +
  scale_fill_manual(values = c("BDM" = "black", "rf" = "steelblue")) +
  labs(title = "Prediction Bias: BDM vs. rf(WO)",
       subtitle = "Bias = predicted purchase rate - actual purchase rate",
       x = "Decision Difficulty",
       y = "Prediction Bias") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# TABLE: Meta-Regression
# ====================================================================

cat("\n  === Meta-Regression: Asymmetric Surplus ===\n")

df$neg_surplus <- as.integer(df$surplus < 0)

# Model 1: Sign effect
reg1 <- lm(delta_rf_WO ~ neg_surplus, data = df)
cat("\n  Model 1: Δ_MSE ~ negative surplus indicator\n")
print(summary(reg1))

# Model 2: Sign × |surplus| interaction
reg2 <- lm(delta_rf_WO ~ abs_surplus * neg_surplus, data = df)
cat("\n  Model 2: Δ_MSE ~ |surplus| × negative surplus\n")
print(summary(reg2))

# Model 3: Full interaction with close-call bin
df$close_call <- as.integer(df$abs_surplus <= 0.5)
reg3 <- lm(delta_rf_WO ~ close_call * neg_surplus, data = df)
cat("\n  Model 3: Δ_MSE ~ close-call × negative surplus\n")
print(summary(reg3))

# ---- Save ----
write.csv(as.data.frame(delta_by_sign), file.path(out_dir, "table_delta_by_sign.csv"), row.names = FALSE)
write.csv(as.data.frame(delta_cross), file.path(out_dir, "table_delta_sign_x_bin.csv"), row.names = FALSE)
write.csv(as.data.frame(bias_by_bin), file.path(out_dir, "table_bias_comparison.csv"), row.names = FALSE)

sink(file.path(out_dir, "regression_output.txt"))
cat("=== Model 1: Δ_MSE ~ negative surplus ===\n")
print(summary(reg1))
cat("\n=== Model 2: Δ_MSE ~ |surplus| × negative surplus ===\n")
print(summary(reg2))
cat("\n=== Model 3: Δ_MSE ~ close-call × negative surplus ===\n")
print(summary(reg3))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 4 Complete ===\n")
