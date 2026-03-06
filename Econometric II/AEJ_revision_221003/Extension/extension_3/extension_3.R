###############################################################################
# Extension 3: Uniform vs. Diverse Products
#
# Tests whether ML's advantage concentrates on products with high WTP
# heterogeneity (polarizing products where personalized pricing matters most).
#
# Usage: Rscript extension3_heterogeneity.R <ext_dir>
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_3", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension 3: Uniform vs. Diverse Products ===\n")

# ---- Load data ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
items <- read.csv(file.path(ext_dir, "item_heterogeneity.csv"))
cat(sprintf("  Loaded %d observations, %d items\n", nrow(df), nrow(items)))

# Item name mapping (from authors' Figure 2a)
item_names <- c("CK","NV","PO","CM","HS","JP","LC","PC","BC","KN",
                "NB","OP","RB","VC","GB","SB","SF","GC","NG","NM")
items$item_label <- item_names[items$item_id]

cat("\n  Item WTP Heterogeneity:\n")
print(items[order(items$item_wtp_sd), c("item_id", "item_label", "item_wtp_mean", "item_wtp_sd", "het_tercile")])

# ====================================================================
# FIGURE 1: ML Improvement vs. Item WTP Dispersion (scatter)
# ====================================================================

item_delta <- df %>%
  group_by(item_id) %>%
  summarise(
    delta_rf    = mean(delta_rf_WO),
    delta_lasso = mean(delta_lasso_WO),
    mse_BDM     = mean(se_BDM),
    mse_rf_WO   = mean(se_rf_WO),
    .groups = "drop"
  )
item_delta <- merge(item_delta, items, by = "item_id")

pdf(file.path(out_dir, "fig_ext3_delta_vs_heterogeneity.pdf"), width = 8, height = 5)
ggplot(item_delta, aes(x = item_wtp_sd, y = delta_rf, label = item_label)) +
  geom_point(size = 3.5, color = "steelblue") +
  geom_text(vjust = -0.8, size = 3.5) +
  geom_smooth(method = "lm", se = TRUE, color = "red", linetype = "dashed") +
  geom_hline(yintercept = 0, linetype = "dotted", color = "gray40") +
  labs(title = "ML Advantage vs. Product WTP Heterogeneity",
       subtitle = "Each dot = one item. Positive = rf(WO) better than BDM.",
       x = "Cross-Subject WTP Standard Deviation ($)",
       y = expression(Delta ~ MSE ~ (BDM^2 - rf(WO)^2))) +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# FIGURE 2: MSE by Heterogeneity Tercile (grouped bar)
# ====================================================================

mse_by_het <- df %>%
  group_by(het_tercile) %>%
  summarise(
    MSE_BDM   = mean(se_BDM),
    MSE_rf_WO = mean(se_rf_WO),
    MSE_lasso_WO = mean(se_lasso_WO),
    n_obs     = n(),
    .groups = "drop"
  )

cat("\n  MSE by Heterogeneity Tercile:\n")
print(as.data.frame(mse_by_het))

mse_long <- melt(mse_by_het[, c("het_tercile", "MSE_BDM", "MSE_rf_WO", "MSE_lasso_WO")],
                 id.vars = "het_tercile", variable.name = "Model", value.name = "MSE")
mse_long$Model <- gsub("MSE_", "", mse_long$Model)

pdf(file.path(out_dir, "fig_ext3_mse_by_heterogeneity.pdf"), width = 7, height = 5)
ggplot(mse_long, aes(x = het_tercile, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "black", "rf_WO" = "steelblue", "lasso_WO" = "coral")) +
  labs(title = "Out-of-Sample MSE by Product WTP Heterogeneity",
       subtitle = "High-het = polarizing products with diverse valuations",
       x = "Product Heterogeneity Tercile",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# FIGURE 3: Learning Curves Split by Product Type
# (Would need per-sample-size data; here we use the full-sample result)
# ====================================================================

# Heatmap: heterogeneity × surplus
interaction_df <- df %>%
  group_by(het_tercile, surplus_bin) %>%
  summarise(
    delta_rf = mean(delta_rf_WO),
    n_obs    = n(),
    .groups  = "drop"
  )

pdf(file.path(out_dir, "fig_ext3_heatmap_het_surplus.pdf"), width = 8, height = 5)
ggplot(interaction_df, aes(x = surplus_bin, y = het_tercile, fill = delta_rf)) +
  geom_tile(color = "white", size = 1) +
  geom_text(aes(label = sprintf("%.4f\n(n=%d)", delta_rf, n_obs)), size = 3.5) +
  scale_fill_gradient2(low = "red", mid = "white", high = "steelblue", midpoint = 0,
                       name = expression(Delta ~ MSE)) +
  labs(title = "ML Advantage: Decision Difficulty × Product Heterogeneity",
       subtitle = "Blue = ML helps more. Combines Extensions 1 and 3.",
       x = "Decision Difficulty (|WTP - Price|)",
       y = "Product Heterogeneity Tercile") +
  theme_minimal(base_size = 13)
dev.off()

# ====================================================================
# TABLE: Meta-Regression
# ====================================================================

cat("\n  === Meta-Regression: Δ_MSE on Product Heterogeneity ===\n")

reg1 <- lm(delta_rf_WO ~ item_wtp_sd, data = df)
cat("\n  Model 1: Δ_MSE ~ item WTP_SD\n")
print(summary(reg1))

reg2 <- lm(delta_rf_WO ~ abs_surplus + item_wtp_sd + abs_surplus:item_wtp_sd, data = df)
cat("\n  Model 2: Δ_MSE ~ |surplus| + WTP_SD + interaction\n")
print(summary(reg2))

df$het_tercile <- relevel(factor(df$het_tercile), ref = "Low-het")
reg3 <- lm(delta_rf_WO ~ het_tercile, data = df)
cat("\n  Model 3: Δ_MSE ~ heterogeneity terciles (Low omitted)\n")
print(summary(reg3))

# ====================================================================
# COMBINED MODEL: All three extensions
# ====================================================================

cat("\n  === Combined Meta-Regression (All Extensions) ===\n")

reg_full <- lm(delta_rf_WO ~ abs_surplus + subj_BDM_MSE + item_wtp_sd +
                 abs_surplus:subj_BDM_MSE + abs_surplus:item_wtp_sd +
                 subj_BDM_MSE:item_wtp_sd, data = df)
cat("\n  Full Model: Δ_MSE ~ |surplus| + BDM_MSE + WTP_SD + interactions\n")
print(summary(reg_full))

# ---- Save ----
write.csv(as.data.frame(mse_by_het), file.path(out_dir, "table_mse_by_heterogeneity.csv"), row.names = FALSE)
write.csv(item_delta, file.path(out_dir, "table_item_level_results.csv"), row.names = FALSE)
write.csv(as.data.frame(interaction_df), file.path(out_dir, "table_interaction_het_surplus.csv"), row.names = FALSE)

sink(file.path(out_dir, "regression_output.txt"))
cat("=== Model 1: Δ_MSE ~ item WTP_SD ===\n")
print(summary(reg1))
cat("\n=== Model 2: Δ_MSE ~ |surplus| + WTP_SD + interaction ===\n")
print(summary(reg2))
cat("\n=== Model 3: Δ_MSE ~ heterogeneity terciles ===\n")
print(summary(reg3))
cat("\n=== COMBINED MODEL (all extensions) ===\n")
print(summary(reg_full))
sink()

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 3 Complete ===\n")
