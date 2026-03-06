###############################################################################
# Extension 6: Diminishing Returns to ML Complexity
#
# Shows that the marginal value of algorithmic complexity depends on the
# estimation environment. For "easy" subgroups, even BDM works fine.
# For "hard" subgroups, each step up in complexity (BDM → LASSO → RF)
# produces larger incremental gains.
#
# Usage: Rscript extension6_diminishing.R <ext_dir>
###############################################################################

args <- commandArgs(trailingOnly = TRUE)
ext_dir  <- args[1]
out_dir  <- file.path(ext_dir, "extension_6", "output")
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

library(ggplot2)
library(dplyr)
library(reshape2)

cat("=== Extension 6: Diminishing Returns to ML Complexity ===\n")

# ---- Load data ----
df <- read.csv(file.path(ext_dir, "master_predictions.csv"))
cat(sprintf("  Loaded %d observations\n", nrow(df)))

# ---- Create "difficulty" groups combining surplus + consistency ----
df$close_call   <- as.integer(df$abs_surplus <= 0.5)
df$inconsistent <- as.integer(df$consistency_tercile == "Low-consistency")

df$difficulty <- ifelse(df$close_call == 1 & df$inconsistent == 1, "Hard (close-call + inconsistent)",
                 ifelse(df$close_call == 1 & df$inconsistent == 0, "Medium-Hard (close-call only)",
                 ifelse(df$close_call == 0 & df$inconsistent == 1, "Medium-Easy (inconsistent only)",
                        "Easy (obvious + consistent)")))

df$difficulty <- factor(df$difficulty, levels = c(
  "Easy (obvious + consistent)",
  "Medium-Easy (inconsistent only)",
  "Medium-Hard (close-call only)",
  "Hard (close-call + inconsistent)"
))

# ====================================================================
# FIGURE 1: MSE by model × difficulty (the main staircase)
# ====================================================================

staircase <- df %>%
  group_by(difficulty) %>%
  summarise(
    BDM      = mean(se_BDM),
    lasso_WO = mean(se_lasso_WO),
    rf_WO    = mean(se_rf_WO),
    n_obs    = n(),
    .groups  = "drop"
  )

cat("\n  MSE Staircase by Combined Difficulty:\n")
print(as.data.frame(staircase))

stair_long <- melt(staircase[, c("difficulty", "BDM", "lasso_WO", "rf_WO")],
                   id.vars = "difficulty", variable.name = "Model", value.name = "MSE")
stair_long$Model <- factor(stair_long$Model, levels = c("BDM", "lasso_WO", "rf_WO"),
                           labels = c("BDM", "LASSO(WO)", "rf(WO)"))

pdf(file.path(out_dir, "fig_ext6_staircase_difficulty.pdf"), width = 10, height = 6)
ggplot(stair_long, aes(x = difficulty, y = MSE, fill = Model)) +
  geom_bar(stat = "identity", position = position_dodge(width = 0.7), width = 0.6) +
  scale_fill_manual(values = c("BDM" = "gray30", "LASSO(WO)" = "coral", "rf(WO)" = "steelblue")) +
  labs(title = "The Returns to Algorithmic Complexity Depend on the Estimation Environment",
       subtitle = "For easy cases, BDM suffices. For hard cases, each step up in complexity matters.",
       x = "",
       y = "Mean Squared Error") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# FIGURE 2: Incremental gains — stacked bar
# ====================================================================

increments <- staircase %>%
  mutate(
    step1_BDM_to_LASSO = BDM - lasso_WO,
    step2_LASSO_to_RF  = lasso_WO - rf_WO,
    total              = BDM - rf_WO
  )

cat("\n  Incremental Gains by Difficulty:\n")
print(as.data.frame(increments[, c("difficulty", "step1_BDM_to_LASSO", "step2_LASSO_to_RF", "total")]))

inc_long <- melt(increments[, c("difficulty", "step1_BDM_to_LASSO", "step2_LASSO_to_RF")],
                 id.vars = "difficulty", variable.name = "Step", value.name = "MSE_Reduction")
inc_long$Step <- factor(inc_long$Step,
  levels = c("step2_LASSO_to_RF", "step1_BDM_to_LASSO"),
  labels = c("LASSO → RF", "BDM → LASSO"))

pdf(file.path(out_dir, "fig_ext6_incremental_by_difficulty.pdf"), width = 10, height = 6)
ggplot(inc_long, aes(x = difficulty, y = MSE_Reduction, fill = Step)) +
  geom_bar(stat = "identity", position = "stack", width = 0.5) +
  scale_fill_manual(values = c("BDM → LASSO" = "coral", "LASSO → RF" = "steelblue")) +
  labs(title = "Decomposing ML's Advantage Across Estimation Environments",
       subtitle = "Both steps grow for harder cases, but LASSO captures most of the gain",
       x = "",
       y = "MSE Reduction (improvement over BDM)") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# FIGURE 3: Percentage decomposition
# ====================================================================

pct_decomp <- increments %>%
  mutate(
    pct_LASSO = step1_BDM_to_LASSO / total * 100,
    pct_RF    = step2_LASSO_to_RF / total * 100
  )

cat("\n  Percentage of Total Gain from Each Step:\n")
print(as.data.frame(pct_decomp[, c("difficulty", "pct_LASSO", "pct_RF")]))

pct_long <- melt(pct_decomp[, c("difficulty", "pct_LASSO", "pct_RF")],
                 id.vars = "difficulty", variable.name = "Step", value.name = "Pct")
pct_long$Step <- factor(pct_long$Step, levels = c("pct_RF", "pct_LASSO"),
                        labels = c("LASSO → RF", "BDM → LASSO"))

pdf(file.path(out_dir, "fig_ext6_pct_decomposition.pdf"), width = 10, height = 6)
ggplot(pct_long, aes(x = difficulty, y = Pct, fill = Step)) +
  geom_bar(stat = "identity", position = "stack", width = 0.5) +
  scale_fill_manual(values = c("BDM → LASSO" = "coral", "LASSO → RF" = "steelblue")) +
  geom_hline(yintercept = 50, linetype = "dashed", color = "gray40") +
  labs(title = "Share of ML's Advantage: Linear vs. Nonlinear",
       subtitle = "Does the share from nonlinear methods (RF) grow in harder environments?",
       x = "",
       y = "% of Total MSE Improvement") +
  theme_minimal(base_size = 12) +
  theme(legend.position = "top",
        axis.text.x = element_text(angle = 15, hjust = 1))
dev.off()

# ====================================================================
# FIGURE 4: Cost-benefit scatter — gain vs. difficulty
# ====================================================================

# Continuous difficulty score: predicted Δ_MSE from combined model
df$difficulty_score <- df$abs_surplus * (-1) + df$subj_BDM_MSE * 5  # higher = harder

# Bin into deciles for smoothing
df$diff_decile <- cut(df$difficulty_score, breaks = quantile(df$difficulty_score, probs = seq(0, 1, 0.1)),
                      include.lowest = TRUE, labels = paste0("D", 1:10))

decile_gains <- df %>%
  group_by(diff_decile) %>%
  summarise(
    difficulty_score = mean(difficulty_score),
    gain_BDM_LASSO   = mean(se_BDM) - mean(se_lasso_WO),
    gain_LASSO_RF    = mean(se_lasso_WO) - mean(se_rf_WO),
    gain_total       = mean(se_BDM) - mean(se_rf_WO),
    n_obs            = n(),
    .groups = "drop"
  ) %>%
  filter(!is.na(diff_decile))

dec_long <- melt(decile_gains[, c("diff_decile", "gain_BDM_LASSO", "gain_LASSO_RF")],
                 id.vars = "diff_decile", variable.name = "Step", value.name = "Gain")
dec_long$Step <- factor(dec_long$Step, levels = c("gain_BDM_LASSO", "gain_LASSO_RF"),
                        labels = c("BDM → LASSO", "LASSO → RF"))

pdf(file.path(out_dir, "fig_ext6_gains_by_decile.pdf"), width = 9, height = 5)
ggplot(dec_long, aes(x = diff_decile, y = Gain, color = Step, group = Step)) +
  geom_line(linewidth = 1.1) +
  geom_point(size = 2.5) +
  scale_color_manual(values = c("BDM → LASSO" = "coral", "LASSO → RF" = "steelblue")) +
  labs(title = "Marginal Returns to Complexity Across Estimation Difficulty",
       subtitle = "Difficulty score = f(close-call, inconsistency). Both gains increase with difficulty.",
       x = "Difficulty Decile (D1 = easiest, D10 = hardest)",
       y = "MSE Reduction") +
  theme_minimal(base_size = 13) +
  theme(legend.position = "top")
dev.off()

# ====================================================================
# TABLE: Summary statistics
# ====================================================================

summary_table <- df %>%
  group_by(difficulty) %>%
  summarise(
    n_obs         = n(),
    MSE_BDM       = mean(se_BDM),
    MSE_LASSO     = mean(se_lasso_WO),
    MSE_RF        = mean(se_rf_WO),
    gain_BDM_LASS = mean(se_BDM) - mean(se_lasso_WO),
    gain_LASS_RF  = mean(se_lasso_WO) - mean(se_rf_WO),
    gain_total    = mean(se_BDM) - mean(se_rf_WO),
    pct_LASSO     = (mean(se_BDM) - mean(se_lasso_WO)) / (mean(se_BDM) - mean(se_rf_WO)) * 100,
    pct_RF_extra  = (mean(se_lasso_WO) - mean(se_rf_WO)) / (mean(se_BDM) - mean(se_rf_WO)) * 100,
    .groups = "drop"
  )

cat("\n  Full Summary Table:\n")
print(as.data.frame(summary_table))

# ---- Save ----
write.csv(as.data.frame(summary_table), file.path(out_dir, "table_summary.csv"), row.names = FALSE)
write.csv(as.data.frame(pct_decomp[, c("difficulty", "step1_BDM_to_LASSO", "step2_LASSO_to_RF", "total", "pct_LASSO", "pct_RF")]),
          file.path(out_dir, "table_pct_decomposition.csv"), row.names = FALSE)

cat("\n  All outputs saved to:", out_dir, "\n")
cat("=== Extension 6 Complete ===\n")
